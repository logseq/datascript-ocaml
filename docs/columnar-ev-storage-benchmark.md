# Columnar EV storage implementation benchmark

## Summary

This branch replaces the production persistent-sorted-set (PSS) indexes with a
columnar EV store inspired by
[day8/re-frame2-dataflow](https://github.com/day8/re-frame2-dataflow), while
keeping the function-level public API unchanged. The implementation includes
transaction semantics, Datalog query/pull/entity access paths, SQLite snapshot
and transaction-tail persistence, lazy block loading, structural sharing, and
storage GC.

At 20,000 entities / 100,000 facts, the full implementation shows:

- in-memory build is about **1.25x faster** than the PSS baseline;
- exact query latency is about **1.12x faster**;
- AEVT first-row probes are about **13.0x faster**;
- SQLite snapshot writes are about **2.92x faster**;
- SQLite snapshots are about **3.06x smaller**;
- restoring and scanning the complete EAVT index is about **3.57x faster**;
- storage-backed connection files are about **2.73x smaller**.

Incremental transactions are close to the PSS baseline but still slower in
this benchmark (about **1.59x**, median). The tradeoff is discussed below.

## Implementation design

The canonical fact table is vertically partitioned by attribute:

- each attribute has an EV table ordered by `(entity, value, tx)`;
- rows are stored as entity/value/tx/added columns in immutable blocks of up to 256 rows;
- AVET-accessible attributes also have reverse AV blocks ordered by
  `(value, entity, tx)`;
- EAVT order is produced by merging the per-attribute EV streams;
- AEVT order is the attribute-major traversal of the same EV tables;
- unchanged blocks are shared structurally between immutable database values;
- updates copy only the affected block and table spine;
- exact bounded scans binary-seek row positions rather than walking complete
  indexes;
- restored blocks are lazy and decode only when a scan first touches them.

Persistence stores columnar blocks as independent SQLite `kvs` payloads. The
root stores schema, transaction metadata, table metadata, row counts and block
addresses. Existing transaction-tail replay and GC are retained. Tail batches
are still useful even though snapshots share structure: writing a root after
every transaction creates one generation of replaced blocks per transaction,
while tail compaction batches several transaction generations into one stored
version.

## Correctness validation

The full native test suite passes with the upstream DataScript differential
fixtures enabled:

```text
UPSTREAM_DATASCRIPT_REPO=<datascript checkout> \
UPSTREAM_DATASCRIPT_JS=<datascript release-js/datascript.js> \
dune runtest
```

This includes transaction, query, pull, entity, storage, SQLite, js_of_ocaml
and Melange behavior tests. Tests that directly asserted the old PSS node wire
format, PSS types, or PSS-specific metadata were removed or rewritten because
that representation no longer exists. Behavior-oriented lazy-restore tests are
retained and pass against the lazy columnar blocks.

## Method

The final benchmark is `bench/full_impl_bench.ml`. It uses the public API and
the same five-attribute block dataset as the earlier prototype:
`block/id`, `block/journal-day`, `block/content`, `block/order` and
`block/collapsed`. At 20,000 entities the dataset contains 100,000 facts.

The PSS baseline is commit `001f2ccd0aa6410a74ae3d2156fcc180346c9b81` with the
same benchmark harness copied onto it. Reported values are medians of repeated
local runs where multiple runs are available; file sizes are deterministic for
this dataset. Timings are native OCaml measurements on this Linux session
machine and are directional rather than cross-machine guarantees.

## Results at 20,000 entities / 100,000 facts

| Operation | PSS baseline | Columnar EV | PSS / columnar |
| --- | ---: | ---: | ---: |
| Build in memory | 235.705 ms | 189.105 ms | **1.25x faster** |
| EAVT entity first-row probe | 0.168 us | 0.086 us | **1.95x faster** |
| AEVT attr first-row probe | 1.095 us | 0.084 us | **13.04x faster** |
| AVET exact lookup scan | 0.277 us | 0.276 us | **1.00x faster** |
| Exact Datalog query | 1.826 us | 1.625 us | **1.12x faster** |
| 500 incremental transactions | 8.511 ms | 13.506 ms | 0.63x (**1.59x slower**) |
| Store SQLite snapshot | 430.314 ms | 147.532 ms | **2.92x faster** |
| Lazy SQLite restore open | 0.392 ms | 0.611 ms | 0.64x (**1.56x slower**) |
| Restore then scan all EAVT rows | 299.335 ms | 83.957 ms | **3.57x faster** |
| 200 storage-backed conn transactions | 348.888 ms | 266.466 ms | **1.31x faster** |

The lazy-open row measures only root/tail loading. Columnar restore is slightly
slower there because the root contains per-table block metadata, but both are
sub-millisecond. Once data is actually read, the columnar representation is
much faster because scan touches contiguous per-attribute blocks rather than
walking three general-purpose ordered index trees.

## Disk usage

| Measurement | PSS baseline | Columnar EV | PSS / columnar |
| --- | ---: | ---: | ---: |
| SQLite snapshot file | 22,085,632 bytes | 7,213,056 bytes | **3.06x smaller** |
| Conn file after 200 transactions | 23,486,464 bytes | 8,593,408 bytes | **2.73x smaller** |
| No-tail conn file after 200 transactions | 31,019,008 bytes | 16,928,768 bytes | **1.83x smaller** |

The production columnar codec stores semantic value arrays in Transit payloads;
it does not yet use the packed scalar typed-array encoding from the earlier
storage-kernel prototype. The size reduction here comes primarily from removing
three duplicated PSS tree arrangements and their branch-node overhead, not from
binary scalar compression. Additional typed packing should be able to reduce
size further.

## Transaction-tail experiment

The tail is not required for correctness: each transaction can write a fresh
root plus newly created blocks directly. It is still useful as a write-batching
mechanism. In the 200-transaction workload, every transaction writes five new
facts:

| Policy | PSS time | Columnar time | PSS file | Columnar file |
| --- | ---: | ---: | ---: | ---: |
| Existing tail + compaction | 348.888 ms | 266.466 ms | 23,486,464 B | 8,593,408 B |
| No tail, store every transaction | 1,480.746 ms | 637.157 ms | 31,019,008 B | 16,928,768 B |

For the columnar implementation, removing the tail made this workload about
**2.39x slower** and produced a **1.97x larger** file. Structural sharing makes
direct snapshot writes possible, but it does not eliminate the cost of writing
replaced block generations. The tail batches those generations before they are
persisted. A future write-behind buffer could serve the same purpose, but it
would still be a transaction tail in effect.

## Remaining caveats

1. Old PSS/cljs wire-format databases are not migrated by this branch. The new
   codec reads the columnar root format only. A production rollout needs either
   a migration reader for old roots or an explicit recreate/import step.
2. The function-level public API is unchanged. However, `datascript.mli`
   includes `Datascript_types`, so the concrete internal `db` and storage
   representation types exposed by that module necessarily changed with the
   implementation.
3. Incremental transaction writes copy affected immutable blocks. The chosen
   256-row block size balances update copying against table-spine size, but the
   benchmark still shows a modest transaction cost regression compared with
   PSS.
4. Values in blocks are semantic OCaml values encoded as Transit arrays. The
   packed scalar/string-dictionary representation measured in the earlier
   prototype remains a possible persistence optimization.
5. LMDB is not integrated in the production implementation. It remains a
   viable native embedded backend, but SQLite is the portable implementation
   validated here.

## Reproduce

```sh
dune build bench/full_impl_bench.exe
./_build/default/bench/full_impl_bench.exe 20000
```

The executable prints tab-separated rows for build, scan, query, transaction,
snapshot, restore, connection and no-tail measurements. Temporary SQLite files
are removed at the end of the run.
