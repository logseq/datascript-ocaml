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

- in-memory build is about **1.55x faster** than the PSS baseline;
- exact query latency is about **1.18x faster**;
- AEVT first-row probes are about **15.5x faster**;
- SQLite snapshot writes are about **2.85x faster** and use about **2.73x fewer
  logical write bytes**;
- SQLite snapshots are about **2.74x smaller**;
- restoring and scanning the complete EAVT index is about **3.44x faster** and
  uses about **5.67x fewer logical read bytes**;
- storage-backed connection files are about **2.44x smaller**.

Incremental in-memory transactions are still slower than the PSS baseline
(about **1.37x**, median). Memory results are mixed: live OCaml heap is lower,
but allocator-retained RSS can be higher after a memory-only workload. Both are
reported below.

## Implementation design

The canonical fact table is vertically partitioned by attribute:

- each attribute has an EV table ordered by `(entity, value, tx)`;
- rows are stored as entity/value/tx/added columns in immutable blocks of up to
  256 rows;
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

The final benchmark is `bench/full_impl_bench.ml`. It uses the public API and a
five-attribute block dataset: `block/id`, `block/journal-day`, `block/content`,
`block/order` and `block/collapsed`. At 20,000 entities the dataset contains
100,000 facts.

The PSS baseline is commit `f33e13261a31081aaa60d2eff7cc571a2cd76ed3` with the
same benchmark harness copied onto it. Reported values are medians of three
local runs unless noted otherwise; file sizes are deterministic for this
dataset. Timings are native OCaml measurements on this Linux session machine
and are directional rather than cross-machine guarantees.

CPU rows are `Unix.times` user+system time for the measured phase. IO rows use
Linux `/proc/self/io`: logical read/write bytes are `rchar`/`wchar`, while
storage read/write bytes are `read_bytes`/`write_bytes`. In this benchmark the
files were still in page cache, so storage read bytes were zero; logical read
bytes are the useful comparison here. End-to-end file-system output is also
reported from Linux `getrusage` block counters converted at 512 bytes/block.

## Results at 20,000 entities / 100,000 facts

| Operation | PSS baseline | Columnar EV | PSS / columnar |
| --- | ---: | ---: | ---: |
| Build in memory | 282.099 ms | 181.818 ms | **1.55x faster** |
| EAVT entity first-row probe | 0.142 us | 0.076 us | **1.87x faster** |
| AEVT attr first-row probe | 1.082 us | 0.070 us | **15.46x faster** |
| AVET exact lookup scan | 0.266 us | 0.224 us | **1.19x faster** |
| Exact Datalog query | 1.682 us | 1.428 us | **1.18x faster** |
| 500 incremental transactions | 8.109 ms | 11.076 ms | 0.73x (**1.37x slower**) |
| Store SQLite snapshot | 414.636 ms | 145.257 ms | **2.85x faster** |
| Lazy SQLite restore open | 0.424 ms | 0.519 ms | 0.82x (**1.22x slower**) |
| Restore then scan all EAVT rows | 310.555 ms | 90.274 ms | **3.44x faster** |
| 200 storage-backed conn transactions | 350.416 ms | 294.051 ms | **1.19x faster** |

The lazy-open row measures only root/tail loading. Columnar restore is slightly
slower there because the root contains per-table block metadata, but both are
sub-millisecond. Once data is actually read, the columnar representation is
much faster because scan touches contiguous per-attribute blocks rather than
walking three general-purpose ordered index trees.

## CPU usage

| Phase CPU time, user+system | PSS baseline | Columnar EV | Comparison |
| --- | ---: | ---: | ---: |
| Build in memory | 282.134 ms | 181.824 ms | **1.55x lower** |
| 500 incremental transactions | 8.168 ms | 11.147 ms | **1.36x higher** |
| Store SQLite snapshot | 389.526 ms | 127.050 ms | **3.07x lower** |
| Restore then scan all EAVT rows | 310.562 ms | 90.300 ms | **3.44x lower** |
| 200 storage-backed conn transactions | 218.553 ms | 88.972 ms | **2.46x lower** |
| 200 no-tail transactions | 1,060.032 ms | 292.781 ms | **3.62x lower** |

The storage-backed connection workload spends additional wall time in SQLite
sync/write waits, so its CPU reduction is larger than its wall-clock speedup.
The remaining incremental in-memory transaction regression is real CPU cost,
not disk IO.

## IO usage

| Phase logical IO | PSS baseline | Columnar EV | Comparison |
| --- | ---: | ---: | ---: |
| Snapshot write bytes | 22,098,984 B | 8,086,568 B | **2.73x lower** |
| Restore+scan read bytes | 53,263,644 B | 9,394,533 B | **5.67x lower** |
| 200 conn tx read bytes | 24,433,096 B | 3,884,176 B | **6.29x lower** |
| 200 conn tx write bytes | 5,318,632 B | 6,007,256 B | **1.13x higher** |
| 200 no-tail tx read bytes | 150,333,113 B | 7,492,755 B | **20.06x lower** |
| 200 no-tail tx write bytes | 15,827,776 B | 20,421,784 B | **1.29x higher** |

Columnar snapshots therefore reduce both final size and write volume. In the
incremental connection workload, columnar writes are slightly higher because
updated immutable blocks are rewritten; reads are much lower because unchanged
blocks are shared and lazy. The no-tail experiment makes this tradeoff clearer:
columnar direct snapshots avoid most reads, but rewrite more block bytes than
the tail-batched implementation.

End-to-end file-system output for the complete benchmark executable was
86.39 MiB for PSS and 51.31 MiB for columnar (**1.68x lower**). File-system
inputs were zero in both runs because the files were served from page cache.

## Memory usage

Memory has two different answers depending on whether logical live data or OS
RSS is measured.

The existing `memory_ocaml.exe` scenario was run with `--size 20000`; this
scenario has a different schema from the storage benchmark and produces a
larger ref-heavy graph. Medians of three runs:

| Memory measurement | PSS baseline | Columnar EV | Comparison |
| --- | ---: | ---: | ---: |
| Live OCaml heap at initial open | 25.18 MiB | 20.26 MiB | **19.5% lower** |
| Live OCaml heap after transact+query | 25.64 MiB | 21.82 MiB | **14.9% lower** |
| RSS after `Gc.compact` | 34.83 MiB | 101.80 MiB | **2.92x higher** |
| Peak RSS for complete storage benchmark | 158.13 MiB | 123.77 MiB | **21.8% lower** |

The important distinction is that columnar stores less live logical data, but
its immutable array copies can leave more allocator-retained/fragmented memory
in a memory-only workload. In the complete storage benchmark, PSS reaches a
higher peak because snapshot serialization materializes many more tree nodes.
RSS therefore should not be summarized as a simple win for either side yet;
reducing allocator retention is a remaining optimization target.

## Disk usage

| Measurement | PSS baseline | Columnar EV | PSS / columnar |
| --- | ---: | ---: | ---: |
| SQLite snapshot file | 22,085,632 bytes | 8,065,024 bytes | **2.74x smaller** |
| Conn file after 200 transactions | 23,486,464 bytes | 9,633,792 bytes | **2.44x smaller** |
| No-tail conn file after 200 transactions | 31,019,008 bytes | 19,128,320 bytes | **1.62x smaller** |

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
| Existing tail + compaction | 350.416 ms | 294.051 ms | 23,486,464 B | 9,633,792 B |
| No tail, store every transaction | 1,464.324 ms | 656.033 ms | 31,019,008 B | 19,128,320 B |

For the columnar implementation, removing the tail made this workload about
**2.23x slower**, used about **3.29x more CPU**, and produced a **1.99x
larger** file. Structural sharing makes direct snapshot writes possible, but it
does not eliminate the cost of writing replaced block generations. The tail
batches those generations before they are persisted. A future write-behind
buffer could serve the same purpose, but it would still be a transaction tail
in effect.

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
   benchmark still shows a transaction cost regression compared with PSS.
4. Logical live heap is smaller, but allocator-retained RSS after immutable
   array-copying workloads can be substantially higher. This needs allocator-
   and layout-level investigation before claiming a production memory win.
5. Values in blocks are semantic OCaml values encoded as Transit arrays. The
   packed scalar/string-dictionary representation measured in the earlier
   prototype remains a possible persistence optimization.
6. LMDB is not integrated in the production implementation. It remains a
   viable native embedded backend, but SQLite is the portable implementation
   validated here.

## Reproduce

```sh
dune build bench/full_impl_bench.exe bench/memory_ocaml.exe
./_build/default/bench/full_impl_bench.exe 20000
./_build/default/bench/memory_ocaml.exe --size 20000
```

`full_impl_bench` prints tab-separated rows for build, scan, query, transaction,
snapshot, restore, connection, no-tail, CPU, RSS endpoint and IO measurements.
`memory_ocaml` prints RSS and live OCaml heap at initial open, after
transact+query, and after GC. Temporary SQLite files are removed at the end of
the storage benchmark run.
