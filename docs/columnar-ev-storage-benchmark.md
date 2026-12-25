# Columnar EV storage prototype benchmark

## Summary

This branch adds `bench/columnar_ev_bench.ml`, a native OCaml storage-kernel
prototype inspired by [day8/re-frame2-dataflow](https://github.com/day8/re-frame2-dataflow).
The prototype does not use persistent-sorted-set for its in-memory indexes.
It stores one entity/value (EV) columnar table per attribute, with rows ordered
by entity id and split into immutable blocks of up to 512 rows.

The first results are promising for scan-heavy workloads and snapshot size:

- bulk load is about **4.6x faster** than the current PSS-backed database;
- numeric column scans are about **28x faster**;
- full snapshot SQLite storage is **9.1x smaller** and **16.1x faster** at
  100,000 facts;
- LMDB stores the same packed blocks another **1.6x faster** than SQLite,
  with a **15% larger** file at 100,000 facts.

These are storage-kernel measurements, not a drop-in DataScript replacement.
The prototype omits important DataScript semantics; see [Scope and caveats](#scope-and-caveats).

## Prototype design

The implementation follows the re-frame2-dataflow layout:

- one EV table per attribute;
- entity ids and values in parallel arrays inside each block;
- typed numeric, boolean, reference and string payloads;
- repeated strings dictionary-encoded within a block;
- unchanged blocks shared structurally across immutable snapshots;
- updates copy only the affected block;
- optional persistent reverse indexes for exact value lookup. The benchmark
  reverse-indexes only `block/id`, exercising selective indexing rather than
  maintaining one reverse index for every attribute.

Persistence stores the packed binary representation of each block. SQLite uses
one row per block in a `blocks` table plus schema metadata. LMDB uses one key
per block plus schema metadata keys. Reverse indexes are rebuildable and are
not persisted.

## Method

The benchmark uses the same five-attribute block dataset as
`bench/persistent_sqlite.ml`: `block/id`, `block/journal-day`,
`block/content`, `block/order` and `block/collapsed`. At 20,000 entities the
dataset contains 100,000 facts. The PSS baseline is the current native
`datascript-ocaml` database and its existing SQLite storage.

Point lookups and entity pulls are batched 1,000 times per sample; scans are
batched 20 times per sample, with 7 samples, and the table reports medians.
Build, update, store and restore timings are single-shot measurements from the
same run, so small differences in those rows are less stable. The benchmark
checks that the PSS and columnar implementations return the same query counts,
pull widths and restored row counts.

Measurements are native OCaml timings on this Linux session machine. All times
are milliseconds unless noted. Sizes are bytes as reported by the file system.
They are directional measurements, not cross-machine guarantees.

## Results at 20,000 entities / 100,000 facts

| Operation | PSS | Columnar EV | PSS / columnar |
| --- | ---: | ---: | ---: |
| Build in memory | 413.355 ms | 88.985 ms | **4.65x faster** |
| Add one entity | 0.078 ms | 0.022 ms | **3.55x faster** |
| Update one value | 0.026 ms | 0.007 ms | **3.71x faster** |
| Scan `block/order` count | 0.603 ms | 0.022 ms | **27.55x faster** |
| Exact `block/id` lookup | 0.00021 ms | 0.00024 ms | 0.88x (parity) |
| Scan content prefix | 0.800 ms | 0.249 ms | **3.21x faster** |
| Pull one entity | 0.00123 ms | 0.00061 ms | **2.02x faster** |
| Store SQLite snapshot | 226.165 ms | 14.020 ms | **16.13x faster** |
| Restore SQLite snapshot and read all rows | 132.580 ms | 21.118 ms | **6.28x faster** |

Exact lookup is parity, as expected: both sides can answer it through an index.
The large scan win comes from reading one contiguous typed value column instead
of walking datoms in a general ordered index.

## Disk usage

| Entities / facts | PSS SQLite | Columnar SQLite | Columnar LMDB | PSS / columnar SQLite |
| ---: | ---: | ---: | ---: | ---: |
| 1,000 / 5,000 | 643,072 | 90,112 | 86,016 | **7.14x smaller** |
| 5,000 / 25,000 | 3,166,208 | 368,640 | 413,696 | **8.59x smaller** |
| 20,000 / 100,000 | 12,824,576 | 1,413,120 | 1,630,208 | **9.08x smaller** |

SQLite and LMDB store the same packed block blobs. Their remaining size
difference is backend page/layout overhead: LMDB is smaller for the tiny
snapshot but about 12–15% larger for the larger snapshots.

## Columnar backend comparison

| Entities / facts | SQLite store | LMDB store | SQLite restore | LMDB restore |
| ---: | ---: | ---: | ---: | ---: |
| 1,000 / 5,000 | 4.310 ms | 1.423 ms | 1.074 ms | 0.967 ms |
| 5,000 / 25,000 | 7.272 ms | 3.269 ms | 4.396 ms | 4.542 ms |
| 20,000 / 100,000 | 14.020 ms | 8.922 ms | 21.118 ms | 19.318 ms |

LMDB is consistently faster to write and slightly faster to restore at the
largest size, while SQLite produces the smaller file there. Either backend is
viable for packed blocks. LMDB is attractive when write latency matters;
SQLite is attractive when a single-file relational store or smaller snapshots
matter.

## Scope and caveats

This is an experiment, not production-ready DataScript storage:

1. It does not implement the complete transaction language, retraction,
   cardinality-many replacement semantics, tuple attributes, components,
   upsert conflicts, tx metadata, filtering or database history.
2. It does not integrate with the Datalog query compiler. Scan and lookup
   micro-benchmarks measure storage access paths directly.
3. The existing query planner relies on EAVT/AEVT/AVET orderings. Replacing
   PSS requires either adapting the planner to columnar selections and reverse
   indexes or maintaining additional arrangements.
4. Persistence is snapshot-oriented and eagerly decodes blocks on restore.
   There is no storage tail, lazy block loading, incremental checkpoint or GC
   design yet.
5. Reverse indexes are rebuilt eagerly for indexed attributes during restore.
   This keeps the stored format small but contributes to restore time.
6. Native OCaml integer arrays use machine words, not the 32-bit typed arrays
   available to the JavaScript implementation. Browser or Melange results may
   differ and need a separate js_of_ocaml/Melange prototype.
7. The PSS SQLite baseline stores enough index structure to reopen lazily.
   The restore measurement here forces a full read of both databases so the
   comparison is eager work versus eager work; PSS's lazy open time alone is
   much lower.

## Reproduce

```sh
dune build bench/columnar_ev_bench.exe
./_build/default/bench/columnar_ev_bench.exe --sizes 1000,5000,20000
```

The executable prints tab-separated rows for correctness counters, timings,
key/value row counts and file sizes. Temporary SQLite files and LMDB
directories are removed at the end of the run.
