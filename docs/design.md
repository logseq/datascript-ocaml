# DataScript OCaml Design

This document records the current DB/index design and the parity contract with
upstream DataScript's Clojure/ClojureScript implementation.

Primary reference:

- `src/datascript/db.cljc` in the upstream DataScript repository

The goal is semantic compatibility first. Performance work is acceptable only
when it preserves DataScript's immutable DB value model, datom ordering, lazy
public access, and comparator-equivalent index behavior.

## DB Value Model

DataScript DB values are persistent immutable values. A transaction must keep
the old DB usable and produce a new DB with updated indexes. Upstream
DataScript represents the active indexes as persistent sorted sets:

- `:eavt`
- `:aevt`
- `:avet`

The OCaml port preserves the same logical indexes and ordering semantics, but
it no longer uses `persistent_sorted_set` for the production representation.
Instead, one columnar store holds the canonical fact table:

- each attribute has an EV table ordered by `(entity, value, tx)`;
- rows are stored as entity/value/tx/added columns in immutable blocks of up to 256 rows;
- AVET-accessible attributes also have reverse AV blocks ordered by
  `(value, entity, tx)`;
- `EAVT`, `AEVT`, and `AVET` index values are lightweight ordered views over
  the same store;
- unchanged blocks are shared structurally between old and new DB values.

There is no separate `VAET` index. Ref attributes are included in `AVET`,
matching upstream DataScript.

The DB does not keep a separate active `datoms` list. The active fact set is
the columnar store. Code that needs a list view, such as transaction staging
or serialization, derives it from `EAVT` at the boundary.

## Index Construction

Bulk DB construction sorts datoms by attribute and `(entity, value, tx)`, then
splits each attribute run into immutable EV blocks. AVET-accessible attributes
also receive blocks sorted by `(value, entity, tx)`.

This replaces upstream's three independent `set/from-sorted-array` indexes.
The duplication of facts across `EAVT`, `AEVT`, and `AVET` tree nodes is no
longer part of the in-memory canonical representation.

Deserialization reconstructs indexes from serialized datoms through the normal
refresh path; serialized data remains plain schema/datoms data rather than
columnar block internals.

## Transaction Updates

For incremental transactions, the port updates the attribute table containing
the datom. Insertions and removals copy only the affected immutable block and
the table spine. Unmodified blocks are shared with the previous DB value.

This preserves the persistent-value contract while avoiding three independent
persistent-tree updates per datom. The tradeoff is that an insertion into a
large block copies that block; the block size is therefore a bounded
write-amplification parameter rather than only a storage-layout parameter.

Transaction reports preserve `db_before`, `db_after`, and `tx_data` values as
immutable snapshots.

## Index Order

The logical datom ordering remains upstream-compatible:

| Index | Order |
| --- | --- |
| `Eavt` | entity, attribute, value, tx |
| `Aevt` | attribute, entity, value, tx |
| `Avet` | attribute, value, entity, tx |

Within one attribute, EV blocks are already in `(entity, value, tx)` order.
`AEVT` traverses attribute tables in attribute order. `EAVT` merges the EV
streams across attributes by entity. `AVET` uses the reverse AV blocks when
the attribute is AVET-accessible.

The value comparator is DataScript-aware. Numeric values compare numerically,
so `Int 1` and `Float 1.0` are comparator-equal for index bounds. Exact AVET
lookups must therefore return both facts when the only difference is numeric
representation, matching upstream DataScript.

## Index Access

Public `datoms` returns `Seq.t`. Exact prefix lookups use binary bounded seeks
inside the columnar blocks instead of eagerly scanning complete indexes:

- `datoms` uses exact prefix scans when arguments form an index prefix;
- `seek_datoms` uses a lower-bound scan for prefix-compatible bounds;
- `rseek_datoms` uses reverse cursors and a reverse merge for reverse
  upper-bound scans;
- `index_range` scans the bounded `AVET` value range.

Non-prefix combinations are still supported because the OCaml public API uses
named optional arguments. When callers provide a combination that is not an
index prefix, the implementation falls back to ordered index iteration plus a
component filter. This preserves compatibility instead of pretending every
named-argument combination is a native ordered range.

Small repeated scans are memoized per immutable DB value. Index mutation
creates fresh memo tables so old immutable DB values keep correct cached
results while new DB values cannot observe stale scans.

Filtered DBs apply the filter predicate after index selection. This matches
upstream `FilteredDB`, where the filter wraps `-datoms`, `-seek-datoms`,
`-rseek-datoms`, and `-index-range`.

## Storage Format

SQLite persistence stores the columnar layout directly:

- address `0` stores root metadata: schema, max tx/eid, duplicate datoms,
  block size, and per-attribute table metadata;
- table metadata contains block addresses and row counts;
- EV and AV blocks are independent payloads and preserve the source datom added flag;
- address `1` stores the transaction tail.

Unchanged blocks keep their addresses and are not rewritten by later stores.
Restoration creates lazy blocks from root metadata; block payloads are decoded
when scans first touch them. Garbage collection keeps the root, tail, and
blocks reachable from the latest root.

The storage format is not backward-compatible with the retired PSS node
payloads. Existing PSS/cljs databases require an explicit migration path; this
branch does not yet implement one.

## Storage Tail

`conn.storage_tail` holds one `datom list` batch per committed transaction,
stored newest-first so appending a transaction's `tx_data` is O(1). The
batches are flattened back to transaction order only where the flat tail is
consumed: `store_tail` writes, `storage_tail_datom_count`, the compaction
threshold check, and the `Conn.storage_tail` accessor. The persisted
`Storage_tail` payload keeps upstream's transaction-order-then-in-transaction
datom order.

The tail is not required for correctness because structural sharing permits a
root plus changed blocks to be written after every transaction. It remains a
write-batching mechanism: writing every transaction separately persists many
replaced block generations, while tail compaction batches several transaction
generations into one stored version.

## Schema and AVET Accessibility

`AVET` contains datoms whose attributes are accessible through value lookup:

- `:db/index true`
- `:db/unique`
- ref-valued attributes, matching the port's schema rules
- tuple attributes that are installed as indexed tuple attrs

The access layer validates `AVET` attribute access and raises the upstream-style
message:

```text
Attribute :<attr> should be marked as :db/index true
```

Schema changes rebuild or update indexes through the same DB refresh/update
paths, so access reflects the DB value produced by that transaction.

## Verification Coverage

Important behavior coverage includes:

- index lookup and numeric comparator tests in `test_db.ml`;
- lazy sequence and bounded scan behavior tests;
- transaction/report/duplicate handling tests;
- SQLite restore, tail replay, GC, and storage-backed connection tests in
  `test_sqlite_storage.ml` and `test_storage.ml`;
- tuple AVET lookup and range tests in `test_tuples.ml`;
- js_of_ocaml and Melange smoke tests;
- upstream differential query and transaction tests.

Full `dune runtest` is the verification gate for this design. It includes the
native test suite, SQLite storage tests when the opam environment resolves
`sqlite3`, the JS smoke test, and cross-runtime parity checks against the
DataScript checkout configured with `UPSTREAM_DATASCRIPT_REPO` and
`UPSTREAM_DATASCRIPT_JS`.

## Maintenance Rules

- Keep `eavt/aevt/avet` as views over one structurally shared columnar store.
- Preserve logical upstream index ordering and comparator semantics.
- Preserve old DB values after every transaction.
- Apply filtered DB predicates after index selection.
- Prefer bounded columnar seeks over whole-index iteration whenever arguments
  form an index prefix.
- Keep non-prefix named-argument combinations correct, even if they require a
  filtered ordered scan.
- Do not serialize DB snapshots as columnar internals; use plain schema and
  datoms for logical serialization.
- Keep storage block payloads immutable once written; updated blocks receive
  fresh addresses.
