# Compatibility

This port aims to match upstream DataScript behavior for database semantics while
using OCaml-specific APIs where upstream exposes runtime-specific surfaces.

## Storage Compatibility

The OCaml storage layout follows upstream DataScript's root/tail/index-node
shape:

- `"0"` stores root metadata, including schema, max entity/tx values, and EAVT,
  AEVT, and AVET root addresses.
- `"1"` stores persisted transaction tail groups.
- generated numeric addresses store persistent-sorted-set leaf and branch nodes.

The storage API remains typed for OCaml callers, and stores use the upstream
root/tail/index-node layout.

### Native SQLite files

`Datascript_sqlite` reads legacy Transit text and compressed rows in the same
`kvs(address, payload)` table. Opening an existing database leaves its rows
untouched. New writes use Zstd level 3 when the result takes less space. Older
binaries cannot read compressed rows. If you need to downgrade, make a
backup before writing or compacting the file.

Each BLOB contains one Zstd frame with the original byte count. Rows below
128 bytes or above 16 MiB stay as text. This bounds the memory needed to
decompress a row. Large batches compress independent rows on up to six
threads. SQLite writes them in order in one transaction. Updating a stored
address keeps its row ID and skips byte-identical writes.

To shrink an existing file, call `Datascript_sqlite.compact session` during
maintenance. It compresses eligible text rows and runs SQLite `VACUUM` to
reclaim free pages. Allow temporary disk space for the rebuild. If
`VACUUM` fails, the compressed rows remain committed. You can retry
compaction after resolving the error. Compaction preserves all addresses,
including those held by live snapshots. Use
`Datascript.collect_garbage` separately to remove unreachable nodes.

The example Logseq SQLite adapter uses a separate `kvs(addr, content, addresses)`
layout and continues to write Transit text. Other adapters can use
`Datascript_sqlite.compress_content` to pack arrays of encoded strings
(`None` means keep the original text) and `decompress_content` to decode
a single compressed BLOB. The Transit codec itself is unchanged.

## JS Facade Compatibility

The js_of_ocaml facade exports the same JavaScript-oriented entry points as
upstream `datascript/js.cljs`, including `empty_db`, `init_db`, `q`, `pull`,
`pull_many`, `db_with`, `create_conn`, `transact`, `datoms`, `seek_datoms`, and
`index_range`.

The facade accepts JavaScript schema objects and transaction entity maps, keeps
DB and connection values as opaque handles between calls, and converts query,
pull, datom, and transaction report results back to JavaScript values.
