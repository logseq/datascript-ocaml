open Datascript_types

type tail_context =
  { apply_group : db -> datom list -> db
  }

type restore_context =
  { next_db_uid : unit -> int
  ; db_with_tail : db -> datom list list -> db
  }

val root_address : storage_address
val tail_address : storage_address
val memory_storage : unit -> storage
val file_storage : string -> storage
val batch_node_writes : storage -> storage
val store : ?storage:storage -> db -> db
val store_tail : storage -> datom list list -> unit
val normalize_stored_datom : schema -> datom -> datom
val tail_compaction_threshold : db -> int
val tail_datom_count : datom list list -> int
val restore_root_snapshot : storage -> serializable_db option
val restore_tail_groups : storage -> datom list list
val db_with_tail : tail_context -> db -> datom list list -> db
val restore : restore_context -> storage -> db option
val storage_addresses : storage -> storage_address list
val storage : db -> storage option
val addresses : db list -> storage_address list
val settings : db -> (attr * value) list
val set_gc_identity : storage -> string option -> unit
val collect_garbage : storage -> unit

val register_writer :
  storage ->
  read:(unit -> 'a option * 'a option) ->
  decode:('a -> storage_payload) ->
  commit:(('a option * 'a option) option -> (storage_address * storage_payload) list -> 'a option * 'a option) ->
  unit
val register_projection : storage -> (storage_payload -> storage_payload) -> unit
type writer
val check_writer : writer option -> unit
val publishing : writer option -> (unit -> 'a) -> 'a
val with_writer : ?restore:bool -> storage -> (writer -> storage -> 'a) -> 'a
