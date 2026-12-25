open Datascript_types

type context =
  { validate_entity_id : int -> entity_id
  ; entid : db -> attr -> value -> entity_id option
  ; ident_attr : attr
  ; allocate_entity_id : entity_id -> entity_id
  ; lookup_ref_entity_id : strict_missing:bool -> db -> attr -> value -> entity_id option
  ; unresolved_lookup_ref_message : attr -> value -> string
  ; normalize_value : value -> value
  ; is_ref_attr : db -> attr -> bool
  ; is_reverse_ref : attr -> bool
  ; reverse_ref : attr -> attr
  ; cardinality : db -> attr -> cardinality
  ; is_unique_identity : db -> attr -> bool
  ; max_eid_with_entity_id : int -> entity_id -> entity_id
  ; max_eid_in_value : int -> value -> int
  }

(* tempids: persistent lookup map plus reversed insertion list; the
   :tempids report keeps insertion order. Immutable so ops discarded on
   Unresolved_lookup_ref drop their bindings with the rest of the state. *)
type tempid_map

val empty_tempid_map : tempid_map
val tempid_map_of_list : (string * entity_id) list -> tempid_map
val tempid_map_order : tempid_map -> (string * entity_id) list
val remember_tempid : tempid_map -> string -> entity_id -> tempid_map
val remember_current_tx : tempid_map -> tx -> tempid_map
val ensure_current_tx_tempid : tempid_map -> tx -> tempid_map
val is_current_tx_alias : string -> bool
val remember_current_tx_alias : tempid_map -> tx -> string -> tempid_map
val resolve_entity_ref : context -> db -> db -> tx -> entity_id -> tempid_map -> entity_ref -> entity_id * entity_id * tempid_map
val resolve_value : context -> db -> db -> tx -> entity_id -> tempid_map -> value -> value * entity_id * tempid_map
val attr_name_of_value : value -> attr option
val entity_ref_of_ref_attr_value : value -> entity_ref option
val ref_attr_for_value_resolution : context -> db -> attr -> attr option
val resolve_value_for_attr : ?value_tempids:(entity_id, string) Hashtbl.t -> ?vt_journal:(entity_id * string option) list ref -> context -> db -> attr -> db -> tx -> entity_id -> tempid_map -> value -> value * entity_id * tempid_map
val attr_expands_collection : context -> db -> attr -> bool
val ref_lookup_collection_value : context -> db -> value -> bool
val resolve_existing_entity_ref : context -> db -> db -> tx -> entity_id -> tempid_map -> entity_ref -> entity_id * entity_id * tempid_map
val resolve_optional_existing_entity_ref : context -> db -> db -> tx -> entity_id -> tempid_map -> entity_ref -> entity_id option * entity_id * tempid_map
val resolve_tx_value_for_attr : ?value_tempids:(entity_id, string) Hashtbl.t -> ?vt_journal:(entity_id * string option) list ref -> context -> db -> attr -> db -> tx -> entity_id -> tempid_map -> tx_value -> tx_value * entity_id * tempid_map
val resolve_optional_value_for_attr : ?value_tempids:(entity_id, string) Hashtbl.t -> ?vt_journal:(entity_id * string option) list ref -> context -> db -> attr -> db -> tx -> entity_id -> tempid_map -> value option -> value option * entity_id * tempid_map
val resolve_entity_attrs : ?value_tempids:(entity_id, string) Hashtbl.t -> ?vt_journal:(entity_id * string option) list ref -> context -> db -> db -> tx -> entity_id -> tempid_map -> (attr * tx_value) list -> (attr * tx_value) list * entity_id * tempid_map
val remap_value_ref : context -> entity_id -> entity_id -> value -> value
val remap_datom_entity : context -> entity_id -> entity_id -> datom -> datom
val remap_resolved_tx_value : context -> entity_id -> entity_id -> tx_value -> tx_value
val remap_tempid_entity : entity_id -> entity_id -> tempid_map -> tempid_map

(* Per-transaction memo of datoms added to entities allocated inside this
   transaction (base_max_eid < e <= max_allocatable_entity_id): they cannot
   exist in the pre-tx index, so same-fact and entity/attr lookups for them
   can be answered from this table instead of descending the index trees.
   Transaction entities (e >= tx0) are excluded: they may already carry
   index datoms from earlier transactions. *)
type tx_memo =
  { mutable active : bool
  ; mutable base_max_eid : entity_id
  ; datoms : (entity_id * attr, datom list) Hashtbl.t
  }

type apply_context =
  { resolve_context : context
  ; is_filtered : db -> bool
  ; schema_from_transaction_datoms : ?validate:bool -> ?removed_field_attrs:attr list -> strict:bool -> removed_attrs:attr list -> removed_fields:(attr * attr) list -> ignored_schema_entities:entity_id list -> schema -> datom list -> schema
  ; schema_datoms : db -> datom list -> datom list
  ; schema_fields : attr list
  ; current_attr_value : db -> entity_id -> attr -> value option
  ; add_entity_attr_value : db -> tx -> db -> entity_id -> attr -> value -> db * datom list
  ; same_fact : datom -> datom -> bool
  ; add_user_datom_with_report : db -> tx -> db -> datom -> db * datom list
  ; is_tuple_attr : db -> attr -> bool
  ; tuple_attrs_for_source : db -> attr -> (attr * attr list) list
  ; is_unique_identity : db -> attr -> bool
  ; retract_user_attr_with_report : db -> tx -> db -> entity_id -> attr -> value option -> db * datom list
  ; retract_active_datom_with_report : tx -> db -> entity_id -> attr -> value option -> db * datom list
  ; retract_entity_with_report : db -> tx -> db -> entity_id -> db * datom list
  ; compare_and_set_matches : db -> entity_id -> attr -> value option -> bool
  ; compare_and_set_failure_message : db -> entity_id -> attr -> value option -> string
  ; datom : ?tx:tx -> ?added:bool -> e:entity_id -> a:attr -> v:value -> unit -> datom
  ; normalize_datom_for_schema : schema -> datom -> datom
  ; add_active_datom_with_report : ?allow_tuple:bool -> ?validate_value:bool -> db -> tx -> db -> datom -> db * datom list
  ; validate_explicit_upsert_target : db -> db -> entity_id -> (attr * tx_value) list -> unit
  ; entity_unique_identity : db -> db -> (attr * tx_value) list -> entity_id option
  ; existing_unique_entity : db -> attr -> value -> entity_id option
  ; existing_entity_datoms : db -> entity_id -> datom list
  ; existing_entity_attr_datoms : db -> entity_id -> attr -> datom list
  ; datoms_referencing_entity : db -> entity_id -> datom list
  ; value_equal : value -> value -> bool
  ; normalize_entity_attr_value : db -> entity_id -> attr -> value -> entity_id * attr * value
  ; tuple_direct_write_matches_sources : db -> db -> datom -> bool
  ; refresh_tuple_attrs_for_source : db -> tx -> db -> entity_id -> attr -> datom list -> db * datom list
  ; refresh_db_indexes_with_added_datoms : db -> datom list -> db
  ; refresh_db_indexes_with_tx_data : db -> datom list -> db
  ; ensure_db_index_accessibility : db -> db
  ; refresh_db_identity : db -> db
  ; tx_memo : tx_memo
  }

val apply_tx : apply_context -> tx_op list -> db -> db * (string * entity_id) list * datom list
