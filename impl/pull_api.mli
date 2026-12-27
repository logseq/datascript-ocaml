open Datascript_types

type context =
  { compare_value : value -> value -> int
  ; entity : db -> entity_ref -> entity option
  ; entity_attr_raw : entity -> attr -> tx_value option
  ; entity_attrs : entity -> (attr * tx_value) list
  ; iter_datoms_by_entity : (datom -> unit) -> db -> entity_id -> unit
  ; all_datoms : db -> datom Seq.t
  ; datoms_by_avet_ref : db -> attr -> entity_id -> datom Seq.t
  ; cardinality : db -> attr -> cardinality
  ; is_ref_attr : db -> attr -> bool
  ; is_component : db -> attr -> bool
  ; is_reverse_ref : attr -> bool
  ; reverse_ref : attr -> attr
  ; entity_id_of_ref : db -> entity_ref -> entity_id option
  }

val pull : ?visitor:(pull_visit -> unit) -> context -> db -> pull_selector list -> entity_ref -> pulled_entity option
val pull_many : ?visitor:(pull_visit -> unit) -> context -> db -> pull_selector list -> entity_ref list -> pulled_entity option list
val pull_wildcard_many_by_ids : ?visitor:(pull_visit -> unit) -> context -> db -> entity_id list -> pulled_entity list
