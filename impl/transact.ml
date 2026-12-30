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

module String_map = Map.Make (String)

(* Fun.protect for runtimes without backtrace support (Melange): the
   stdlib version restores the raise backtrace via a primitive that is
   not polyfilled there, which would replace the work exception with the
   polyfill error. Same semantics minus backtrace preservation. *)
let protect ~(finally : unit -> unit) (work : unit -> 'a) : 'a =
  let finally_no_exn () =
    try finally () with e -> raise (Fun.Finally_raised e)
  in
  match work () with
  | result ->
      finally_no_exn ();
      result
  | exception work_exn ->
      finally_no_exn ();
      raise work_exn

(* tempids: upstream keeps a map for lookup plus deterministic insertion
   order for the :tempids report. An assoc list made both lookup and
   append O(n) — quadratic on bulk transactions — so keep a persistent
   map for lookup and a reversed insertion list for order. The structure
   stays immutable: ops discarded on Unresolved_lookup_ref must drop
   their tempid bindings together with the rest of their state. *)
type tempid_map =
  { tbl : entity_id String_map.t
  ; rev_order : (string * entity_id) list
  }

let empty_tempid_map = { tbl = String_map.empty; rev_order = [] }

let tempid_map_of_list entries =
  { tbl =
      List.fold_left
        (fun tbl (tempid, entity_id) ->
          if String_map.mem tempid tbl then tbl else String_map.add tempid entity_id tbl)
        String_map.empty
        entries
  ; rev_order = List.rev entries
  }

let tempid_map_find tempids tempid = String_map.find_opt tempid tempids.tbl

let auto_tempid_prefix = "\000auto-"

let is_auto_tempid tempid =
  String.length tempid > String.length auto_tempid_prefix
  && String.sub tempid 0 (String.length auto_tempid_prefix) = auto_tempid_prefix

let tempid_map_order tempids =
  List.filter (fun (tempid, _) -> not (is_auto_tempid tempid)) (List.rev tempids.rev_order)

let remember_tempid tempids tempid eid =
  match tempid_map_find tempids tempid with
  | Some existing when existing = eid -> tempids
  | Some _ -> invalid_arg ("conflicting tempid: " ^ tempid)
  | None ->
    { tbl = String_map.add tempid eid tempids.tbl
    ; rev_order = (tempid, eid) :: tempids.rev_order
    }

let rebind_tempid tempids tempid eid =
  if String_map.mem tempid tempids.tbl then
    { tbl = String_map.add tempid eid tempids.tbl
    ; rev_order =
        List.map
          (fun (key, entity_id) ->
            if key = tempid then tempid, eid else key, entity_id)
          tempids.rev_order
    }
  else
    remember_tempid tempids tempid eid

let remember_current_tx tempids tx =
  remember_tempid tempids "db/current-tx" tx

let ensure_current_tx_tempid tempids tx =
  { tbl = String_map.add "db/current-tx" tx tempids.tbl
  ; rev_order =
      List.rev
        (("db/current-tx", tx)
         :: List.remove_assoc "db/current-tx" (tempid_map_order tempids))
  }

let is_current_tx_alias = function
  | ":db/current-tx" | "datomic.tx" | "datascript.tx" -> true
  | _ -> false

let has_current_tx_alias = function
  | Some (Temp_id alias) -> is_current_tx_alias alias
  | _ -> false

let remember_current_tx_alias tempids tx alias =
  let tempids = ensure_current_tx_tempid tempids tx in
  match tempid_map_find tempids alias with
  | Some existing when existing = tx -> tempids
  | Some _ -> invalid_arg ("conflicting tempid: " ^ alias)
  | None ->
    let rec insert_after_current_tx_aliases prefix = function
      | ((tempid, entity_id) as entry) :: rest when entity_id = tx && (tempid = "db/current-tx" || is_current_tx_alias tempid) ->
        insert_after_current_tx_aliases (entry :: prefix) rest
      | rest -> List.rev prefix @ ((alias, tx) :: rest)
    in
    let order = insert_after_current_tx_aliases [] (tempid_map_order tempids) in
    { tbl = String_map.add alias tx tempids.tbl
    ; rev_order = List.rev order
    }

(* Raised when a lookup ref cannot be resolved yet: the target may be defined
   by a later op in the same transaction. apply_ops defers such ops and retries
   them as the tx datoms accumulate; if they still cannot resolve at tx end the
   original "Nothing found" error is raised (matching upstream's strict
   sequential behavior for genuinely missing targets). *)
exception Unresolved_lookup_ref of attr * value

(* A unique-identity hit after a tempid was provisionally allocated restarts
   the transaction with that tempid prebound, exactly like upstream's
   retry-with-tempid.  The carried map is the tempid table at the point the
   conflict was discovered; upstream preserves those earlier bindings while
   discarding the partially-built database state. *)
exception Retry_upsert of string * entity_id * entity_id * tempid_map

let rec resolve_entity_ref context db datoms tx max_eid tempids = function
  | Entity_id e when e < 0 ->
    (* upstream datascript: a negative integer :db/id is a tempid *)
    resolve_entity_ref context db datoms tx max_eid tempids
      (Temp_id (string_of_int e))
  | Entity_id e ->
    let e = context.validate_entity_id e in
    e, max_eid, tempids
  | CurrentTx -> tx, max_eid, remember_current_tx tempids tx
  | Ident ident ->
    (match context.entid datoms context.ident_attr (Keyword ident) with
     | Some e -> e, max_eid, tempids
     | None -> invalid_arg "ident did not resolve")
  | Temp_id tempid ->
    if is_current_tx_alias tempid then
      tx, max_eid, remember_current_tx_alias tempids tx tempid
    else
      (match tempid_map_find tempids tempid with
       | Some e -> e, max_eid, tempids
       | None ->
         let e = context.allocate_entity_id max_eid in
         e, context.max_eid_with_entity_id max_eid e, remember_tempid tempids tempid e)
  | Lookup_ref (attr, value) ->
    let value, max_eid, tempids = resolve_value context db datoms tx max_eid tempids value in
    (match context.lookup_ref_entity_id ~strict_missing:false datoms attr value with
     | Some e -> e, max_eid, tempids
     | None -> raise (Unresolved_lookup_ref (attr, value)))

and resolve_value context db datoms tx max_eid tempids = function
  | TxRef -> Ref tx, max_eid, remember_current_tx tempids tx
  | Ref e ->
    let e = context.validate_entity_id e in
    Ref e, max_eid, tempids
  | Ref_to entity_ref ->
    let e, max_eid, tempids = resolve_entity_ref context db datoms tx max_eid tempids entity_ref in
    Ref e, max_eid, tempids
  | List values ->
    let values, max_eid, tempids =
      List.fold_left
        (fun (values, max_eid, tempids) value ->
          let value, max_eid, tempids = resolve_value context db datoms tx max_eid tempids value in
          value :: values, max_eid, tempids)
        ([], max_eid, tempids)
        values
    in
    context.normalize_value (List (List.rev values)), max_eid, tempids
  | Vector values ->
    let values, max_eid, tempids =
      List.fold_left
        (fun (values, max_eid, tempids) value ->
          let value, max_eid, tempids = resolve_value context db datoms tx max_eid tempids value in
          value :: values, max_eid, tempids)
        ([], max_eid, tempids)
        values
    in
    context.normalize_value (Vector (List.rev values)), max_eid, tempids
  | Map entries ->
    let entries, max_eid, tempids =
      List.fold_left
        (fun (entries, max_eid, tempids) (key, value) ->
          let key, max_eid, tempids = resolve_value context db datoms tx max_eid tempids key in
          let value, max_eid, tempids = resolve_value context db datoms tx max_eid tempids value in
          (key, value) :: entries, max_eid, tempids)
        ([], max_eid, tempids)
        entries
    in
    context.normalize_value (Map (List.rev entries)), max_eid, tempids
  | Set values ->
    let values, max_eid, tempids =
      List.fold_left
        (fun (values, max_eid, tempids) value ->
          let value, max_eid, tempids = resolve_value context db datoms tx max_eid tempids value in
          value :: values, max_eid, tempids)
        ([], max_eid, tempids)
        values
    in
    context.normalize_value (Set (List.rev values)), max_eid, tempids
  | Tuple values ->
    let values, max_eid, tempids =
      List.fold_left
        (fun (values, max_eid, tempids) value ->
          match value with
          | None -> None :: values, max_eid, tempids
          | Some value ->
            let value, max_eid, tempids = resolve_value context db datoms tx max_eid tempids value in
            Some value :: values, max_eid, tempids)
        ([], max_eid, tempids)
        values
    in
    context.normalize_value (Tuple (List.rev values)), max_eid, tempids
  | value -> value, max_eid, tempids

let attr_name_of_value = function
  | Keyword attr | String attr | Symbol attr -> Some attr
  | _ -> None

let entity_ref_of_ref_attr_value = function
  | TxRef -> Some CurrentTx
  | Ref entity_id -> Some (Entity_id entity_id)
  | Ref_to entity_ref -> Some entity_ref
  | Int64 entity_id when entity_id < 0L -> Some (Temp_id (Int64.to_string entity_id))
  | Int64 entity_id ->
    Option.map (fun entity_id -> Entity_id entity_id) (Util.int64_to_int entity_id)
  | String tempid -> Some (Temp_id tempid)
  | Keyword "db/current-tx" -> Some CurrentTx
  | Keyword ident -> Some (Ident ident)
  | Symbol "db/current-tx" -> Some CurrentTx
  | Symbol ("datomic.tx" | "datascript.tx" as tempid) -> Some (Temp_id tempid)
  | List [ attr; value ] | Vector [ attr; value ] ->
    attr_name_of_value attr |> Option.map (fun attr -> Lookup_ref (attr, value))
  | _ -> None

let ref_attr_for_value_resolution context db attr =
  if context.is_ref_attr db attr then
    Some attr
  else if context.is_reverse_ref attr && context.is_ref_attr db (context.reverse_ref attr) then
    Some (context.reverse_ref attr)
  else
    None

let resolve_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids value =
  match ref_attr_for_value_resolution context db attr, entity_ref_of_ref_attr_value value with
  | Some _, Some entity_ref ->
    (match value with
     | Ref e -> ignore (context.validate_entity_id e)
     | _ -> ());
    let entity_id, max_eid, tempids = resolve_entity_ref context db datoms tx max_eid tempids entity_ref in
    (match value_tempids, entity_ref with
     | Some value_tempids, Temp_id tempid
       when tempid <> "db/current-tx" && not (is_current_tx_alias tempid) ->
       (* upstream ::value-tempids is keyed by the resolved eid: a
          value-position tempid is cleared when that eid materializes as
          :e of an added or redundant datom *)
       (match vt_journal with
        | Some journal -> journal := (entity_id, Hashtbl.find_opt value_tempids entity_id) :: !journal
        | None -> ());
       Hashtbl.replace value_tempids entity_id tempid
     | _ -> ());
    Ref entity_id, max_eid, tempids
  | Some _, None -> invalid_arg "Expected number or lookup ref for entity id"
  | _ ->
    resolve_value context db datoms tx max_eid tempids value

let attr_expands_collection context db attr =
  context.cardinality db attr = Many || context.is_reverse_ref attr

(* upstream maybe-wrap-multival: in a multival context a 2-element collection is
   a lookup ref only when its head names a :db.unique/identity attr; any other
   collection expands into individual values *)
let ref_lookup_collection_value context db = function
  | List [ attr; _ ] | Vector [ attr; _ ] ->
    (match attr_name_of_value attr with
     | Some attr -> context.is_unique_identity db attr
     | None -> false)
  | _ -> false

let resolve_existing_entity_ref context db datoms tx max_eid tempids = function
  | Temp_id _ -> invalid_arg "Tempids are allowed in :db/add only"
  | entity_ref -> resolve_entity_ref context db datoms tx max_eid tempids entity_ref

let resolve_optional_existing_entity_ref context db datoms tx max_eid tempids = function
  | Temp_id _ -> invalid_arg "Tempids are allowed in :db/add only"
  | Lookup_ref (attr, value) ->
    let value, max_eid, tempids = resolve_value context db datoms tx max_eid tempids value in
    (match context.lookup_ref_entity_id ~strict_missing:false datoms attr value with
     | Some e -> Some e, max_eid, tempids
     | None -> None, max_eid, tempids)
  | Ident ident ->
    (* upstream retract ops resolve e through non-strict entid and skip the op
       when it returns nil — a missing :db/ident is a no-op, not an error *)
    (match context.entid datoms context.ident_attr (Keyword ident) with
     | Some e -> Some e, max_eid, tempids
     | None -> None, max_eid, tempids)
  | entity_ref ->
    let e, max_eid, tempids = resolve_entity_ref context db datoms tx max_eid tempids entity_ref in
    Some e, max_eid, tempids

(* upstream assoc-auto-tempids only wraps map values into nested entities for
   ref attributes; under a non-ref attribute a map stays a literal value. The
   EDN parser is schema-agnostic and produces One_entity for every map form, so
   apply-time resolution converts it back to a plain Map value here. *)
let rec scalar_value_of_tx_value = function
  | One_value value -> value
  | Many_values values -> Set values
  | One_entity entity -> Map (map_entries_of_tx_entity entity)
  | Many_entities entities -> Set (List.map (fun entity -> Map (map_entries_of_tx_entity entity)) entities)

and map_entries_of_tx_entity (entity : tx_entity) : (value * value) list =
  let entries =
    List.map
      (fun (attr, tx_value) -> Keyword attr, scalar_value_of_tx_value tx_value)
      entity.attrs
  in
  match entity.db_id with
  | Some entity_ref -> (Keyword "db/id", value_of_entity_ref entity_ref) :: entries
  | None -> entries

and value_of_entity_ref = function
  | Entity_id entity_id -> Int64 (Int64.of_int entity_id)
  | Temp_id tempid ->
    (* digits-only check first: of_string_opt raises internally on
       non-numeric tempids, and this runs per entity-ref in tx output *)
    let len = String.length tempid in
    let first = if len > 0 && (tempid.[0] = '-' || tempid.[0] = '+') then 1 else 0 in
    let rec digits i = i >= len || (tempid.[i] >= '0' && tempid.[i] <= '9' && digits (i + 1)) in
    (match (if first < len && digits first then Int64.of_string_opt tempid else None) with
     | Some n -> Int64 n
     | None -> String tempid)
  | Ident ident -> Keyword ident
  | Lookup_ref (attr, value) -> Vector [ Keyword attr; value ]
  | CurrentTx -> Keyword "db/current-tx"

let resolve_tx_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids = function
  | One_value ((List values | Vector values) as value) when attr_expands_collection context db attr && not (ref_lookup_collection_value context db value) ->
    let values, max_eid, tempids =
      List.fold_left
        (fun (values, max_eid, tempids) value ->
          let value, max_eid, tempids = resolve_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids value in
          value :: values, max_eid, tempids)
        ([], max_eid, tempids)
        values
    in
    Many_values (List.rev values), max_eid, tempids
  | One_value (Set values) when attr_expands_collection context db attr ->
    let values, max_eid, tempids =
      List.fold_left
        (fun (values, max_eid, tempids) value ->
          let value, max_eid, tempids = resolve_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids value in
          value :: values, max_eid, tempids)
        ([], max_eid, tempids)
        values
    in
    Many_values (List.rev values), max_eid, tempids
  | One_value value ->
    let value, max_eid, tempids = resolve_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids value in
    One_value value, max_eid, tempids
  | Many_values values ->
    let values, max_eid, tempids =
      List.fold_left
        (fun (values, max_eid, tempids) value ->
          let value, max_eid, tempids = resolve_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids value in
          value :: values, max_eid, tempids)
        ([], max_eid, tempids)
        values
    in
    Many_values (List.rev values), max_eid, tempids
  | One_entity entity -> One_entity entity, max_eid, tempids
  | Many_entities entities -> Many_entities entities, max_eid, tempids

let resolve_optional_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids = function
  | Some value ->
    let value, max_eid, tempids = resolve_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids value in
    Some value, max_eid, tempids
  | None -> None, max_eid, tempids

let resolve_entity_attrs ?value_tempids ?vt_journal context db datoms tx max_eid tempids attrs =
  let attrs, max_eid, tempids =
    List.fold_left
      (fun (attrs, max_eid, tempids) (attr, tx_value) ->
        let tx_value, max_eid, tempids = resolve_tx_value_for_attr ?value_tempids ?vt_journal context db attr datoms tx max_eid tempids tx_value in
        (attr, tx_value) :: attrs, max_eid, tempids)
      ([], max_eid, tempids)
      attrs
  in
  List.rev attrs, max_eid, tempids

let rec remap_value_ref context old_e new_e = function
  | Ref entity_id when entity_id = old_e -> Ref new_e
  | List values ->
    List (List.map (remap_value_ref context old_e new_e) values)
  | Vector values ->
    Vector (List.map (remap_value_ref context old_e new_e) values)
  | Map entries ->
    Map
      (List.map
         (fun (key, value) ->
           remap_value_ref context old_e new_e key, remap_value_ref context old_e new_e value)
         entries)
  | Set values ->
    context.normalize_value (Set (List.map (remap_value_ref context old_e new_e) values))
  | Tuple values ->
    Tuple
      (List.map
         (function
           | None -> None
           | Some value -> Some (remap_value_ref context old_e new_e value))
         values)
  | value -> value

let remap_datom_entity context old_e new_e d =
  { d with
    e = if d.e = old_e then new_e else d.e
  ; v = remap_value_ref context old_e new_e d.v
  }

let remap_resolved_tx_value context old_e new_e = function
  | One_value value -> One_value (remap_value_ref context old_e new_e value)
  | Many_values values -> Many_values (List.map (remap_value_ref context old_e new_e) values)
  | nested -> nested

let remap_tempid_entity old_e new_e tempids =
  { tbl =
      String_map.map
        (fun entity_id -> if entity_id = old_e then new_e else entity_id)
        tempids.tbl
  ; rev_order =
      List.map
        (fun (tempid, entity_id) ->
          if entity_id = old_e then tempid, new_e else tempid, entity_id)
        tempids.rev_order
  }

(* Per-transaction memo of datoms added to entities allocated inside this
   transaction (base_max_eid < e <= max_allocatable_entity_id): they cannot
   exist in the pre-tx index, so same-fact and entity/attr lookups for them
   can be answered from this table instead of descending the index trees.
   Bulk seed transactions (imports) consist almost entirely of such datoms.
   Transaction entities (e >= tx0) are excluded: they are ids, not freshly
   allocated entities, and may already carry index datoms from earlier
   transactions. *)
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
  ; refresh_db_identity : db -> db
  ; tx_memo : tx_memo
  }

(* upstream assoc-auto-tempids: every entity map without an explicit :db/id
   receives a synthetic tempid in a pre-pass over the whole transaction, so
   the anonymous entity behaves exactly like a tempid entity — allocated
   lazily in stream order, and crucially its binding is carried in the
   tempids map across upsert retries instead of being re-allocated on the
   replay (where it could collide with carried value-position bindings).
   The NUL-prefixed key cannot collide with user tempids in practice and is
   filtered out of the report. *)
let assign_auto_tempids context db tx_ops =
  let entity_needs_auto (entity : tx_entity) =
    entity.db_id = None
    || List.exists
         (fun (attr, tx_value) ->
           match tx_value with
           | One_entity _ | Many_entities _ ->
             context.resolve_context.is_ref_attr db attr
             || context.resolve_context.is_reverse_ref attr
           | One_value _ | Many_values _ -> false)
         entity.attrs
  in
  let needs_pass =
    List.exists
      (function
        | Entity entity -> entity_needs_auto entity
        | _ -> false)
      tx_ops
  in
  if not needs_pass then tx_ops
  else
    let counter = ref 0 in
    let fresh () =
      incr counter;
      Temp_id (Printf.sprintf "%s%d" auto_tempid_prefix !counter)
    in
    let rec prep_entity (entity : tx_entity) : tx_entity =
      let db_id =
        match entity.db_id with
        | None -> Some (fresh ())
        | Some _ -> entity.db_id
      in
      let attrs =
        List.map (fun (attr, tx_value) -> attr, prep_value attr tx_value) entity.attrs
      in
      { db_id; attrs }
    and prep_value attr tx_value =
      if context.resolve_context.is_ref_attr db attr || context.resolve_context.is_reverse_ref attr then
        match tx_value with
        | One_entity nested -> One_entity (prep_entity nested)
        | Many_entities nesteds -> Many_entities (List.map prep_entity nesteds)
        | other -> other
      else tx_value
    in
    List.map
      (function
        | Entity entity -> Entity (prep_entity entity)
        | other -> other)
      tx_ops

let plain_scalar_tx_value = function
  | Int64 _ | Float _ | String _ | Symbol _ | Bool _ | Keyword _ | Uuid _ | Instant _ | Regex _ -> true
  | Ref _ | Nil | List _ | Vector _ | Map _ | Set _ | Tuple _ | TxRef | Ref_to _ -> false

let plain_explicit_attr_ok context db attr =
  attr <> "db/id"
  && not (String.starts_with ~prefix:"db/" attr)
  && not (context.resolve_context.is_reverse_ref attr)
  &&
  (match List.assoc_opt attr db.schema with
   | None -> true
   | Some spec ->
     spec.value_type = None
     && spec.unique = None
     && (not spec.is_component)
     && spec.tuple_attrs = None)
  && context.tuple_attrs_for_source db attr = []

(* A storage snapshot restores max_datom_e from max_eid, which excludes
   transaction IDs even when they appear as datom subjects. *)
let entity_is_new db e =
  e > db.max_datom_e && e <= Db.max_allocatable_entity_id

let rec attrs_have_assertions context db = function
  | [] -> false
  | (_, (Many_values [] | Many_entities [])) :: rest ->
    attrs_have_assertions context db rest
  | (attr, One_value (List [] | Vector [] | Set [])) :: rest
    when attr_expands_collection context db attr ->
    attrs_have_assertions context db rest
  | _ -> true

let try_single_explicit_op context tx_ops db =
  if context.tx_memo.active then None
  else
    let tx = db.max_tx + 1 in
    let emit_plain_fact entity_id d tx_data_rev =
      if entity_is_new db entity_id then
        d :: tx_data_rev
      else
        match context.existing_entity_attr_datoms db entity_id d.a with
        | [] -> d :: tx_data_rev
        | existing ->
          if List.exists (context.same_fact d) existing then tx_data_rev
          else
            match context.resolve_context.cardinality db d.a with
            | Many -> d :: tx_data_rev
            | One ->
              let retractions =
                match existing with
                | [ single ] -> [ { single with tx; added = false } ]
                | _ ->
                  existing
                  |> List.sort (Util.compare_datom Eavt)
                  |> List.map (fun old -> { old with tx; added = false })
              in
              d :: List.rev_append retractions tx_data_rev
    in
    (* Both collectors scan prior facts for duplicates. Bound the number
       of facts, counting even empty collections against the attr budget. *)
    let rec check_attrs remaining = function
      | [] -> true
      | _ when remaining = 0 -> false
      | (attr, tx_value) :: rest ->
        plain_explicit_attr_ok context db attr
        && (context.resolve_context.cardinality db attr = Many
            || (match tx_value with
                | Many_values (_ :: _ :: _) -> false
                | _ -> not (List.exists (fun (a2, _) -> String.equal a2 attr) rest)))
        && (match tx_value with
            | One_value v -> plain_scalar_tx_value v && check_attrs (remaining - 1) rest
            | Many_values [] -> check_attrs (remaining - 1) rest
            | Many_values vs -> check_values remaining vs rest
            | One_entity _ | Many_entities _ -> false)
    and check_values remaining values rest =
      match values with
      | [] -> check_attrs remaining rest
      | v :: vs ->
        remaining > 0 && plain_scalar_tx_value v && check_values (remaining - 1) vs rest
    in
    match tx_ops with
    | [ Entity { attrs; _ } ] when not (attrs_have_assertions context.resolve_context db attrs) -> None
    | [ Add (Entity_id raw_eid, attr, value) ]
      when plain_scalar_tx_value value && plain_explicit_attr_ok context db attr ->
      let entity_id = context.resolve_context.validate_entity_id raw_eid in
      let max_eid = context.resolve_context.max_eid_with_entity_id db.max_eid entity_id in
      let d = context.datom ~tx ~e:entity_id ~a:attr ~v:value () in
      let tx_data = List.rev (emit_plain_fact entity_id d []) in
      let db_after =
        { db with max_eid; max_tx = tx }
        |> (fun db -> context.refresh_db_indexes_with_tx_data db tx_data)
        |> context.refresh_db_identity
      in
      Some (db_after, tempid_map_order (ensure_current_tx_tempid empty_tempid_map tx), tx_data)
    | [ Entity { db_id = Some (Temp_id tempid); attrs = (_ :: _) as attrs } ]
      when not (is_current_tx_alias tempid) ->
      if not (check_attrs 32 attrs) then None
      else
        let entity_id = context.resolve_context.allocate_entity_id db.max_eid in
        let max_eid = context.resolve_context.max_eid_with_entity_id db.max_eid entity_id in
        let add_fact acc d =
          if List.exists (context.same_fact d) acc then acc else d :: acc
        in
        let rec collect_facts acc = function
          | [] -> List.rev acc
          | (attr, One_value v) :: rest ->
            collect_facts (add_fact acc (context.datom ~tx ~e:entity_id ~a:attr ~v ())) rest
          | (attr, Many_values vs) :: rest ->
            let acc =
              List.fold_left
                (fun acc v -> add_fact acc (context.datom ~tx ~e:entity_id ~a:attr ~v ()))
                acc
                vs
            in
            collect_facts acc rest
          | (_, (One_entity _ | Many_entities _)) :: rest -> collect_facts acc rest
        in
        let tx_data = collect_facts [] attrs in
        let db_after =
          { db with max_eid; max_tx = tx }
          |> (fun db -> context.refresh_db_indexes_with_tx_data db tx_data)
          |> context.refresh_db_identity
        in
        let tempids =
          remember_tempid empty_tempid_map tempid entity_id
          |> fun t -> ensure_current_tx_tempid t tx
          |> tempid_map_order
        in
        Some (db_after, tempids, tx_data)
    | [ Entity { db_id = Some (Entity_id raw_eid); attrs = (_ :: _) as attrs } ] ->
      if not (check_attrs 32 attrs) then None
      else
        let entity_id = context.resolve_context.validate_entity_id raw_eid in
        let rec collect_facts facts_rev = function
          | [] -> Some (List.rev facts_rev)
          | (attr, One_value v) :: rest ->
            let d = context.datom ~tx ~e:entity_id ~a:attr ~v () in
            if List.exists (fun d2 -> String.equal d2.a attr && d2.v = v) facts_rev then None
            else collect_facts (d :: facts_rev) rest
          | (attr, Many_values vs) :: rest ->
            let rec add_vs acc = function
              | [] -> Some acc
              | v :: vrest ->
                let d = context.datom ~tx ~e:entity_id ~a:attr ~v () in
                if List.exists (fun d2 -> String.equal d2.a attr && d2.v = v) acc then None
                else add_vs (d :: acc) vrest
            in
            (match add_vs facts_rev vs with
             | None -> None
             | Some acc -> collect_facts acc rest)
          | (_, (One_entity _ | Many_entities _)) :: _ -> None
        in
        (match collect_facts [] attrs with
         | None -> None
         | Some facts ->
           let tx_data =
             if entity_is_new db entity_id then facts
             else
               List.fold_left
                 (fun acc d -> emit_plain_fact entity_id d acc)
                 []
                 facts
               |> List.rev
           in
           let max_eid = context.resolve_context.max_eid_with_entity_id db.max_eid entity_id in
           let db_after =
             { db with max_eid; max_tx = tx }
             |> (fun db -> context.refresh_db_indexes_with_tx_data db tx_data)
             |> context.refresh_db_identity
           in
           Some (db_after, tempid_map_order (ensure_current_tx_tempid empty_tempid_map tx), tx_data))
    | _ -> None

let apply_tx context tx_ops db =
  if context.is_filtered db then invalid_arg "filtered db is read-only";
  match try_single_explicit_op context tx_ops db with
  | Some result -> result
  | None ->
  let tx_ops = assign_auto_tempids context db tx_ops in
  let tx_memo = context.tx_memo in
  (* The memo record is shared by every transaction, so a nested transaction
     (a Call fn that transacts) or an exception raised mid-tx must not leak
     this transaction's state into the outer one: save any enclosing state
     and restore it when this transaction ends or aborts. *)
  let saved_memo =
    if tx_memo.active then
      Some (tx_memo.base_max_eid, Hashtbl.copy tx_memo.datoms)
    else None
  in
  let restore_memo () =
    match saved_memo with
    | Some (base_max_eid, datoms) ->
      Hashtbl.reset tx_memo.datoms;
      Hashtbl.iter (Hashtbl.replace tx_memo.datoms) datoms;
      tx_memo.active <- true;
      tx_memo.base_max_eid <- base_max_eid
    | None ->
      (* The outermost transaction is over: the memo table is dead state
         until the next transaction and would otherwise retain every datom
         of the transaction that just ran. *)
      tx_memo.active <- false;
      if Hashtbl.length tx_memo.datoms > 0 then Hashtbl.reset tx_memo.datoms
  in
  protect ~finally:restore_memo @@ fun () ->
  tx_memo.active <- false;
  (* Mid-tx schema refresh is incremental: schema datoms appended to tx_data
     are recorded here and each refresh folds only the entities touched by
     the datoms seen since the previous refresh, instead of rescanning all
     of tx_data every time (O(n^2) on seed transactions). *)
  let pending_schema_rev = ref [] in
  let inc_tx_schema_opt : (entity_id, datom list) Hashtbl.t option ref = ref None in
  let get_inc_tx_schema () =
    match !inc_tx_schema_opt with
    | Some tbl -> tbl
    | None ->
      let tbl = Hashtbl.create 16 in
      inc_tx_schema_opt := Some tbl;
      tbl
  in
  (* removals already dropped from !current_schema by a previous incremental
     refresh — the removal sets below stay cumulative (the end-of-tx
     rebuild needs them all), so track what each refresh already applied *)
  let applied_removed_attrs = ref [] in
  let applied_removed_fields = ref [] in
  let append_tx_data tx_data_rev datom_tx_data =
    List.iter
      (fun d ->
        if d.a = "db/ident" || List.mem d.a context.schema_fields then begin
          pending_schema_rev := d :: !pending_schema_rev;
          if d.added then (
            let inc_tx_schema = get_inc_tx_schema () in
            Hashtbl.replace
              inc_tx_schema
              d.e
              (d :: Option.value (Hashtbl.find_opt inc_tx_schema d.e) ~default:[]))
        end)
      datom_tx_data;
    List.rev_append datom_tx_data tx_data_rev
  in
  let tx = db.max_tx + 1 in
  let current_schema = ref db.schema in
  let current_tx_fns = ref db.tx_fns in
  let removed_schema_attrs = ref [] in
  let removed_schema_fields = ref [] in
  let ignored_schema_entities = ref [] in
  let current_db () = { db with schema = !current_schema; tx_fns = !current_tx_fns } in
  let db_with_current_metadata tx_db =
    { tx_db with schema = !current_schema; tx_fns = !current_tx_fns }
  in
  let dedup_schema_facts datoms =
    (* first-occurrence (e,a,v) dedup, bucketed by (e,a) — same semantics
       as the whole-tx schema_datoms pass *)
    let seen = Hashtbl.create 8 in
    List.fold_left
      (fun acc d ->
        let key = d.e, d.a in
        match Hashtbl.find_opt seen key with
        | Some bucket when List.exists (context.same_fact d) bucket -> acc
        | Some bucket ->
          Hashtbl.replace seen key (d :: bucket);
          d :: acc
        | None ->
          Hashtbl.replace seen key [ d ];
          d :: acc)
      []
      datoms
    |> List.rev
  in
  let refresh_schema tx_db =
    match !pending_schema_rev with
    | [] -> ()
    | pending_rev ->
      pending_schema_rev := [];
      let touched =
        (* every entity with a fresh schema-relevant datom — including
           db/ident-only and retracted entities — mirrors the whole-tx
           schema_datoms pass's touched_schema_entities, ordered by last
           fresh datom so replacement order matches *)
        let last_pos = Hashtbl.create 8 in
        List.iteri (fun i d -> Hashtbl.replace last_pos d.e i) pending_rev;
        pending_rev
        |> List.map (fun d -> d.e)
        |> List.sort_uniq compare
        |> List.sort (fun e1 e2 ->
          compare (Hashtbl.find last_pos e1) (Hashtbl.find last_pos e2))
      in
      (match touched with
       | [] -> ()
       | _ ->
         let schema_db = db_with_current_metadata tx_db in
         let entity_datoms e =
           (* inc_tx_schema accumulates newest-first — the same order the
              whole-tx schema_datoms pass produces for asserted datoms *)
           let tx_datoms =
             match !inc_tx_schema_opt with
             | None -> []
             | Some tbl -> Option.value (Hashtbl.find_opt tbl e) ~default:[]
           in
           let actives =
             context.existing_entity_datoms schema_db e
             |> List.filter (fun d ->
               d.a = "db/ident" || List.mem d.a context.schema_fields)
           in
           dedup_schema_facts (tx_datoms @ actives)
         in
         let datoms = List.concat_map entity_datoms touched in
         (* apply each removal only once: the whole-tx pass re-derived
            every schema entity each refresh so re-stripping was harmless;
            here a stale removal would drop an attr whose entry an earlier
            batch already restored *)
         let new_removed_attrs =
           List.filter
             (fun a -> not (List.mem a !applied_removed_attrs))
             !removed_schema_attrs
         in
         let new_removed_field_attrs =
           !removed_schema_fields
           |> List.filter (fun p -> not (List.mem p !applied_removed_fields))
           |> List.map fst
         in
         applied_removed_attrs := !removed_schema_attrs;
         applied_removed_fields := !removed_schema_fields;
         (* mid-tx refreshes can see a partially-installed schema spec (e.g.
            db.type/tuple before its db/tupleTypes land); upstream does not
            revalidate the whole schema during a transaction *)
         current_schema
         := context.schema_from_transaction_datoms
              ~validate:false
              ~strict:false
              ~removed_attrs:new_removed_attrs
              ~removed_fields:!removed_schema_fields
              ~removed_field_attrs:new_removed_field_attrs
              ~ignored_schema_entities:!ignored_schema_entities
              !current_schema
              datoms)
  in
  (* upstream resolves a transaction strictly in mention order: explicit
     entity ids do not reserve ids before their datoms materialize, so a
     tempid may allocate the same id that a later explicit datom uses. *)
  let initial_max_eid = db.max_eid in
  let max_tx_seen = ref tx in
  let deferred_ops = ref [] in
  (* upstream ::value-tempids, keyed by resolved eid: a value-position
     tempid is cleared when that eid materializes as :e of an added datom
     or of a ::tx-redundant one (a redundant add, or a unique-identity
     upsert onto an existing entity). Populated by resolve_value_for_attr;
     materialized_eids records the tx-redundant side. *)
  let value_tempids : (entity_id, string) Hashtbl.t = Hashtbl.create 8 in
  let materialized_eids : (entity_id, unit) Hashtbl.t = Hashtbl.create 8 in
  (* deferral rolls back the immutable state tuple, but value_tempids and
     materialized_eids are mutable transaction-local bookkeeping: a failed
     op's partial resolutions must not survive the rollback, or validation
     would reject the transaction for eids only the discarded attempt
     allocated. the journals record every mutation the in-flight op makes;
     applying them in reverse order restores the exact pre-op state, so the
     bookkeeping is precise for nested-entity and upsert paths alike and
     costs nothing for operations that never defer *)
  let vt_journal : (entity_id * string option) list ref = ref [] in
  let mat_journal : entity_id list ref = ref [] in
  let mark_materialized eid =
    if not (Hashtbl.mem materialized_eids eid) then mat_journal := eid :: !mat_journal;
    Hashtbl.replace materialized_eids eid ()
  in
  let reset_tempid_journals () =
    vt_journal := [];
    mat_journal := []
  in
  let rollback_deferred_op () =
    (* The discarded operation may already have written fresh entity
       buckets. Clearing them alone would hide earlier successful writes.
       Use the surviving indexes for the rest of this attempt. *)
    if tx_memo.active then begin
      tx_memo.active <- false;
      Hashtbl.reset tx_memo.datoms
    end;
    List.iter
      (fun (eid, previous) ->
        match previous with
        | Some tempid -> Hashtbl.replace value_tempids eid tempid
        | None -> Hashtbl.remove value_tempids eid)
      !vt_journal;
    List.iter (Hashtbl.remove materialized_eids) !mat_journal;
    reset_tempid_journals ()
  in
  let advance_max_eid_for_tx_data max_eid datom_tx_data =
    List.fold_left
      (fun max_eid d ->
        if d.added then
          context.resolve_context.max_eid_with_entity_id max_eid d.e
        else
          max_eid)
      max_eid
      datom_tx_data
  in
  let explicit_entity_position max_eid = function
    | Entity_id e when e >= 0 -> context.resolve_context.max_eid_with_entity_id max_eid e
    | _ -> max_eid
  in
  let advance_max_eid_for_raw_datom max_eid d =
    if d.added then
      context.resolve_context.max_eid_in_value
        (context.resolve_context.max_eid_with_entity_id max_eid d.e)
        d.v
    else
      max_eid
  in
  let validate_tempid_usage tx_data =
    (* no value-position tempid ever appeared, so there is nothing to
       materialize or report — skip the tx_data scan entirely *)
    if Hashtbl.length value_tempids = 0 then () else begin
    List.iter
      (fun d -> if d.added then Hashtbl.remove value_tempids d.e)
      tx_data;
    let unused =
      Hashtbl.fold
        (fun eid tempid acc ->
          if Hashtbl.mem materialized_eids eid then acc else tempid :: acc)
        value_tempids
        []
      |> List.sort String.compare
    in
    match unused with
    | [] -> ()
    | tempids ->
      invalid_arg
        ("Tempids used only as value in transaction: ("
         ^ String.concat " " tempids
         ^ ")")
    end
  in
  let remember_removed_schema_ident entity_id ident =
    if not (List.mem ident !removed_schema_attrs) then
      removed_schema_attrs := ident :: !removed_schema_attrs;
    if not (List.mem entity_id !ignored_schema_entities) then
      ignored_schema_entities := entity_id :: !ignored_schema_entities
  in
  let note_schema_ident_retraction datoms entity_id = function
    | Some (Keyword ident) -> remember_removed_schema_ident entity_id ident
    | None ->
      (match context.current_attr_value datoms entity_id "db/ident" with
       | Some (Keyword ident) -> remember_removed_schema_ident entity_id ident
       | _ -> ())
    | Some _ -> ()
  in
  let note_schema_field_retraction datoms entity_id field =
    if List.mem field context.schema_fields then
      match context.current_attr_value datoms entity_id "db/ident" with
      | Some (Keyword ident) ->
        let removed = ident, field in
        if not (List.mem removed !removed_schema_fields) then
          removed_schema_fields := removed :: !removed_schema_fields
      | _ -> ()
  in
  let add_resolved_attr_value e attr value (datoms, max_eid, tempids, tx_data) =
    let db = current_db () in
    let emitted_e, _, _ = context.normalize_entity_attr_value db e attr value in
    let datoms, datom_tx_data = context.add_entity_attr_value db tx datoms e attr value in
    (* a requested add whose fact already holds produces no tx_data — upstream
       records it in ::tx-redundant, which still clears the value-tempid
       bound to the emitted datom's e *)
    if datom_tx_data = [] then mark_materialized emitted_e;
    let max_eid = advance_max_eid_for_tx_data max_eid datom_tx_data in
    let tx_data = append_tx_data tx_data datom_tx_data in
    (* upstream updates the schema after each schema-field datom, so later
       datoms of the same entity see it *)
    (if attr = "db/ident" || List.mem attr context.schema_fields then
       refresh_schema datoms);
    datoms, max_eid, tempids, tx_data
  in
  let tuple_identity_target_for_add datoms e attr value =
    let db = current_db () in
    context.tuple_attrs_for_source db attr
    |> List.find_map (fun (tuple_attr, source_attrs) ->
      if context.is_unique_identity db tuple_attr then
        let values =
          List.map
            (fun source_attr ->
              if source_attr = attr then Some value
              else context.current_attr_value datoms e source_attr)
            source_attrs
        in
        if List.for_all Option.is_some values then
          match context.resolve_context.entid datoms tuple_attr (Tuple values) with
          | Some target_e when target_e <> e -> Some target_e
          | _ -> None
        else
          None
      else
        None)
  in
  let resolve_add_tempid datoms max_eid tempids tx_data tempid attr value =
    let db = current_db () in
    if context.is_unique_identity db attr then
      match context.resolve_context.entid datoms attr value, tempid_map_find tempids tempid with
      | Some target_e, Some old_e when old_e <> target_e ->
        raise (Retry_upsert (tempid, old_e, target_e, tempids))
      | Some target_e, _ ->
        mark_materialized target_e;
        target_e, datoms, context.resolve_context.max_eid_with_entity_id max_eid target_e, remember_tempid tempids tempid target_e, tx_data
      | None, _ ->
        let e, max_eid, tempids = resolve_entity_ref context.resolve_context db datoms tx max_eid tempids (Temp_id tempid) in
        e, datoms, max_eid, tempids, tx_data
    else
      let e, max_eid, tempids = resolve_entity_ref context.resolve_context db datoms tx max_eid tempids (Temp_id tempid) in
      match tuple_identity_target_for_add datoms e attr value with
      | Some target_e ->
        raise (Retry_upsert (tempid, e, target_e, tempids))
      | None -> e, datoms, max_eid, tempids, tx_data
  in
  let is_forward_nested_attr = function
    | attr, (One_entity _ | Many_entities _) -> not (context.resolve_context.is_reverse_ref attr)
    | _ -> false
  in
  let has_only_forward_nested_attrs (entity : tx_entity) =
    entity.attrs <> [] && List.for_all is_forward_nested_attr entity.attrs
  in
  let rec tx_value_has_schema_fields = function
    | One_value _ | Many_values _ -> false
    | One_entity entity -> tx_entity_has_schema_fields entity
    | Many_entities entities -> List.exists tx_entity_has_schema_fields entities
  and tx_entity_has_schema_fields entity =
    entity.attrs
    |> List.exists (fun (attr, value) -> attr = "db/ident" || List.mem attr context.schema_fields || tx_value_has_schema_fields value)
  in
  let tx_op_affects_schema = function
    | Add (_, attr, _) | Raw_datom { a = attr; _ } ->
      attr = "db/ident" || List.mem attr context.schema_fields
    | Entity entity -> tx_entity_has_schema_fields entity
    | Retract _ | RetractEntity _ | RetractAttr _ -> true
    | CompareAndSet (_, attr, _, _) -> attr = "db/ident" || List.mem attr context.schema_fields
    | InstallTxFn _ | CallIdent _ | Call _ -> false
  in
  let resolve_transaction_function_ref datoms max_eid tempids entity_ref =
    match entity_ref with
    | Ident ident ->
      (match context.resolve_context.entid datoms context.resolve_context.ident_attr (Keyword ident) with
       | Some e -> e, context.resolve_context.max_eid_with_entity_id max_eid e, tempids
       | None -> invalid_arg ("Cannot find entity for transaction fn: " ^ ident))
    | _ ->
      resolve_entity_ref context.resolve_context (current_db ()) datoms tx max_eid tempids entity_ref
  in
  let resolve_call_args datoms max_eid tempids args =
    args
    |> List.fold_left
         (fun (args, max_eid, tempids) arg ->
           let arg, max_eid, tempids = resolve_value context.resolve_context (current_db ()) datoms tx max_eid tempids arg in
           arg :: args, max_eid, tempids)
         ([], max_eid, tempids)
    |> fun (args, max_eid, tempids) -> List.rev args, max_eid, tempids
  in
  let rec apply_op (datoms, max_eid, tempids, tx_data) tx_op =
    let db = current_db () in
    match tx_op with
    | Add (e, a, v) ->
      let e, v, datoms, max_eid, tempids, tx_data =
        match e with
        | Temp_id tempid ->
          let v, max_eid, tempids = resolve_value_for_attr ~value_tempids ~vt_journal context.resolve_context db a datoms tx max_eid tempids v in
          let e, datoms, max_eid, tempids, tx_data =
            resolve_add_tempid datoms max_eid tempids tx_data tempid a v
          in
          e, v, datoms, max_eid, tempids, tx_data
        | entity_ref ->
          (* upstream resolves ref-value tempids before the op's own entity
             position produces any allocation effect: on an empty db,
             [:db/add 1 :friend -3] binds -3 to 1 itself, merging the two.
             so the value resolves before the entity ref and before the
             explicit-id advance. *)
          let v, max_eid, tempids = resolve_value_for_attr ~value_tempids ~vt_journal context.resolve_context db a datoms tx max_eid tempids v in
          let e, max_eid, tempids = resolve_entity_ref context.resolve_context db datoms tx max_eid tempids entity_ref in
          let max_eid = explicit_entity_position max_eid entity_ref in
          e, v, datoms, max_eid, tempids, tx_data
      in
      let d = context.datom ~tx ~e ~a ~v () in
      let datoms, datom_tx_data = context.add_user_datom_with_report db tx datoms d in
      if datom_tx_data = [] then mark_materialized e;
      let max_eid = advance_max_eid_for_tx_data max_eid datom_tx_data in
      datoms, max_eid, tempids, append_tx_data tx_data datom_tx_data
    | Retract (e, a, value) ->
      let e, max_eid, tempids = resolve_optional_existing_entity_ref context.resolve_context db datoms tx max_eid tempids e in
      (match e with
       | None -> datoms, max_eid, tempids, tx_data
       | Some e ->
         let value, max_eid, tempids = resolve_optional_value_for_attr ~value_tempids ~vt_journal context.resolve_context db a datoms tx max_eid tempids value in
         if a = "db/ident" then note_schema_ident_retraction datoms e value;
         note_schema_field_retraction datoms e a;
         let datoms, datom_tx_data = context.retract_user_attr_with_report db tx datoms e a value in
         datoms, max_eid, tempids, append_tx_data tx_data datom_tx_data)
    | RetractEntity e ->
      let e, max_eid, tempids = resolve_optional_existing_entity_ref context.resolve_context db datoms tx max_eid tempids e in
      (match e with
       | None -> datoms, max_eid, tempids, tx_data
       | Some e ->
         note_schema_ident_retraction datoms e None;
         let datoms, datom_tx_data = context.retract_entity_with_report db tx datoms e in
         datoms, max_eid, tempids, append_tx_data tx_data datom_tx_data)
    | RetractAttr (e, a) ->
      let e, max_eid, tempids = resolve_optional_existing_entity_ref context.resolve_context db datoms tx max_eid tempids e in
      (match e with
       | None -> datoms, max_eid, tempids, tx_data
       | Some e ->
         if a = "db/ident" then note_schema_ident_retraction datoms e None;
         note_schema_field_retraction datoms e a;
         let datoms, datom_tx_data = context.retract_user_attr_with_report db tx datoms e a None in
         datoms, max_eid, tempids, append_tx_data tx_data datom_tx_data)
    | CompareAndSet (entity_ref, a, expected, new_value) ->
      let e, max_eid, tempids = resolve_existing_entity_ref context.resolve_context db datoms tx max_eid tempids entity_ref in
      let max_eid = explicit_entity_position max_eid entity_ref in
      let expected, max_eid, tempids = resolve_optional_value_for_attr ~value_tempids ~vt_journal context.resolve_context db a datoms tx max_eid tempids expected in
      let new_value, max_eid, tempids = resolve_value_for_attr ~value_tempids ~vt_journal context.resolve_context db a datoms tx max_eid tempids new_value in
      let tx_db = db_with_current_metadata datoms in
      if not (context.compare_and_set_matches tx_db e a expected) then
        invalid_arg (context.compare_and_set_failure_message tx_db e a expected);
      let d = context.datom ~tx ~e ~a ~v:new_value () in
      let datoms, datom_tx_data = context.add_user_datom_with_report db tx datoms d in
      if datom_tx_data = [] then mark_materialized e;
      let max_eid = advance_max_eid_for_tx_data max_eid datom_tx_data in
      datoms, max_eid, tempids, append_tx_data tx_data datom_tx_data
    | Raw_datom d ->
      let d = context.normalize_datom_for_schema db.schema d in
      max_tx_seen := max !max_tx_seen d.tx;
      if d.added then
        (* Raw datoms are the init/restore representation: like init-max-eid
           upstream, processing one covers both its entity position and entity
           ids in ref values. Do this whether or not the fact was redundant;
           a raw mention is part of the restore allocation base. *)
        let max_eid = advance_max_eid_for_raw_datom max_eid d in
        let datoms, datom_tx_data =
          context.add_active_datom_with_report ~allow_tuple:true ~validate_value:false db d.tx datoms d
        in
        if datom_tx_data = [] then mark_materialized d.e;
        let max_eid = advance_max_eid_for_tx_data max_eid datom_tx_data in
        datoms, max_eid, tempids, append_tx_data tx_data datom_tx_data
      else
        begin
        if d.a = "db/ident" then note_schema_ident_retraction datoms d.e (Some d.v);
        note_schema_field_retraction datoms d.e d.a;
        (* upstream: a (d/datom e a v tx false) item desugars to
           [:db/retract e a v]; nil v takes the retract-all branch
           (retract_attr, incl. components), non-nil exact-matches *)
        let datoms, datom_tx_data =
          context.retract_user_attr_with_report db d.tx datoms d.e d.a
            (match d.v with Nil -> None | v -> Some v)
        in
        datoms, max_eid, tempids, append_tx_data tx_data datom_tx_data
        end
    | Call f ->
      let db_for_call = { (db_with_current_metadata datoms) with max_eid } in
      apply_ops (datoms, max_eid, tempids, tx_data) (f db_for_call)
    | InstallTxFn (entity_ref, f) ->
      let e, max_eid, tempids = resolve_transaction_function_ref datoms max_eid tempids entity_ref in
      current_tx_fns := (e, f) :: List.remove_assoc e !current_tx_fns;
      datoms, max_eid, tempids, tx_data
    | CallIdent (entity_ref, args) ->
      let e, max_eid, tempids = resolve_transaction_function_ref datoms max_eid tempids entity_ref in
      let args, max_eid, tempids = resolve_call_args datoms max_eid tempids args in
      (match List.assoc_opt e !current_tx_fns with
       | Some f ->
         let db_for_call = { (db_with_current_metadata datoms) with max_eid } in
         apply_ops (datoms, max_eid, tempids, tx_data) (f db_for_call args)
       | None -> invalid_arg "Entity expected to have transaction function metadata")
    | Entity entity
      when not (attrs_have_assertions context.resolve_context db entity.attrs)
           && not (has_current_tx_alias entity.db_id) ->
      datoms, max_eid, tempids, tx_data
    | Entity entity ->
      let datoms, max_eid, tempids, tx_data, _ =
        apply_entity_map (datoms, max_eid, tempids, tx_data) entity
      in
      datoms, max_eid, tempids, tx_data
  and apply_entity_map (datoms, max_eid, tempids, tx_data) entity =
    let db = current_db () in
    let entity =
      { entity with attrs = List.filter (fun (attr, _) -> attr <> "db/id") entity.attrs }
    in
    if entity.db_id = None && has_only_forward_nested_attrs entity then
      apply_nested_first_entity_map (datoms, max_eid, tempids, tx_data) entity
    else
      (* Upsert probes resolve non-strictly against the pre-entity datoms:
         unresolvable refs keep their raw form and simply never match. Strict
         resolution happens per attr at add time, matching upstream's
         sequential [:db/add] resolution order. *)
      let probe_attrs =
        let probe_attrs, _, _ =
          List.fold_left
            (fun (probe_attrs, max_eid, tempids) (attr, tx_value) ->
              match
                (try
                   Some
                     (resolve_tx_value_for_attr
                        context.resolve_context
                        db
                        attr
                        datoms
                        tx
                        max_eid
                        tempids
                        tx_value)
                 with Invalid_argument _ | Unresolved_lookup_ref _ -> None)
              with
              | Some (tx_value, max_eid, tempids) ->
                (attr, tx_value) :: probe_attrs, max_eid, tempids
              | None -> (attr, tx_value) :: probe_attrs, max_eid, tempids)
            ([], max_eid, tempids)
            entity.attrs
        in
        List.rev probe_attrs
      in
      let db_id_ref =
        match entity.db_id with
        | Some (Entity_id e) when e < 0 ->
          (* upstream datascript: a negative integer :db/id is a tempid *)
          Some (Temp_id (string_of_int e))
        | db_id -> db_id
      in
      (* upstream explode semantics: a plain tempid entity id is not allocated
         at entity level but on first mention in the exploded op stream, so a
         nested entity preceding the parent's first scalar attr allocates
         before the parent. Upserted and explicit entities resolve eagerly,
         like upstream's allocate-eid / entity-position handling. *)
      let prebound, pending_ref, datoms, max_eid, tempids, tx_data =
        match db_id_ref with
        | Some (Temp_id tempid) when not (is_current_tx_alias tempid) ->
          (match context.entity_unique_identity db datoms probe_attrs with
           | Some target_e ->
             let datoms, tempids, tx_data =
               match tempid_map_find tempids tempid with
               | Some old_e when old_e <> target_e ->
                 raise (Retry_upsert (tempid, old_e, target_e, tempids))
               | Some _ -> datoms, tempids, tx_data
               | None -> datoms, remember_tempid tempids tempid target_e, tx_data
             in
             (* unique-identity upsert onto an existing entity: the cljs
                ::tx-redundant (datom upserted-eid nil nil tx0) marker *)
             mark_materialized target_e;
             Some target_e, None, datoms, context.resolve_context.max_eid_with_entity_id max_eid target_e, tempids, tx_data
           | None -> None, Some (Temp_id tempid), datoms, max_eid, tempids, tx_data)
        | Some entity_ref ->
          let e, max_eid, tempids = resolve_entity_ref context.resolve_context db datoms tx max_eid tempids entity_ref in
          context.validate_explicit_upsert_target db datoms e probe_attrs;
          Some e, Some entity_ref, datoms, max_eid, tempids, tx_data
        | None ->
          let max_eid_for_allocation = max_eid in
          let e = context.resolve_context.allocate_entity_id max_eid_for_allocation in
          (match context.entity_unique_identity db datoms probe_attrs with
           | Some e ->
             mark_materialized e;
             Some e, None, datoms, context.resolve_context.max_eid_with_entity_id max_eid e, tempids, tx_data
           | None -> Some e, None, datoms, context.resolve_context.max_eid_with_entity_id max_eid e, tempids, tx_data)
      in
      let parent_memo = ref prebound in
      (* upstream advances max-eid for explicit entity ids positionally when
         the first op mentioning the entity is processed — independent of
         whether the datom is newly added — so an explicit entity whose first
         emission follows a nested entity does not advance max-eid before the
         nested allocation. *)
      let explicit_advance_pending =
        ref (match db_id_ref with Some (Entity_id x) when x >= 0 -> db_id_ref | _ -> None)
      in
      let ensure_parent datoms max_eid tempids =
        let max_eid =
          match !explicit_advance_pending with
          | Some entity_ref ->
            explicit_advance_pending := None;
            explicit_entity_position max_eid entity_ref
          | None -> max_eid
        in
        match !parent_memo with
        | Some e -> e, max_eid, tempids
        | None ->
          (match pending_ref with
           | Some entity_ref ->
             let e, max_eid, tempids =
               resolve_entity_ref context.resolve_context db datoms tx max_eid tempids entity_ref
             in
             parent_memo := Some e;
             e, max_eid, tempids
           | None -> invalid_arg "entity id was never bound")
      in
      let tuple_identity_lookup_writes =
        match !parent_memo with
        | None -> []
        | Some e ->
          probe_attrs
          |> List.filter_map (function
            | attr, One_value value when context.is_tuple_attr db attr && context.is_unique_identity db attr ->
              (match context.resolve_context.entid datoms attr value with
               | Some target_e when target_e = e -> Some (attr, value)
               | _ -> None)
            | _ -> None)
      in
      let tuple_identity_write_was_lookup attr value =
        List.exists
          (fun (lookup_attr, lookup_value) ->
            lookup_attr = attr && context.value_equal lookup_value value)
          tuple_identity_lookup_writes
      in
      let add_entity_map_attr_value
            parent_e
            attr
            value
            (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes)
        =
        let db = current_db () in
        let actual_e, actual_attr, actual_value = context.normalize_entity_attr_value db parent_e attr value in
        if context.is_tuple_attr db actual_attr then
          if tuple_identity_write_was_lookup actual_attr actual_value then
            datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes
          else
            ( datoms
            , max_eid
            , tempids
            
            , tx_data
            , tuple_sources
            , (actual_e, actual_attr, actual_value) :: direct_tuple_writes )
        else if context.tuple_attrs_for_source db actual_attr <> [] then
          let datoms, datom_tx_data =
            context.add_active_datom_with_report db tx datoms (context.datom ~tx ~e:actual_e ~a:actual_attr ~v:actual_value ())
          in
          if datom_tx_data = [] then mark_materialized actual_e;
          let max_eid = advance_max_eid_for_tx_data max_eid datom_tx_data in
          ( datoms
          , max_eid
          , tempids
          
          , append_tx_data tx_data datom_tx_data
          , (actual_e, actual_attr) :: tuple_sources
          , direct_tuple_writes )
        else
          let datoms, max_eid, tempids, tx_data =
            add_resolved_attr_value parent_e attr value (datoms, max_eid, tempids, tx_data)
          in
          datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes
      in
      (* upstream injects the parent reference into the nested entity map
         with (assoc v (reverse-ref a) eid) — plain map assoc: an existing
         key is replaced in place, silently dropping the nested entity's own
         value for that attribute, while a new key is appended.  The parent
         link then materializes through the nested entity's own reverse-attr
         emission, in the injected key's positional stream position. *)
      let inject_back_ref attr back_value (nested : tx_entity) =
        let back_attr = context.resolve_context.reverse_ref attr in
        let attrs, replaced =
          List.fold_left
            (fun (acc, replaced) (a, v) ->
               if a = back_attr && not replaced then (acc @ [ a, back_value ], true)
               else (acc @ [ a, v ], replaced))
            ([], false)
            nested.attrs
        in
        let attrs = if replaced then attrs else attrs @ [ back_attr, back_value ] in
        { nested with attrs }
      in
      let apply_nested_entity
            attr
            (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes)
            (nested : tx_entity)
        =
        let db = current_db () in
        if context.resolve_context.is_reverse_ref attr then
          begin
          if not (context.resolve_context.is_ref_attr db (context.resolve_context.reverse_ref attr)) then
            invalid_arg "reverse nested entity attribute requires ref schema";
          (* upstream passes the parent's unresolved :db/id into the nested
             map; resolving it symbolically here allocates the parent tempid
             on first mention, in stream position order. *)
          let back_value =
            match !parent_memo with
            | Some e -> One_value (Ref e)
            | None ->
              (match pending_ref with
               | Some entity_ref -> One_value (Ref_to entity_ref)
               | None -> invalid_arg "entity id was never bound")
          in
          let nested = inject_back_ref attr back_value nested in
          let datoms, max_eid, tempids, tx_data, _ =
            apply_entity_map (datoms, max_eid, tempids, tx_data) nested
          in
          datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes
          end
        else
          begin
          if not (context.resolve_context.is_ref_attr db attr) then
            invalid_arg "nested entity attribute requires ref schema";
          let back_value =
            match !parent_memo with
            | Some e -> One_value (Ref e)
            | None ->
              (match pending_ref with
               | Some entity_ref -> One_value (Ref_to entity_ref)
               | None -> invalid_arg "entity id was never bound")
          in
          let nested = inject_back_ref attr back_value nested in
          let datoms, max_eid, tempids, tx_data, _ =
            apply_entity_map (datoms, max_eid, tempids, tx_data) nested
          in
          datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes
          end
      in
      let emit attr value (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes) =
        let e, max_eid, tempids = ensure_parent datoms max_eid tempids in
        add_entity_map_attr_value e attr value (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes)
      in
      let apply_attr (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes) (attr, tx_value) =
        let db = current_db () in
        (* upstream explodes collections into one db/add per member and
           processes them as a stream: each member's value resolution is
           interleaved with the earlier members' emissions rather than
           resolved in bulk upfront, so a fresh tempid member allocates in
           stream position — after the parent when an earlier emitted op
           already mentioned it. For reverse refs the emitted op places the
           parent in the value position, which upstream resolves before the
           entity position, so the parent allocates before the reverse
           member. *)
        let datoms, max_eid, tempids =
          let reverse_emits_values =
            match tx_value with
            | One_value (List (_ :: _) | Vector (_ :: _) | Set (_ :: _)) -> true
            | One_value (List [] | Vector [] | Set []) -> false
            | One_value _ -> true
            | Many_values (_ :: _) -> true
            | Many_values [] | One_entity _ | Many_entities _ -> false
          in
          if reverse_emits_values && context.resolve_context.is_reverse_ref attr then
            (* scalar reverse refs emit [:db/add v straight-a parent], where the
               parent sits in the value position and resolves before the entity
               position — allocate the parent first. Nested entities under a
               reverse ref are independent stream ops, and empty collections
               emit nothing at all, so neither may force the parent's
               allocation here. *)
            let _, max_eid, tempids = ensure_parent datoms max_eid tempids in
            datoms, max_eid, tempids
          else datoms, max_eid, tempids
        in
        let resolve_one datoms max_eid tempids value =
          let resolved, max_eid, tempids =
            resolve_tx_value_for_attr ~value_tempids ~vt_journal context.resolve_context db attr datoms tx max_eid tempids (One_value value)
          in
          match resolved with
          | One_value v -> v, max_eid, tempids
          | Many_values _ | One_entity _ | Many_entities _ -> invalid_arg "unexpected resolved collection member"
        in
        let emit_each values (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes) =
          List.fold_left
            (fun (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes) value ->
              let value, max_eid, tempids = resolve_one datoms max_eid tempids value in
              emit attr value (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes))
            (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes)
            values
        in
        match tx_value with
        | One_value ((List values | Vector values) as coll) when attr_expands_collection context.resolve_context db attr && not (ref_lookup_collection_value context.resolve_context db coll) ->
          emit_each values (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes)
        | One_value (Set values) when attr_expands_collection context.resolve_context db attr ->
          emit_each values (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes)
        | One_value value ->
          let value, max_eid, tempids = resolve_one datoms max_eid tempids value in
          emit attr value (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes)
        | Many_values values ->
          emit_each values (datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes)
        | One_entity nested ->
          let state = datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes in
          if context.resolve_context.is_reverse_ref attr || context.resolve_context.is_ref_attr db attr then
            apply_nested_entity attr state nested
          else
            emit attr (Map (map_entries_of_tx_entity nested)) state
        | Many_entities [] when attr_expands_collection context.resolve_context db attr ->
          datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes
        | Many_entities nested_entities ->
          let state = datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes in
          if context.resolve_context.is_reverse_ref attr || context.resolve_context.is_ref_attr db attr then
            List.fold_left (apply_nested_entity attr) state nested_entities
          else
            emit attr
              (Set (List.map (fun nested -> Map (map_entries_of_tx_entity nested)) nested_entities))
              state
      in
      let datoms, max_eid, tempids, tx_data, tuple_sources, direct_tuple_writes =
        List.fold_left apply_attr (datoms, max_eid, tempids, tx_data, [], []) entity.attrs
      in
      let tuple_sources =
        List.sort_uniq
          (fun (left_e, left_a) (right_e, right_a) ->
            let cmp = compare left_e right_e in
            if cmp <> 0 then cmp else Util.compare_attr left_a right_a)
          tuple_sources
      in
      let datoms, tx_data =
        List.fold_left
          (fun (datoms, tx_data) (entity_id, source_attr) ->
            let datoms, tuple_tx_data = context.refresh_tuple_attrs_for_source db tx datoms entity_id source_attr [] in
            datoms, append_tx_data tx_data tuple_tx_data)
          (datoms, tx_data)
          tuple_sources
      in
      List.iter
        (fun (e, a, v) ->
          if not (context.tuple_direct_write_matches_sources db datoms (context.datom ~tx ~e ~a ~v ())) then
            invalid_arg "cannot modify tuple attributes directly")
        direct_tuple_writes;
      let e, max_eid, tempids = ensure_parent datoms max_eid tempids in
      datoms, max_eid, tempids, tx_data, e
  and apply_nested_first_entity_map state entity =
      let db = current_db () in
      let transact_nested state nested =
        let datoms, max_eid, tempids, tx_data, nested_e =
          apply_entity_map state nested
        in
        (datoms, max_eid, tempids, tx_data), Ref nested_e
      in
      let transact_nested_attr (state, attrs) (attr, tx_value) =
        if not (context.resolve_context.is_ref_attr db attr) then
          invalid_arg "nested entity attribute requires ref schema";
        match tx_value with
        | One_entity nested ->
          let state, ref_value = transact_nested state nested in
          state, (attr, One_value ref_value) :: attrs
        | Many_entities nested_entities ->
          let state, values =
            List.fold_left
              (fun (state, values) nested ->
                let state, ref_value = transact_nested state nested in
                state, ref_value :: values)
              (state, [])
              nested_entities
          in
          state, (attr, Many_values (List.rev values)) :: attrs
        | One_value _ | Many_values _ -> state, attrs
      in
      let (datoms, max_eid, tempids, tx_data), attrs =
        List.fold_left transact_nested_attr (state, []) entity.attrs
      in
      let attrs = List.rev attrs in
      let e, max_eid =
        match context.entity_unique_identity db datoms attrs with
        | Some e ->
          mark_materialized e;
          e, context.resolve_context.max_eid_with_entity_id max_eid e
        | None ->
          let max_eid_for_allocation = max_eid in
          let e = context.resolve_context.allocate_entity_id max_eid_for_allocation in
          e, context.resolve_context.max_eid_with_entity_id max_eid e
      in
      let apply_attr (datoms, max_eid, tempids, tx_data) (attr, tx_value) =
        match tx_value with
        | One_value value -> add_resolved_attr_value e attr value (datoms, max_eid, tempids, tx_data)
        | Many_values values ->
          List.fold_left
            (fun state value -> add_resolved_attr_value e attr value state)
            (datoms, max_eid, tempids, tx_data)
            values
        | One_entity _ | Many_entities _ -> datoms, max_eid, tempids, tx_data
      in
      let datoms, max_eid, tempids, tx_data =
        List.fold_left apply_attr (datoms, max_eid, tempids, tx_data) attrs
      in
      datoms, max_eid, tempids, tx_data, e
  and try_apply_bulk_explicit_entities () =
    let rec has_complex_ref_value value =
      match value with
      | Ref_to _ | TxRef -> true
      | List values | Vector values | Set values -> List.exists has_complex_ref_value values
      | Map entries ->
        List.exists
          (fun (key, value) -> has_complex_ref_value key || has_complex_ref_value value)
          entries
      | Tuple values ->
        List.exists
          (function
            | None -> false
            | Some value -> has_complex_ref_value value)
          values
      | Nil | Int64 _ | Float _ | String _ | Symbol _ | Bool _ | Keyword _ | Uuid _ | Instant _ | Regex _ | Ref _ -> false
    in
    let schema_has_unique =
      List.exists (fun (_, spec) -> spec.unique <> None) db.schema
    in
    let unique_attr attr =
      attr = "db/ident"
      || (schema_has_unique
          &&
          match List.assoc_opt attr db.schema with
          | Some { unique = Some _; _ } -> true
          | _ -> false)
    in
    let attr_is_supported attr =
      attr <> "db/id"
      && not (String.starts_with ~prefix:"db/" attr)
      && not (context.resolve_context.is_reverse_ref attr)
      &&
      (match List.assoc_opt attr db.schema with
       | Some { value_type = Some (TupleType | StringType | KeywordType | NumberType | UuidType | InstantType); _ } ->
         false
       | Some { value_type = Some RefType | None; _ } | None -> true)
      && not (context.is_tuple_attr db attr)
      && context.tuple_attrs_for_source db attr = []
    in
    let simple_lookup_value = function
      | Nil | Ref_to _ | TxRef | List _ | Vector _ | Map _ | Set _ | Tuple _ -> false
      | Int64 _ | Float _ | String _ | Symbol _ | Bool _ | Keyword _ | Uuid _ | Instant _ | Regex _ | Ref _ -> true
    in
    let supported_ref_lookup = function
      | Ref_to (Lookup_ref (lookup_attr, lookup_value)) ->
        unique_attr lookup_attr && simple_lookup_value lookup_value
      | _ -> false
    in
    let supported_value attr value =
      value <> Nil
      &&
      if context.resolve_context.is_ref_attr db attr then
        match value with
        | Ref _ | Int64 _ -> true
        | value when supported_ref_lookup value -> true
        | _ -> false
      else
        not (has_complex_ref_value value)
    in
    let supported_tx_value attr = function
      | One_value (List _ | Vector _ | Set _) when context.resolve_context.cardinality db attr = Many ->
        false
      | One_value value | Many_values [ value ] -> supported_value attr value
      | Many_values values -> List.for_all (supported_value attr) values
      | One_entity _ | Many_entities _ -> false
    in
    let supported_entity = function
      | Entity ({ db_id = Some (Entity_id _ | Temp_id _); attrs } as entity) ->
        not (has_current_tx_alias entity.db_id)
        && attrs <> []
        && List.for_all (fun (attr, tx_value) -> attr_is_supported attr && supported_tx_value attr tx_value) attrs
      | _ -> false
    in
    let supported_add = function
      | Add (Entity_id _, attr, value) ->
        attr_is_supported attr
        && supported_value attr value
      | Add (Lookup_ref (lookup_attr, lookup_value), attr, value) ->
        unique_attr lookup_attr
        && supported_value lookup_attr lookup_value
        && attr_is_supported attr
        && supported_value attr value
      | Add (Temp_id tempid, attr, value) ->
        not (is_current_tx_alias tempid)
        && attr_is_supported attr
        && supported_value attr value
      | _ -> false
    in
    let supported_retract = function
      | Retract (Entity_id _, attr, value) ->
        (* component attrs cascade into child-entity retractions — that
           machinery stays on the slow path *)
        attr_is_supported attr
        && not
             (match List.assoc_opt attr db.schema with
              | Some spec -> spec.is_component
              | None -> false)
        &&
        (match value with
         | None -> true
         | Some value -> supported_value attr value)
      | _ -> false
    in
    let supported_tx_op tx_op =
      supported_entity tx_op || supported_add tx_op || supported_retract tx_op
    in
    let duplicate_cardinality_one attrs =
      let rec small_loop = function
        | [] -> false
        | (attr, tx_value) :: rest ->
          if context.resolve_context.cardinality db attr = One then
            (match tx_value with
             | Many_values (_ :: _ :: _) -> true
             | _ -> List.exists (fun (a2, _) -> a2 = attr) rest || small_loop rest)
          else small_loop rest
      in
      let rec is_small n = function
        | [] -> true
        | _ :: rest -> if n = 0 then false else is_small (n - 1) rest
      in
      if is_small 16 attrs then small_loop attrs
      else
        let seen = Hashtbl.create (List.length attrs) in
        List.exists
          (fun (attr, tx_value) ->
            context.resolve_context.cardinality db attr = One
            &&
            match tx_value with
            | Many_values (_ :: _ :: _) -> true
            | _ ->
              if Hashtbl.mem seen attr then true
              else (
                Hashtbl.add seen attr ();
                false))
          attrs
    in
    let entity_facts_have_dup facts =
      let rec loop = function
        | [] -> false
        | d :: rest ->
          List.exists (fun d2 -> d2.a = d.a && d2.v = d.v) rest || loop rest
      in
      let rec is_small n = function
        | [] -> true
        | _ :: rest -> if n = 0 then false else is_small (n - 1) rest
      in
      if is_small 16 facts then Some (loop facts) else None
    in
    let duplicate_fact facts =
      let seen = Hashtbl.create (List.length facts) in
      List.exists
        (fun d ->
          let key = d.e, d.a, d.v in
          if Hashtbl.mem seen key then true
          else (
            Hashtbl.add seen key ();
            false ))
        facts
    in
    let duplicate_unique facts =
      if not schema_has_unique then false
      else
        let seen = Hashtbl.create (List.length facts) in
        List.exists
          (fun d ->
            unique_attr d.a
            &&
            let key = d.a, d.v in
            match Hashtbl.find_opt seen key with
            | Some entity_id -> entity_id <> d.e
            | None ->
              Hashtbl.add seen key d.e;
              false)
          facts
    in
    let duplicate_cardinality_one_fact facts =
      let seen = Hashtbl.create (List.length facts) in
      List.exists
        (fun d ->
          context.resolve_context.cardinality db d.a = One
          &&
          let key = d.e, d.a in
          if Hashtbl.mem seen key then true
          else (
            Hashtbl.add seen key ();
            false ))
        facts
    in
    let existing_unique_conflict d =
      unique_attr d.a
      &&
      match context.existing_unique_entity db d.a d.v with
      | Some entity_id -> entity_id <> d.e
      | None -> false
    in
    let conflicts_with_existing facts =
      schema_has_unique && List.exists existing_unique_conflict facts
    in
    let retraction_datom d =
      { d with tx; added = false }
    in
    let compare_eavt_datom = Util.compare_datom Eavt in
    let emit_tx_data_for_fact tx_data_rev d =
      let v' = context.resolve_context.normalize_value d.v in
      let d = if v' == d.v then d else { d with v = v' } in
      (* a fact on a brand-new entity cannot retract or duplicate an
         existing one — both cardinality branches reduce to [d] *)
      if entity_is_new db d.e then tx_data_rev := d :: !tx_data_rev
      else
        let existing = context.existing_entity_attr_datoms db d.e d.a in
        if existing = [] then tx_data_rev := d :: !tx_data_rev
        else
          let same_fact_exists = List.exists (context.same_fact d) existing in
          match context.resolve_context.cardinality db d.a with
          | Many -> if not same_fact_exists then tx_data_rev := d :: !tx_data_rev
          | One ->
            if not same_fact_exists then (
              let retractions =
                match existing with
                | [ single ] -> [ retraction_datom single ]
                | _ ->
                  existing
                  |> List.sort compare_eavt_datom
                  |> List.map retraction_datom
              in
              tx_data_rev := d :: List.rev_append retractions !tx_data_rev)
    in
    (* upstream transacts share one tempids table across the whole tx:
       value-position tempids resolve against (and extend) the same table
       as :db/id tempids, so `{:db/id -1 :block/page -1}` yields one entity.
       resolve_value_for_attr already does that when given the table — the
       fast path must thread it through instead of resolving against []. *)
    let resolve_fast_value_for_attr attr value max_eid tempids =
      match value with
      | Ref_to (Lookup_ref (lookup_attr, lookup_value)) when context.resolve_context.is_ref_attr db attr ->
        let lookup_value, max_eid, tempids =
          resolve_value_for_attr context.resolve_context db lookup_attr db tx max_eid tempids lookup_value
        in
        (match context.existing_unique_entity db lookup_attr lookup_value with
         | Some entity_id ->
           Ref entity_id, context.resolve_context.max_eid_with_entity_id max_eid entity_id, tempids
         | None -> raise (Unresolved_lookup_ref (lookup_attr, lookup_value)))
      | _ ->
        resolve_value_for_attr ~value_tempids ~vt_journal context.resolve_context db attr db tx max_eid tempids value
    in
    let resolve_fast_tx_value attr max_eid tempids = function
      | One_value value ->
        let value, max_eid, tempids = resolve_fast_value_for_attr attr value max_eid tempids in
        One_value value, max_eid, tempids
      | Many_values values ->
        let values, max_eid, tempids =
          values
          |> List.fold_left
               (fun (values, max_eid, tempids) value ->
                 let value, max_eid, tempids = resolve_fast_value_for_attr attr value max_eid tempids in
                 value :: values, max_eid, tempids)
               ([], max_eid, tempids)
        in
        Many_values (List.rev values), max_eid, tempids
      | One_entity _ | Many_entities _ as tx_value -> tx_value, max_eid, tempids
    in
    let resolve_fast_attrs max_eid tempids attrs =
      attrs
      |> List.fold_left
           (fun (attrs, max_eid, tempids) (attr, tx_value) ->
             let tx_value, max_eid, tempids = resolve_fast_tx_value attr max_eid tempids tx_value in
             (attr, tx_value) :: attrs, max_eid, tempids)
           ([], max_eid, tempids)
      |> fun (attrs, max_eid, tempids) -> List.rev attrs, max_eid, tempids
    in
    let facts_for_resolved_attrs entity_id resolved_attrs =
      resolved_attrs
      |> List.concat_map (fun (attr, tx_value) ->
        match tx_value with
        | One_value value -> [ context.datom ~tx ~e:entity_id ~a:attr ~v:value () ]
        | Many_values values ->
          List.map
            (fun value -> context.datom ~tx ~e:entity_id ~a:attr ~v:value ())
            values
        | One_entity _ | Many_entities _ -> [])
    in
    let unique_identity_target resolved_attrs =
      let targets =
        resolved_attrs
        |> List.concat_map (function
          | attr, One_value value when context.is_unique_identity db attr ->
            (match context.existing_unique_entity db attr value with
             | Some entity_id -> [ attr, value, entity_id ]
             | None -> [])
          | attr, Many_values values when context.is_unique_identity db attr ->
            values
            |> List.filter_map (fun value ->
              Option.map (fun entity_id -> attr, value, entity_id) (context.existing_unique_entity db attr value))
          | _ -> [])
      in
      match targets with
      | [] -> Some None
      | (_, _, entity_id) :: rest ->
        if List.for_all (fun (_, _, other_entity_id) -> other_entity_id = entity_id) rest then
          Some (Some entity_id)
        else
          None
    in
    let has_unique_identity_attr attrs =
      List.exists
        (function
          | attr, One_value _ | attr, Many_values _ -> context.is_unique_identity db attr
          | _ -> false)
        attrs
    in
    let remember_fast_tempid = remember_tempid in
    let ambiguous_tempid_entity_without_unique () =
      let counts = Hashtbl.create (List.length tx_ops) in
      tx_ops
      |> List.iter (function
        | Entity { db_id = Some (Temp_id tempid); _ } | Add (Temp_id tempid, _, _) ->
          let count = Option.value (Hashtbl.find_opt counts tempid) ~default:0 in
          Hashtbl.replace counts tempid (count + 1)
        | _ -> ());
      tx_ops
      |> List.exists (function
        | Entity { db_id = Some (Temp_id tempid); attrs } ->
          (not (has_unique_identity_attr attrs))
          && Option.value (Hashtbl.find_opt counts tempid) ~default:0 > 1
        | _ -> false)
    in
    let bulk_tempid_entities_without_unique () =
      tx_ops
      |> List.filter (function
        | Entity { db_id = Some (Temp_id _); attrs } -> not (has_unique_identity_attr attrs)
        | _ -> false)
      |> List.length
      |> fun count -> count > 1
    in
    let try_new_tempid_entities () =
      let tempid_counts = Hashtbl.create (List.length tx_ops) in
      let count_tempid tempid =
        let count = Option.value (Hashtbl.find_opt tempid_counts tempid) ~default:0 in
        Hashtbl.replace tempid_counts tempid (count + 1)
      in
      tx_ops
      |> List.iter (function
        | Entity { db_id = Some (Temp_id tempid); _ } -> count_tempid tempid
        | _ -> ());
      let supported_new_entity = function
        | Entity { db_id = Some (Temp_id tempid); attrs } ->
          Option.value (Hashtbl.find_opt tempid_counts tempid) ~default:0 = 1
          && not (is_current_tx_alias tempid)
          && not (has_unique_identity_attr attrs)
          && attrs <> []
          && not (duplicate_cardinality_one attrs)
          && List.for_all (fun (attr, tx_value) -> attr_is_supported attr && supported_tx_value attr tx_value) attrs
        | _ -> false
      in
      if not (List.for_all supported_new_entity tx_ops) then
        None
      else
        let add_entity_fact facts_rev fact =
          if List.exists (context.same_fact fact) facts_rev then facts_rev else fact :: facts_rev
        in
        let all_plain_scalars attrs =
          List.for_all
            (fun (attr, tx_value) ->
              (not (context.resolve_context.is_ref_attr db attr))
              &&
              match tx_value with
              | One_value v -> plain_scalar_tx_value v
              | Many_values vs -> List.for_all plain_scalar_tx_value vs
              | One_entity _ | Many_entities _ -> false)
            attrs
        in
        let prepend_entity_facts entity_id resolved_attrs facts_rev =
          let entity_facts_rev =
            resolved_attrs
            |> List.fold_left
                 (fun entity_facts_rev (attr, tx_value) ->
                   match tx_value with
                   | One_value value ->
                     add_entity_fact
                       entity_facts_rev
                       (context.datom ~tx ~e:entity_id ~a:attr ~v:value ())
                   | Many_values values ->
                     List.fold_left
                       (fun entity_facts_rev value ->
                         add_entity_fact
                           entity_facts_rev
                           (context.datom ~tx ~e:entity_id ~a:attr ~v:value ()))
                       entity_facts_rev
                       values
                   | One_entity _ | Many_entities _ -> entity_facts_rev)
                 []
          in
          List.rev_append (List.rev entity_facts_rev) facts_rev
        in
        let facts_rev, max_eid, tempids_rev =
          tx_ops
          |> List.fold_left
               (fun ((facts_rev, max_eid, tempids_rev) as state) -> function
                 | Entity { attrs; _ } when not (attrs_have_assertions context.resolve_context db attrs) -> state
                 | Entity { db_id = Some (Temp_id tempid); attrs } ->
                   (* a value-position mention may have bound the tempid
                      already (forward ref) — reuse it like upstream *)
                   let entity_id, max_eid, tempids_rev =
                     match tempid_map_find tempids_rev tempid with
                     | Some entity_id -> entity_id, max_eid, tempids_rev
                     | None ->
                       let max_eid_for_allocation = max_eid in
                       let entity_id = context.resolve_context.allocate_entity_id max_eid_for_allocation in
                       ( entity_id
                       , context.resolve_context.max_eid_with_entity_id max_eid entity_id
                       , remember_tempid tempids_rev tempid entity_id )
                   in
                   if all_plain_scalars attrs then
                     prepend_entity_facts entity_id attrs facts_rev, max_eid, tempids_rev
                   else
                     let resolved_attrs, max_eid, tempids_rev = resolve_fast_attrs max_eid tempids_rev attrs in
                     prepend_entity_facts entity_id resolved_attrs facts_rev, max_eid, tempids_rev
                 | _ -> invalid_arg "new tempid entity fast path expects entity maps")
               ([], initial_max_eid, empty_tempid_map)
        in
        let tx_data = List.rev facts_rev in
        Some (db, max_eid, tempids_rev, tx_data)
    in
    (* cheap reachability flags: the tempid machinery can only fire when the
       tx actually mentions tempids — skip those scans otherwise *)
    let has_tempid_entity =
      List.exists
        (function
          | Entity { db_id = Some (Temp_id _); _ } -> true
          | _ -> false)
        tx_ops
    in
    let has_tempid_add =
      List.exists
        (function
          | Add (Temp_id _, _, _) -> true
          | _ -> false)
        tx_ops
    in
    match (if has_tempid_entity then try_new_tempid_entities () else None) with
    | Some result -> Some result
    | None when not (List.for_all supported_tx_op tx_ops) -> None
    | None when has_tempid_entity && ambiguous_tempid_entity_without_unique () -> None
    | None when has_tempid_entity && bulk_tempid_entities_without_unique () -> None
    | None ->
      let tempid_add_groups =
        if not has_tempid_add then [] else
        let groups_tbl = Hashtbl.create 16 in
        let order_rev = ref [] in
        tx_ops
        |> List.iter (function
             | Add (Temp_id tempid, attr, value) ->
               (match Hashtbl.find_opt groups_tbl tempid with
                | Some attrs -> attrs := (attr, value) :: !attrs
                | None ->
                  Hashtbl.replace groups_tbl tempid (ref [ attr, value ]);
                  order_rev := tempid :: !order_rev)
             | _ -> ());
        List.map
          (fun tempid -> tempid, List.rev !(Hashtbl.find groups_tbl tempid))
          (List.rev !order_rev)
      in
      let resolve_tempid_add_attrs max_eid tempids attrs =
        attrs
        |> List.map (fun (attr, value) -> attr, One_value value)
        |> resolve_fast_attrs max_eid tempids
      in
      (* resolve one tempid-add group lazily at its first op encounter:
         resolving every group upfront (like a prepass) allocated entity
         ids for add-tempids before entity-map tempids regardless of
         mention order, while upstream — and the slow path — allocate in
         tx-op order. the tempids map is observable in the tx report, so
         allocation must follow first-mention order across the tx *)
      (* first_op_hit: when the add op that triggered this resolution
         itself carries a unique-identity attr hitting an existing entity,
         the slow path direct-binds the tempid at that very op — no
         provisional allocation and no retry. any other shape means the
         slow path allocates provisionally first and then retries the whole
         transaction with the tempid prebound when a later op in the group
         hits. the fast path's atomic group resolution cannot reproduce
         that control flow, so it must bail instead *)
      let resolve_tempid_add_group max_eid tempids tempid attrs first_op_hit =
        let resolved_attrs, max_eid, tempids = resolve_tempid_add_attrs max_eid tempids attrs in
        if duplicate_cardinality_one resolved_attrs then
          None
        else
          (match unique_identity_target resolved_attrs with
           | None -> None
           | Some target ->
             let existing_tempid = tempid_map_find tempids tempid in
             (match target, existing_tempid with
              | Some target_e, None ->
                (match first_op_hit with
                 | Some hit_e when hit_e = target_e ->
                   mark_materialized target_e;
                   Some
                     ( context.resolve_context.max_eid_with_entity_id max_eid target_e
                     , remember_fast_tempid tempids tempid target_e )
                 | _ -> None)
              | Some target_e, Some old_e when old_e <> target_e && old_e > db.max_eid ->
                (* the tempid was provisionally allocated mid-tx and now
                   upserts onto an existing entity: upstream and the slow
                   path retry the transaction with the tempid prebound. the
                   fast path emits facts as it goes and cannot restart — bail
                   so the whole tx runs on the slow path, which implements
                   the retry *)
                None
              | Some target_e, Some old_e when old_e <> target_e ->
                invalid_arg
                  ("Conflicting upsert: "
                   ^ tempid
                   ^ " resolves both to "
                   ^ string_of_int old_e
                   ^ " and "
                   ^ string_of_int target_e)
              | _ ->
                let entity_id, max_eid =
                  match target, existing_tempid with
                  | Some entity_id, _ ->
                    (* unique-identity upsert hit: cljs emits
                       ::tx-redundant which clears value tempids *)
                    mark_materialized entity_id;
                    entity_id, context.resolve_context.max_eid_with_entity_id max_eid entity_id
                  | None, Some entity_id -> entity_id, max_eid
                  | None, None ->
                    let entity_id = context.resolve_context.allocate_entity_id max_eid in
                    entity_id, context.resolve_context.max_eid_with_entity_id max_eid entity_id
                in
                Some (max_eid, remember_fast_tempid tempids tempid entity_id)))
      in
      let tempid_add_group_tbl_opt =
        if not has_tempid_add then None
        else (
          let tbl = Hashtbl.create 16 in
          List.iter
            (fun (tempid, attrs) -> Hashtbl.replace tbl tempid attrs)
            tempid_add_groups;
          Some tbl)
      in
      let tx_data_rev = ref [] in
      let last_entity_e = ref min_int in
      let distinct_entities = ref true in
      let has_local_dup_fact = ref false in
      (* txs without retract ops emit facts through the plain per-fact
         path; txs with retracts need a staged effective view so an op
         sees datoms added (and already retracted) by earlier ops in the
         same tx — one (e,a) bucket caches the db index lookup. *)
      let emit_add, emit_retract =
        if not (List.exists (function Retract _ -> true | _ -> false) tx_ops) then
          ( (fun d -> emit_tx_data_for_fact tx_data_rev d)
          , fun _ _ _ -> () )
        else (
          distinct_entities := false;
          let staged = Hashtbl.create 17 in
          let staged_effective e a =
            match Hashtbl.find_opt staged (e, a) with
            | Some effective -> effective
            | None ->
              let effective =
                if entity_is_new db e then []
                else context.existing_entity_attr_datoms db e a
              in
              Hashtbl.add staged (e, a) effective;
              effective
          in
          let emit_sorted_retractions datoms =
            datoms
            |> List.sort compare_eavt_datom
            |> List.map retraction_datom
            |> fun datoms -> tx_data_rev := List.rev_append datoms !tx_data_rev
          in
          ( (fun d ->
               let d = { d with v = context.resolve_context.normalize_value d.v } in
               let effective = staged_effective d.e d.a in
               if List.exists (context.same_fact d) effective then
                 ()
               else
                 match context.resolve_context.cardinality db d.a with
                 | Many ->
                   Hashtbl.replace staged (d.e, d.a) (d :: effective);
                   tx_data_rev := d :: !tx_data_rev
                 | One ->
                   emit_sorted_retractions effective;
                   Hashtbl.replace staged (d.e, d.a) [ d ];
                   tx_data_rev := d :: !tx_data_rev)
          , fun e a value ->
              let effective = staged_effective e a in
              let value = Option.map context.resolve_context.normalize_value value in
              let matches =
                match value with
                | None -> effective
                | Some value ->
                  List.filter (fun d -> context.value_equal d.v value) effective
              in
              if matches <> [] then begin
                emit_sorted_retractions matches;
                Hashtbl.replace staged
                  (e, a)
                  (List.filter (fun d -> not (List.exists (( == ) d) matches)) effective)
              end ))
      in
      let build_entity (facts_rev, max_eid, tempids) = function
        | Entity { db_id = Some (Entity_id entity_id); attrs } ->
          if duplicate_cardinality_one attrs then
            None
          else
            let entity_id = context.resolve_context.validate_entity_id entity_id in
            let max_eid = explicit_entity_position max_eid (Entity_id entity_id) in
            let resolved_attrs, max_eid, tempids = resolve_fast_attrs max_eid tempids attrs in
            let entity_facts = facts_for_resolved_attrs entity_id resolved_attrs in
            if !distinct_entities then (
              if entity_id > !last_entity_e then (
                last_entity_e := entity_id;
                match entity_facts_have_dup entity_facts with
                | Some false -> ()
                | Some true -> has_local_dup_fact := true
                | None -> distinct_entities := false)
              else distinct_entities := false);
            List.iter emit_add entity_facts;
            Some
              ( List.rev_append entity_facts facts_rev
              , context.resolve_context.max_eid_with_entity_id max_eid entity_id
              , tempids
               )
        | Entity { db_id = Some (Temp_id tempid); attrs } ->
          distinct_entities := false;
          if duplicate_cardinality_one attrs then
            None
          else
            let resolved_attrs, max_eid, tempids = resolve_fast_attrs max_eid tempids attrs in
            (match unique_identity_target resolved_attrs with
             | None -> None
             | Some target ->
               let existing_tempid = tempid_map_find tempids tempid in
               (match target, existing_tempid with
                | Some target_e, Some old_e when old_e <> target_e && old_e > db.max_eid ->
                  (* provisional mid-tx allocation that now upserts onto an
                     existing entity: upstream and the slow path retry the
                     transaction with the tempid prebound. the fast path cannot
                     restart after the facts it already emitted — bail so the
                     whole tx runs on the slow path *)
                  None
                | _ ->
                  let entity_id, max_eid =
                    match target, existing_tempid with
                    | Some target_e, Some old_e when old_e <> target_e ->
                      invalid_arg
                        ("Conflicting upsert: "
                         ^ tempid
                         ^ " resolves both to "
                         ^ string_of_int old_e
                         ^ " and "
                         ^ string_of_int target_e)
                    | Some entity_id, _ ->
                      mark_materialized entity_id;
                      entity_id, context.resolve_context.max_eid_with_entity_id max_eid entity_id
                    | None, Some entity_id -> entity_id, max_eid
                    | None, None ->
                      let max_eid_for_allocation = max_eid in
                      let entity_id = context.resolve_context.allocate_entity_id max_eid_for_allocation in
                      entity_id, context.resolve_context.max_eid_with_entity_id max_eid entity_id
                  in
                  let entity_facts = facts_for_resolved_attrs entity_id resolved_attrs in
                  List.iter emit_add entity_facts;
                  Some
                    ( List.rev_append entity_facts facts_rev
                    , max_eid
                    , remember_fast_tempid tempids tempid entity_id )))
        | _ -> None
      in
      let build_add (facts_rev, max_eid, tempids) = function
        | Add (Entity_id entity_id, attr, value) ->
          distinct_entities := false;
          (* upstream order: ref-value tempids resolve before the explicit
             entity id advances max-eid — see the slow path note *)
          let value, max_eid, tempids = resolve_fast_value_for_attr attr value max_eid tempids in
          let max_eid = explicit_entity_position max_eid (Entity_id entity_id) in
          let fact = context.datom ~tx ~e:entity_id ~a:attr ~v:value () in
          emit_add fact;
          Some
            ( fact :: facts_rev
            , context.resolve_context.max_eid_with_entity_id max_eid entity_id
            , tempids
             )
        | Add (Lookup_ref (lookup_attr, lookup_value), attr, value) ->
          distinct_entities := false;
          let lookup_value, max_eid, tempids =
            resolve_value_for_attr context.resolve_context db lookup_attr db tx max_eid tempids lookup_value
          in
          (match context.existing_unique_entity db lookup_attr lookup_value with
           | None -> None
           | Some entity_id ->
             let value, max_eid, tempids = resolve_fast_value_for_attr attr value max_eid tempids in
             let fact = context.datom ~tx ~e:entity_id ~a:attr ~v:value () in
             emit_add fact;
             Some (fact :: facts_rev, max_eid, tempids))
        | Add (Temp_id tempid, attr, value) ->
          distinct_entities := false;
          let binding =
            match tempid_map_find tempids tempid with
            | Some entity_id -> Some (entity_id, max_eid, tempids)
            | None ->
              (* first mention of this tempid is an add op: resolve its
                 whole group now — not in an upfront prepass — so entity
                 ids allocate in first-mention order across the tx *)
              (match Option.bind tempid_add_group_tbl_opt (fun tbl -> Hashtbl.find_opt tbl tempid) with
               | None -> None
               | Some group_attrs ->
                 let first_op_hit =
                   if context.is_unique_identity db attr then
                     let resolved, _, _ = resolve_fast_value_for_attr attr value max_eid tempids in
                     context.existing_unique_entity db attr resolved
                   else
                     None
                 in
                 (match resolve_tempid_add_group max_eid tempids tempid group_attrs first_op_hit with
                  | None -> None
                  | Some (max_eid, tempids) ->
                    (match tempid_map_find tempids tempid with
                     | None -> None
                     | Some entity_id -> Some (entity_id, max_eid, tempids))))
          in
          (match binding with
           | None -> None
           | Some (entity_id, max_eid, tempids) ->
             let value, max_eid, tempids = resolve_fast_value_for_attr attr value max_eid tempids in
             let fact = context.datom ~tx ~e:entity_id ~a:attr ~v:value () in
             emit_add fact;
             Some (fact :: facts_rev, max_eid, tempids))
        | _ -> None
      in
      let build_retract (facts_rev, max_eid, tempids) = function
        | Retract (Entity_id entity_id, attr, value) ->
          let value, max_eid, tempids =
            match value with
            | None -> None, max_eid, tempids
            | Some value ->
              let value, max_eid, tempids =
                resolve_fast_value_for_attr attr value max_eid tempids
              in
              Some value, max_eid, tempids
          in
          emit_retract entity_id attr value;
          Some (facts_rev, max_eid, tempids)
        | _ -> None
      in
      let rec build state = function
        | [] -> Some state
        | tx_op :: rest ->
          let state =
            match tx_op with
            | Entity { attrs; _ } when not (attrs_have_assertions context.resolve_context db attrs) -> Some state
            | Entity _ -> build_entity state tx_op
            | Add _ -> build_add state tx_op
            | Retract _ -> build_retract state tx_op
            | _ -> None
          in
          (match state with
           | None -> None
           | Some state -> build state rest)
      in
      (match build ([], initial_max_eid, empty_tempid_map) tx_ops with
       | None -> None
       | Some (facts_rev, max_eid, tempids) ->
         let in_tx_conflict =
           match facts_rev with
           (* a single fact cannot duplicate or conflict within the tx *)
           | [] | [ _ ] -> false
           | _ when !distinct_entities ->
             !has_local_dup_fact
             || (schema_has_unique && duplicate_unique (List.rev facts_rev))
           | _ ->
             let facts = List.rev facts_rev in
             duplicate_fact facts || duplicate_unique facts || duplicate_cardinality_one_fact facts
         in
         if in_tx_conflict || (schema_has_unique && conflicts_with_existing (List.rev facts_rev)) then
           None
         else
           let tx_data = List.rev !tx_data_rev in
           let max_eid =
             List.fold_left
               (fun max_eid d -> context.resolve_context.max_eid_with_entity_id max_eid d.e)
               max_eid
               facts_rev
           in
           Some
             ( db
             , max_eid
             , tempids
             , tx_data ))
  and apply_ops state tx_ops =
    let reserve_deferred_entity_position max_eid tx_op =
      (* Deferred execution must not move an explicit entity mention after
         later tempid allocations: the op keeps its original position in the
         transaction even while its lookup-ref value waits for a target. *)
      match tx_op with
      | Add (entity_ref, _, _) -> explicit_entity_position max_eid entity_ref
      | CompareAndSet (entity_ref, _, _, _) -> explicit_entity_position max_eid entity_ref
      | Entity { db_id = Some entity_ref; attrs = _ :: _ } -> explicit_entity_position max_eid entity_ref
      | Raw_datom d when d.added -> advance_max_eid_for_raw_datom max_eid d
      | Retract _ | RetractEntity _ | RetractAttr _ | Entity _
      | Raw_datom _ | InstallTxFn _ | CallIdent _ | Call _ -> max_eid
    in
    List.fold_left
      (fun state tx_op ->
        reset_tempid_journals ();
        try
          let state = apply_op state tx_op in
          let datoms, _, _, _ = state in
          if tx_op_affects_schema tx_op then refresh_schema datoms;
          state
        with Unresolved_lookup_ref (attr, value) ->
          (* The lookup ref target may be defined by a later op in this tx:
             queue the op and retry it once more datoms accumulate. *)
          rollback_deferred_op ();
          let datoms, max_eid, tempids, tx_data = state in
          deferred_ops := (tx_op, attr, value) :: !deferred_ops;
          datoms, reserve_deferred_entity_position max_eid tx_op, tempids, tx_data)
      state
      tx_ops
  in
  let rec drain_deferred_ops state =
    let pending = List.rev !deferred_ops in
    match pending with
    | [] -> state
    | (_, first_attr, first_value) :: _ ->
      deferred_ops := [];
      let progressed = ref false in
      let state =
        List.fold_left
          (fun state (tx_op, _, _) ->
            reset_tempid_journals ();
            try
              let state = apply_op state tx_op in
              let datoms, _, _, _ = state in
              if tx_op_affects_schema tx_op then refresh_schema datoms;
              progressed := true;
              state
            with Unresolved_lookup_ref (attr', value') ->
              rollback_deferred_op ();
              deferred_ops := (tx_op, attr', value') :: !deferred_ops;
              state)
          state
          pending
      in
      (* No progress means the remaining targets never resolve: raise the same
         error upstream raises for a lookup ref that points nowhere. *)
      if not !progressed then
        invalid_arg (context.resolve_context.unresolved_lookup_ref_message first_attr first_value)
      else
        drain_deferred_ops state
  in
  let reset_transaction_state () =
    pending_schema_rev := [];
    Option.iter Hashtbl.reset !inc_tx_schema_opt;
    applied_removed_attrs := [];
    applied_removed_fields := [];
    removed_schema_attrs := [];
    removed_schema_fields := [];
    ignored_schema_entities := [];
    current_schema := db.schema;
    current_tx_fns := db.tx_fns;
    Hashtbl.clear value_tempids;
    Hashtbl.clear materialized_eids;
    reset_tempid_journals ();
    deferred_ops := [];
    max_tx_seen := tx;
    tx_memo.active <- true;
    if Hashtbl.length tx_memo.datoms > 0 then Hashtbl.reset tx_memo.datoms;
    tx_memo.base_max_eid <- db.max_eid
  in
  let datoms, max_eid, tempids, tx_data, fast_tx_data =
    match (try try_apply_bulk_explicit_entities () with Unresolved_lookup_ref _ -> None) with
    | Some (datoms, max_eid, tempids, tx_data) ->
      datoms, max_eid, tempids, tx_data, Some tx_data
    | None ->
      (* the abandoned fast path may already have recorded value tempids or
         materialized eids; the slow path re-derives them *)
      Hashtbl.clear value_tempids;
      Hashtbl.clear materialized_eids;
      reset_tempid_journals ();
      let upserted_tempids = Hashtbl.create 4 in
      let rec run_slow initial_tempids =
        (* upstream retry-with-tempid restarts from the initial report.  The
           database value is persistent, so reinstalling [db] discards every
           datom and index update produced by the abandoned attempt; the
           transaction-local mutable bookkeeping has to be reset explicitly. *)
        reset_transaction_state ();
        try
          (* upstream retry-with-tempid restarts from the initial report with
             ONLY the tempids map carried over — max-eid is not advanced for
             the preserved bindings. entity-position bindings are covered
             naturally because re-emitted datoms advance max-eid through
             with-datom, but a value-only binding's id is not reserved: a
             later fresh tempid can allocate the same eid, merging with it —
             verified against upstream datascript, where [[-3 friend "st"]
             [-3 :ident <existing>] [-4 one "y"]] binds both "st" and -4 to
             the same entity. *)
          let state = apply_ops (db, initial_max_eid, initial_tempids, []) tx_ops in
          drain_deferred_ops state
        with Retry_upsert (tempid, _old_e, target_e, tempids_at_conflict) ->
          (match Hashtbl.find_opt upserted_tempids tempid with
           | Some previous_e ->
             invalid_arg
               ("Conflicting upsert: "
                ^ tempid
                ^ " resolves both to "
                ^ string_of_int target_e
                ^ " and "
                ^ string_of_int previous_e)
           | None ->
             Hashtbl.replace upserted_tempids tempid target_e;
             run_slow (rebind_tempid tempids_at_conflict tempid target_e))
      in
      let datoms, max_eid, tempids, tx_data = run_slow empty_tempid_map in
      tx_memo.active <- false;
      datoms, max_eid, tempids, tx_data, None
  in
  let tx_data =
    match fast_tx_data with
    | Some tx_data -> tx_data
    | None -> List.rev tx_data
  in
  let tempids = ensure_current_tx_tempid tempids tx in
  validate_tempid_usage tx_data;
  let schema =
    match fast_tx_data with
    | Some _ -> db.schema
    | None ->
      let schema_datoms = context.schema_datoms (db_with_current_metadata datoms) tx_data in
      context.schema_from_transaction_datoms
        ~strict:true
        ~removed_attrs:!removed_schema_attrs
        ~removed_fields:!removed_schema_fields
        ~ignored_schema_entities:!ignored_schema_entities
        db.schema
        schema_datoms
  in
  let db_after =
    { db with
      schema
    ; max_eid
    ; max_tx = !max_tx_seen
    ; tx_fns = !current_tx_fns
    }
  in
  let result =
    ( (match fast_tx_data with
       | Some _ ->
         db_after
         |> (fun db -> context.refresh_db_indexes_with_tx_data db tx_data)
         |> context.refresh_db_identity
       | None ->
         db_after
         |> (fun db ->
           if List.exists tx_op_affects_schema tx_ops then
             { datoms with
               schema = db.schema
             ; max_eid = db.max_eid
             ; max_tx = db.max_tx
             ; tx_fns = db.tx_fns
             }
           else
             context.refresh_db_indexes_with_tx_data db tx_data)
         |> context.refresh_db_identity)
    , tempid_map_order tempids
    , tx_data
    )
  in
  result
