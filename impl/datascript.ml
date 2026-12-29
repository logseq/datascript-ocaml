include Datascript_types

module Built_ins = Built_ins
module Conn = Conn
module Db_impl = Db

type conn = Conn.t

let tx0 = Db_impl.tx0
let max_allocatable_entity_id = Db_impl.max_allocatable_entity_id

let next_db_uid =
  let counter = ref 0 in
  fun () ->
    incr counter;
    !counter

let db_core_context : Db_impl.core_context =
  { next_db_uid
  }

let refresh_db_identity db = Db_impl.refresh_identity db_core_context db

module Entity = Entity
module Lru = Lru
module Lookup_refs = Lookup_refs
module Schema = Schema
module Serialize = Serialize
module Storage = Storage
module Util = Util
module Upsert = Upsert
module PSet = Persistent_sorted_set

let validate_entity_id = Db_impl.validate_entity_id

let datom = Db_impl.datom

let is_datom = Db_impl.is_datom

let validate_schema = Schema.validate_schema

let is_db (_ : db) = true

let max_eid_in_value = Db_impl.max_eid_in_value

let split_keyword = Util.split_keyword
let compare_value = Util.compare_value
let first_nonzero = Util.first_nonzero
let normalize_value = Util.normalize_value

let normalize_datom_for_schema = Db_impl.normalize_datom_for_schema

let refresh_db_indexes = Db_impl.refresh_indexes
let refresh_db_indexes_with_added_datoms = Db_impl.refresh_indexes_with_added_datoms

(* Shared per-transaction memo (see Transact.tx_memo); populated through the
   memo-aware refresh_db_indexes_with_tx_data below and consulted by
   add_active_datom_with_report_db.  Only read while apply_tx has it active. *)
let transact_tx_memo : Transact.tx_memo =
  { active = false; base_max_eid = 0; datoms = Hashtbl.create 8 }

let tx_memo_apply tx_data =
  if transact_tx_memo.active then
    List.iter
      (fun d ->
        if d.e > transact_tx_memo.base_max_eid
           && d.e <= Db_impl.max_allocatable_entity_id
        then
          let key = d.e, d.a in
          let bucket =
            Option.value (Hashtbl.find_opt transact_tx_memo.datoms key)
              ~default:[]
          in
          let bucket =
            if d.added then d :: bucket
            else
              List.filter (fun x -> Util.compare_value x.v d.v <> 0) bucket
          in
          Hashtbl.replace transact_tx_memo.datoms key bucket)
      tx_data

let refresh_db_indexes_with_tx_data db tx_data =
  let db = Db_impl.refresh_indexes_with_tx_data db tx_data in
  tx_memo_apply tx_data;
  db

let empty_db ?(schema = []) ?storage () =
  Db_impl.empty_db db_core_context ~schema
    ?storage:(Option.map Storage.batch_node_writes storage) ()

let empty db = Db_impl.empty db_core_context db

let init_db ?(schema = []) ?storage datoms =
  Db_impl.init_db db_core_context ~schema
    ?storage:(Option.map Storage.batch_node_writes storage) datoms

let is_filtered = Db_impl.is_filtered

let unfiltered_db db = Db_impl.unfiltered db_core_context db

let filter db pred =
  Db_impl.filter db_core_context db pred

let serializable = Serialize.serializable

let serialize_context : Serialize.context =
  { next_db_uid
  ; validate_schema
  ; normalize_datom_for_schema
  ; refresh_db_indexes
  }

let from_serializable snapshot =
  Serialize.from_serializable serialize_context snapshot

let store ?storage db =
  Storage.store ?storage db

let memory_storage = Storage.memory_storage
let file_storage = Storage.file_storage
let store_tail = Storage.store_tail
let storage_tail_compaction_threshold = Storage.tail_compaction_threshold
let storage_tail_datom_count = Storage.tail_datom_count
let restore_tail_groups = Storage.restore_tail_groups
let storage_addresses = Storage.storage_addresses
let storage = Storage.storage
let addresses = Storage.addresses
let settings = Storage.settings
let collect_garbage = Storage.collect_garbage

let conn_creation_context : Conn.creation_context =
  { empty_db; init_db; store }

let create_conn ?schema ?storage () =
  Conn.create conn_creation_context ?schema
    ?storage:(Option.map Storage.batch_node_writes storage) ()

let conn_from_db db =
  Conn.from_db conn_creation_context
    { db with
        storage_ref = Option.map Storage.batch_node_writes db.storage_ref
    }

let conn_from_datoms ?schema ?storage datoms =
  Conn.from_datoms conn_creation_context ?schema
    ?storage:(Option.map Storage.batch_node_writes storage) datoms

let conn_db = Conn.db

let db = conn_db

let is_conn = Conn.is_conn

let listen = Conn.listen

let listen_bang = listen

let listen_auto = Conn.listen_auto

let listen_bang_auto = listen_auto

let unlisten = Conn.unlisten

let unlisten_bang = unlisten

let schema db = db.schema

let with_schema db schema = refresh_db_indexes (refresh_db_identity { db with schema = validate_schema schema })

let reset_schema conn schema =
  let context : Conn.schema_context = { store; with_schema } in
  Conn.reset_schema context conn schema

let reset_schema_bang = reset_schema

let ident_attr = Schema_access.ident_attr
let schema_attr = Schema_access.schema_attr
let cardinality = Schema_access.cardinality
let is_unique_identity = Schema_access.is_unique_identity
let is_unique = Schema_access.is_unique
let tuple_attrs = Schema_access.tuple_attrs
let is_tuple_attr = Schema_access.is_tuple_attr
let is_indexed = Schema_access.is_indexed
let is_component = Schema_access.is_component
let is_ref_attr = Schema_access.is_ref_attr
let tuple_attrs_for_source = Schema_access.tuple_attrs_for_source

let is_reverse_ref = Schema.is_reverse_ref

let reverse_ref = Schema.reverse_ref

let value_equal = Db_impl.value_equal

let same_fact = Db_impl.same_fact

module Transact_datoms_impl = Transact_datoms.Make (struct
  let schema_attr = schema_attr
  let cardinality = cardinality
  let is_unique = is_unique
  let tuple_attrs = tuple_attrs
  let is_tuple_attr = is_tuple_attr
  let is_component = is_component
  let is_ref_attr = is_ref_attr
  let tuple_attrs_for_source = tuple_attrs_for_source
  let is_reverse_ref = is_reverse_ref
  let reverse_ref = reverse_ref
  let value_equal = value_equal
  let same_fact = same_fact
  let datom = datom
  let normalize_value = normalize_value
  let validate_entity_id = validate_entity_id
  let max_allocatable_entity_id = max_allocatable_entity_id
end)

let normalize_entity_attr_value = Transact_datoms_impl.normalize_entity_attr_value
let allocate_entity_id = Transact_datoms_impl.allocate_entity_id
let entid_in_datoms = Transact_datoms_impl.entid_in_datoms

let rec edn_string_of_value = function
  | Nil -> "nil"
  | Bool value -> if value then "true" else "false"
  | Int64 value -> Int64.to_string value
  | Float value -> string_of_float value
  | String value -> "\"" ^ String.escaped value ^ "\""
  | Keyword value -> ":" ^ value
  | Symbol value -> value
  | Uuid value -> "#uuid \"" ^ value ^ "\""
  | Instant millis -> "#inst \"" ^ Util.string_of_instant_millis millis ^ "\""
  | Regex value -> "#\"" ^ String.escaped value ^ "\""
  | Ref entity_id -> string_of_int entity_id
  | TxRef -> ":db/current-tx"
  | Ref_to entity_ref -> edn_string_of_entity_ref entity_ref
  | List values -> "(" ^ String.concat " " (List.map edn_string_of_value values) ^ ")"
  | Vector values -> "[" ^ String.concat " " (List.map edn_string_of_value values) ^ "]"
  | Set values -> "#{" ^ String.concat " " (List.map edn_string_of_value values) ^ "}"
  | Tuple values ->
    "[" ^ String.concat " " (List.map (function None -> "nil" | Some value -> edn_string_of_value value) values) ^ "]"
  | Map entries ->
    "{"
    ^ String.concat
        " "
        (List.map
           (fun (key, value) -> edn_string_of_value key ^ " " ^ edn_string_of_value value)
           entries)
    ^ "}"

and edn_string_of_entity_ref = function
  | Entity_id entity_id -> string_of_int entity_id
  | Temp_id tempid -> tempid
  | CurrentTx -> ":db/current-tx"
  | Ident ident -> ":" ^ ident
  | Lookup_ref (attr, value) -> "[:" ^ attr ^ " " ^ edn_string_of_value value ^ "]"

let cas_expected_value_string = function
  | None -> "nil"
  | Some value -> edn_string_of_value value

let find_avet_exact db attr value =
  let bound = datom ~e:0 ~a:attr ~v:value () in
  let compare_prefix left right =
    let cmp = Util.compare_attr left.a right.a in
    if cmp <> 0 then cmp else compare_value left.v right.v
  in
  let cmp left right =
    if right == bound then compare_prefix left right
    else if left == bound then -compare_prefix right left
    else Util.compare_datom Avet left right
  in
  PSet.slice ~from_:bound ~to_:bound ~cmp db.avet_index
  @ List.filter
      (fun datom -> datom.a = attr && value_equal datom.v value)
      (Option.value (Hashtbl.find_opt db.duplicate_avet_by_attr attr) ~default:[])
  |> List.sort (Util.compare_datom Avet)
  |> List.find_opt (fun datom ->
    match db.filter_pred with
    | Some pred -> pred datom
    | None -> true)

(* All index datoms of one entity via a single eavt e-prefix slice. *)
let entity_index_datoms db entity_id =
  let bound = datom ~e:entity_id ~a:"" ~v:Nil () in
  let cmp left right = compare left.e right.e in
  PSet.slice ~from_:bound ~to_:bound ~cmp db.eavt_index

(* Bounded (e, a) eavt slice — index datoms only. *)
let entity_attr_index_datoms db entity_id attr =
  let bound = datom ~e:entity_id ~a:attr ~v:Nil () in
  let cmp left right =
    match compare left.e right.e with
    | 0 -> Util.compare_attr left.a right.a
    | c -> c
  in
  PSet.slice ~from_:bound ~to_:bound ~cmp db.eavt_index

let find_eavt_exact db entity_id attr value =
  let bound = datom ~e:entity_id ~a:attr ~v:value () in
  let compare_prefix left right =
    let cmp = compare left.e right.e in
    if cmp <> 0 then cmp
    else
      let cmp = Util.compare_attr left.a right.a in
      if cmp <> 0 then cmp else compare_value left.v right.v
  in
  let cmp left right =
    if right == bound then compare_prefix left right
    else if left == bound then -compare_prefix right left
    else Util.compare_datom Eavt left right
  in
  match
    PSet.slice ~from_:bound ~to_:bound ~cmp db.eavt_index
    @ List.filter
        (fun datom -> datom.e = entity_id && datom.a = attr && value_equal datom.v value)
        (Option.value (Hashtbl.find_opt db.duplicate_eavt_by_entity entity_id) ~default:[])
    |> List.sort (Util.compare_datom Eavt)
  with
  | datom :: _ -> Some datom
  | [] -> None

let rec coerce_tuple_lookup_value_db db attr value =
  match schema_attr db attr, value with
  | Some { tuple_attrs = Some source_attrs; _ }, (List values | Vector values)
    when List.length source_attrs = List.length values ->
    let lookup_attr_name = function
      | Keyword attr | String attr | Symbol attr -> Some attr
      | _ -> None
    in
    let coerce_component source_attr value =
      match value with
      | Nil -> None
      | Int64 entity_id when is_ref_attr db source_attr ->
        Some (Ref (validate_entity_id (Util.int64_to_int_exn "tuple component entity id" entity_id)))
      | (List [ lookup_attr; lookup_value ] | Vector [ lookup_attr; lookup_value ]) when is_ref_attr db source_attr ->
        (match Option.bind (lookup_attr_name lookup_attr) (fun attr -> entid_db db attr lookup_value) with
         | Some entity_id -> Some (Ref entity_id)
         | None -> Some (normalize_value value))
      | value -> Some (normalize_value value)
    in
    Tuple (List.map2 coerce_component source_attrs values)
  | Some { tuple_attrs = Some source_attrs; _ }, Tuple values
    when List.length source_attrs = List.length values ->
    let lookup_attr_name = function
      | Keyword attr | String attr | Symbol attr -> Some attr
      | _ -> None
    in
    let coerce_component source_attr = function
      | None -> None
      | Some Nil -> None
      | Some (Int64 entity_id) when is_ref_attr db source_attr ->
        Some (Ref (validate_entity_id (Util.int64_to_int_exn "tuple component entity id" entity_id)))
      | Some ((List [ lookup_attr; lookup_value ] | Vector [ lookup_attr; lookup_value ]) as lookup_ref) when is_ref_attr db source_attr ->
        (match Option.bind (lookup_attr_name lookup_attr) (fun attr -> entid_db db attr lookup_value) with
         | Some entity_id -> Some (Ref entity_id)
         | None -> Some (normalize_value lookup_ref))
      | Some value -> Some (normalize_value value)
    in
    Tuple (List.map2 coerce_component source_attrs values)
  | _ -> normalize_value value

and entid_db db attr value =
  let value = coerce_tuple_lookup_value_db db attr value in
  if is_unique db attr then
    find_avet_exact db attr value |> Option.map (fun datom -> datom.e)
  else
    None

let entid = entid_db

let lookup_refs_context : Lookup_refs.context =
  { is_unique
  ; entid = entid_db
  ; entid_in_datoms
  ; value_to_string = edn_string_of_value
  }

let unresolved_lookup_ref_message attr value =
  Lookup_refs.unresolved_message lookup_refs_context attr value

let unresolved_entity_ref_message = function
  | Lookup_ref (attr, value) -> unresolved_lookup_ref_message attr value
  | _ -> "lookup ref did not resolve"

let lookup_ref_entity_id_db ?(strict_missing = false) db attr value =
  if not (is_unique db attr) then
    invalid_arg (Lookup_refs.non_unique_message lookup_refs_context attr value);
  match entid_db db attr value with
  | Some entity_id -> Some entity_id
  | None ->
    if strict_missing then
      invalid_arg (unresolved_lookup_ref_message attr value)
    else
      None

module Transact_impl = Transact

let transact_resolve_context : Transact_impl.context =
  { validate_entity_id
  ; entid = entid_db
  ; ident_attr
  ; allocate_entity_id
  ; lookup_ref_entity_id =
      (fun ~strict_missing db attr value -> lookup_ref_entity_id_db ~strict_missing db attr value)
  ; unresolved_lookup_ref_message
  ; normalize_value
  ; is_ref_attr
  ; is_reverse_ref
  ; reverse_ref
  ; cardinality
  ; is_unique_identity
  ; max_eid_with_entity_id = Db_impl.max_eid_with_entity_id
  ; max_eid_in_value
  }

let entity_ref_of_ref_attr_value = Transact_impl.entity_ref_of_ref_attr_value
let ref_attr_for_value_resolution db attr =
  Transact_impl.ref_attr_for_value_resolution transact_resolve_context db attr
let resolve_value_for_attr db attr datoms tx max_eid tempids value =
  Transact_impl.resolve_value_for_attr transact_resolve_context db attr datoms tx max_eid tempids value

module Db_access_impl = Db_access.Make (struct
  let is_ref_attr = is_ref_attr
  let is_unique = is_unique
  let is_indexed = is_indexed
  let entid = entid_db
  let ident_attr = ident_attr
  let lookup_ref_entity_id ?strict_missing db attr value = lookup_ref_entity_id_db ?strict_missing db attr value
  let normalize_value = normalize_value
  let unresolved_entity_ref_message = unresolved_entity_ref_message
  let ref_attr_for_value_resolution = ref_attr_for_value_resolution
  let entity_ref_of_ref_attr_value = entity_ref_of_ref_attr_value
  let compare_value = compare_value
  let first_nonzero = first_nonzero
  let validate_entity_id = validate_entity_id
end)

let entity_attr_datoms_db db e a =
  Db_access_impl.datoms db Eavt ~e ~a () |> List.of_seq

let current_attr_value_db db e a =
  Db_access_impl.find_datom db Eavt ~e ~a () |> Option.map (fun datom -> datom.v)

let value_option_equal left right =
  match left, right with
  | None, None -> true
  | Some left, Some right -> value_equal left right
  | None, Some _ | Some _, None -> false

let tuple_direct_write_matches_sources_db schema_db db d =
  match tuple_attrs schema_db d.a, d.v with
  | Some source_attrs, Tuple values ->
    List.length source_attrs = List.length values
    && List.for_all Option.is_some values
    && List.for_all2
         (fun source_attr value ->
           value_option_equal (current_attr_value_db db d.e source_attr) value)
         source_attrs
         values
  | _ -> false

let validate_datom_value db d =
  if d.v = Nil then invalid_arg "Cannot store nil as a value";
  let validate_tuple_types attr values types =
    (* upstream validates tuple arity only — element types are advisory
       and wrong-typed values are stored as given *)
    if List.length values <> List.length types then
      invalid_arg ("tuple attribute value arity mismatch: " ^ attr)
  in
  match schema_attr db d.a with
  | Some { value_type = Some RefType; _ } ->
    (match d.v with
     | Ref _ -> ()
     | _ -> invalid_arg "Expected number or lookup ref for entity id")
  | Some { value_type = Some TupleType; tuple_types; _ } ->
    (match d.v with
     | Tuple values ->
       (match tuple_types with
        | Some types -> validate_tuple_types d.a values types
        | None -> ())
     | _ -> invalid_arg ("tuple attribute requires tuple value: " ^ d.a))
  | Some { value_type = Some StringType; _ } ->
    (match d.v with
     | String _ -> ()
     | _ -> invalid_arg ("string attribute requires string value: " ^ d.a))
  | Some { value_type = Some KeywordType; _ } ->
    (match d.v with
     | Keyword _ -> ()
     | _ -> invalid_arg ("keyword attribute requires keyword value: " ^ d.a))
  | Some { value_type = Some NumberType; _ } ->
    (match d.v with
     | Int64 _ | Float _ -> ()
     | _ -> invalid_arg ("number attribute requires numeric value: " ^ d.a))
  | Some { value_type = Some UuidType; _ } ->
    (match d.v with
     | Uuid _ -> ()
     | _ -> invalid_arg ("uuid attribute requires uuid value: " ^ d.a))
  | Some { value_type = Some InstantType; _ } ->
    (match d.v with
     | Instant _ -> ()
     | _ -> invalid_arg ("instant attribute requires instant value: " ^ d.a))
  | _ -> ()

let retraction_datom tx datom = { datom with tx; added = false }

let compare_eavt_datom = Util.compare_datom Eavt

let sorted_retractions tx datoms =
  datoms |> List.sort compare_eavt_datom |> List.map (retraction_datom tx)

let add_active_datom_with_report_db ?(allow_tuple = false) ?(validate_value = true) schema_db tx db d =
  let d = { d with v = normalize_value d.v } in
  if is_tuple_attr schema_db d.a && not allow_tuple then
    if tuple_direct_write_matches_sources_db schema_db db d then db, []
    else invalid_arg "cannot modify tuple attributes directly"
  else begin
    if validate_value then validate_datom_value schema_db d;
    (if is_unique schema_db d.a then
       match find_avet_exact db d.a d.v with
       | Some existing when existing.e <> d.e ->
         invalid_arg "unique constraint"
       | Some _ | None -> ());
    (* tx-fresh entities (e allocated inside this transaction) cannot exist
       in the pre-tx index, so their same-fact and entity/attr lookups are
       answered from the tx memo instead of descending the index trees. *)
    (* Transaction entities live above max_allocatable_entity_id and can
       already carry index datoms from earlier transactions, so they are
       never memo-fresh. *)
    let tx_fresh_bucket =
      if transact_tx_memo.active && d.e > transact_tx_memo.base_max_eid
         && d.e <= Db_impl.max_allocatable_entity_id
      then
        Some
          (Option.value
             (Hashtbl.find_opt transact_tx_memo.datoms (d.e, d.a))
             ~default:[])
      else None
    in
    let same_fact_exists =
      match tx_fresh_bucket with
      | Some bucket ->
        List.exists (fun existing -> compare_value existing.v d.v = 0) bucket
      | None -> find_eavt_exact db d.e d.a d.v |> Option.is_some
    in
    if same_fact_exists then
      db, []
    else
      let tx_data =
        match cardinality schema_db d.a with
        | Many -> [ d ]
        | One ->
          let existing =
            match tx_fresh_bucket with
            | Some bucket -> bucket
            | None -> entity_attr_datoms_db db d.e d.a
          in
          sorted_retractions tx existing @ [ d ]
      in
      (* Index decisions use schema_db (the current schema, which may have been
         updated by schema datoms earlier in this transaction); the working db
         is also synced so subsequent datoms see the same schema. *)
      refresh_db_indexes_with_tx_data { db with schema = schema_db.schema } tx_data, tx_data
  end

let retract_active_datom_with_report_db tx db e a value =
  let value = Option.map normalize_value value in
  let removed =
    match value with
    | Some value ->
      find_eavt_exact db e a value |> Option.to_list
    | None -> entity_attr_datoms_db db e a
  in
  let tx_data = sorted_retractions tx removed in
  refresh_db_indexes_with_tx_data db tx_data, tx_data

let ref_value_id = function
  | Ref entity_id -> Some entity_id
  | _ -> None

let rec component_entity_closure_db schema_db db seen e =
  if List.mem e seen then
    seen
  else
    let seen = e :: seen in
    Db_access_impl.datoms db Eavt ~e ()
    |> Seq.filter (fun datom -> is_component schema_db datom.a)
    |> Seq.fold_left
         (fun seen datom ->
           match ref_value_id datom.v with
           | Some child -> component_entity_closure_db schema_db db seen child
           | None -> seen)
         seen

let ref_attrs db =
  db.schema
  |> List.filter_map (fun (attr, spec) ->
    match spec.value_type with
    | Some RefType -> Some attr
    | _ -> None)

let incoming_ref_datoms db ids =
  ref_attrs db
  |> List.concat_map (fun attr ->
    ids
    |> List.concat_map (fun entity_id ->
      Db_access_impl.datoms db Avet ~a:attr ~v:(Ref entity_id) () |> List.of_seq))

let unique_datoms datoms =
  datoms |> List.sort_uniq (Util.compare_datom Eavt)

let retract_entities_with_report_db tx db ids =
  let entity_datoms =
    ids
    |> List.concat_map (fun entity_id ->
      Db_access_impl.datoms db Eavt ~e:entity_id () |> List.of_seq)
  in
  let removed = unique_datoms (entity_datoms @ incoming_ref_datoms db ids) in
  let tx_data = sorted_retractions tx removed in
  refresh_db_indexes_with_tx_data db tx_data, tx_data

let retract_entity_with_report_db schema_db tx db e =
  let ids = component_entity_closure_db schema_db db [] e in
  retract_entities_with_report_db tx db ids

let component_child_closure_db schema_db db component_datoms =
  List.fold_left
    (fun ids datom ->
      match ref_value_id datom.v with
      | Some child -> component_entity_closure_db schema_db db ids child
      | None -> ids)
    []
    component_datoms

let rec retract_user_attr_with_report_db schema_db tx db e a value =
  if is_tuple_attr schema_db a then invalid_arg "cannot modify tuple attributes directly";
  let db, tx_data =
    match value with
    | Some value -> retract_active_datom_with_report_db tx db e a (Some value)
    | None when is_component schema_db a ->
      let attr_datoms = entity_attr_datoms_db db e a in
      let child_ids = component_child_closure_db schema_db db attr_datoms in
      let db, child_tx_data = retract_entities_with_report_db tx db child_ids in
      let db, attr_tx_data = retract_active_datom_with_report_db tx db e a None in
      db, child_tx_data @ attr_tx_data
    | None -> retract_active_datom_with_report_db tx db e a None
  in
  refresh_tuple_attrs_for_source_db schema_db tx db e a tx_data

and refresh_tuple_attrs_for_source_db schema_db tx db e source_attr tx_data =
  tuple_attrs_for_source schema_db source_attr
  |> List.fold_left
       (fun (db, tx_data) (tuple_attr, source_attrs) ->
         let slots = List.map (current_attr_value_db db e) source_attrs in
         (* upstream drops the composite datom entirely once no source
            component remains; a partial tuple keeps its nil holes *)
         if List.for_all (fun slot -> slot = None) slots then
           let db, tuple_tx_data = retract_active_datom_with_report_db tx db e tuple_attr None in
           db, tx_data @ tuple_tx_data
         else
           let datom = datom ~tx ~e ~a:tuple_attr ~v:(Tuple slots) () in
           let db, tuple_tx_data =
             add_active_datom_with_report_db ~allow_tuple:true schema_db tx db datom
           in
           db, tx_data @ tuple_tx_data)
       (db, tx_data)

let add_user_datom_with_report_db schema_db tx db d =
  let db, tx_data = add_active_datom_with_report_db schema_db tx db d in
  refresh_tuple_attrs_for_source_db schema_db tx db d.e d.a tx_data

let add_entity_attr_value_db schema_db tx db e attr value =
  let e, attr, value = normalize_entity_attr_value schema_db e attr value in
  add_user_datom_with_report_db schema_db tx db (datom ~tx ~e ~a:attr ~v:value ())

let compare_and_set_matches_db db e a expected =
  match cardinality db a, expected with
  | Many, Some expected ->
    entity_attr_datoms_db db e a |> List.exists (fun datom -> value_equal datom.v expected)
  | Many, None -> entity_attr_datoms_db db e a = []
  | One, Some expected ->
    (match current_attr_value_db db e a with
     | Some actual -> value_equal actual expected
     | None -> false)
  | One, None -> current_attr_value_db db e a = None

let cas_current_value_string_db db e a =
  match cardinality db a with
  | Many ->
    let values =
      entity_attr_datoms_db db e a
      |> List.map (fun d -> d.v)
      |> List.sort compare_value
      |> List.map edn_string_of_value
    in
    "(" ^ String.concat " " values ^ ")"
  | One ->
    current_attr_value_db db e a
    |> Option.map edn_string_of_value
    |> Option.value ~default:"nil"

let compare_and_set_failure_message_db db e a expected =
  ":db.fn/cas failed on datom ["
  ^ string_of_int e
  ^ " :"
  ^ a
  ^ " "
  ^ cas_current_value_string_db db e a
  ^ "], expected "
  ^ cas_expected_value_string expected

let upsert_context_for_db db : Upsert.context =
  { is_unique_identity
  ; entid_in_datoms = (fun _schema_db _datoms attr value -> entid_db db attr value)
  ; value_to_string = edn_string_of_value
  }

let validate_explicit_upsert_target_db schema_db db entity_id attrs =
  Upsert.validate_explicit_target (upsert_context_for_db db) schema_db [] entity_id attrs

let entity_unique_identity_db schema_db db attrs =
  Upsert.entity_unique_identity (upsert_context_for_db db) schema_db [] attrs

let schema_datoms_for_tx db tx_data =
  let schema_datom datom =
    datom.a = "db/ident" || List.mem datom.a Schema.schema_fields
  in
  let same_fact left right =
    left.e = right.e && left.a = right.a && value_equal left.v right.v
  in
  (* first-occurrence dedup on the (e,a,v) fact, ignoring tx — same
     semantics as append_unique but bucketed by (e,a) and accumulated
     reversed so a whole seed tx costs O(n) instead of O(n^2). *)
  let seen = Hashtbl.create 512 in
  let append_unique_rev datoms_rev datom =
    let key = datom.e, datom.a in
    match Hashtbl.find_opt seen key with
    | Some bucket when List.exists (same_fact datom) bucket -> datoms_rev
    | Some bucket ->
      Hashtbl.replace seen key (datom :: bucket);
      datom :: datoms_rev
    | None ->
      Hashtbl.replace seen key [ datom ];
      datom :: datoms_rev
  in
  let touched_schema_entities =
    tx_data
    |> List.filter_map (fun datom ->
      if schema_datom datom then Some datom.e else None)
    |> List.sort_uniq compare
  in
  let active_datoms =
    touched_schema_entities
    |> List.concat_map (fun entity_id ->
      Db_access_impl.datoms db Eavt ~e:entity_id () |> List.of_seq)
  in
  let asserted_schema_datoms =
    tx_data
    |> List.filter (fun datom -> datom.added && schema_datom datom)
    |> List.rev
  in
  List.fold_left append_unique_rev [] (asserted_schema_datoms @ active_datoms)
  |> List.rev

let schema_fields = Schema.schema_fields

let schema_from_transaction_datoms = Schema.schema_from_transaction_datoms

let transact_apply_context : Transact_impl.apply_context =
  { resolve_context = transact_resolve_context
  ; is_filtered
  ; schema_from_transaction_datoms =
      (fun ?(validate = true) ?removed_field_attrs ~strict ~removed_attrs ~removed_fields ~ignored_schema_entities schema datoms ->
        schema_from_transaction_datoms
          ~validate
          ~strict
          ~removed_attrs
          ~removed_fields
          ~ignored_schema_entities
          ?removed_field_attrs
          schema
          datoms)
  ; schema_datoms = schema_datoms_for_tx
  ; schema_fields
  ; current_attr_value = current_attr_value_db
  ; add_entity_attr_value = add_entity_attr_value_db
  ; same_fact
  ; add_user_datom_with_report = add_user_datom_with_report_db
  ; is_tuple_attr
  ; tuple_attrs_for_source
  ; is_unique_identity
  ; retract_user_attr_with_report = retract_user_attr_with_report_db
  ; retract_active_datom_with_report = retract_active_datom_with_report_db
  ; retract_entity_with_report = retract_entity_with_report_db
  ; compare_and_set_matches = compare_and_set_matches_db
  ; compare_and_set_failure_message = compare_and_set_failure_message_db
  ; datom
  ; normalize_datom_for_schema
  ; add_active_datom_with_report = add_active_datom_with_report_db
  ; validate_explicit_upsert_target = validate_explicit_upsert_target_db
  ; entity_unique_identity = entity_unique_identity_db
  ; existing_unique_entity =
      (fun db attr value ->
        Db_access_impl.find_datom db Avet ~a:attr ~v:value ()
        |> Option.map (fun d -> d.e))
  ; existing_entity_datoms =
      (fun db entity_id ->
        Db_access_impl.datoms db Eavt ~e:entity_id ()
        |> List.of_seq)
  ; existing_entity_attr_datoms =
      (fun db entity_id attr ->
        Db_impl.entity_attr_datoms db entity_id attr)
  ; datoms_referencing_entity =
      (fun db entity_id -> incoming_ref_datoms db [ entity_id ])
  ; value_equal
  ; normalize_entity_attr_value
  ; tuple_direct_write_matches_sources = tuple_direct_write_matches_sources_db
  ; refresh_tuple_attrs_for_source = refresh_tuple_attrs_for_source_db
  ; refresh_db_indexes_with_added_datoms
  ; refresh_db_indexes_with_tx_data
  ; refresh_db_identity
  ; tx_memo = transact_tx_memo
  }

let apply_tx tx_ops db =
  Transact_impl.apply_tx transact_apply_context tx_ops db

let db_with tx_ops db =
  let db_after, _, _ = apply_tx tx_ops db in
  db_after

(* Replay committed datoms through the transaction path. Each change sees
   earlier releases, claims and schema updates, and a conflict rolls back
   the whole group. Decode stored values using the schema at that step. *)
let tail_apply_context =
  { transact_apply_context with
    normalize_datom_for_schema = Storage.normalize_stored_datom
    (* The tail already contains derived tuple changes and component
       retractions. Apply them directly without generating them again. *)
  ; retract_user_attr_with_report = (fun _ -> retract_active_datom_with_report_db)
  }

let apply_tail_group db group =
  (* An ident replacement emits a retraction followed by its assertion.
     Let the cardinality-one add perform that retraction. Replaying it as
     a standalone schema removal would also drop the old attribute. *)
  let rec operations acc = function
    | old :: (next :: _ as rest)
      when not old.added && old.a = "db/ident" && next.added
           && next.e = old.e && next.a = old.a && not (value_equal old.v next.v) ->
      operations acc rest
    | d :: rest -> operations (Raw_datom d :: acc) rest
    | [] -> List.rev acc
  in
  let ops = operations [] group in
  let after, _, _ = Transact_impl.apply_tx tail_apply_context ops db in
  after

let storage_tail_context : Storage.tail_context =
  { apply_group = apply_tail_group }

let db_with_tail db tail =
  Storage.db_with_tail storage_tail_context db tail

let storage_restore_context : Storage.restore_context =
  { next_db_uid; db_with_tail }

let restore storage =
  Storage.restore storage_restore_context storage

let restore_conn storage =
  let context : Conn.restore_context = { restore; restore_tail_groups } in
  Conn.restore context storage

let tx_meta_skips_store tx_meta =
  List.exists
    (function
      | "skip-store?", Bool true -> true
      | _ -> false)
    tx_meta

let persist_transact_tail ~tx_meta db tx_data =
  if tx_data = [] || tx_meta_skips_store tx_meta then
    db
  else
    match db.storage_ref with
    | None -> db
    | Some storage ->
      let groups = restore_tail_groups storage in
      if
        storage_tail_datom_count groups + List.length tx_data
        > storage_tail_compaction_threshold db
      then
        store ~storage db
      else begin
        store_tail storage (groups @ [ tx_data ]);
        db
      end

let transact_report ?(tx_meta = []) db tx_ops =
  let db_after, tempids, tx_data = apply_tx tx_ops db in
  { db_before = db; db_after; tx_data; tempids; tx_meta }

let transact ?(tx_meta = []) db tx_ops =
  let report = transact_report ~tx_meta db tx_ops in
  let db_after = persist_transact_tail ~tx_meta report.db_after report.tx_data in
  { report with db_after }

(* upstream with/db-with are pure trial transactions: no tail persistence,
   no compaction. Persisting a trial tx writes datoms the conn never committed
   and can trigger a full store of the trial db, after which the real commit
   rewrites every index node (its lineage never saw the trial's addresses). *)
let with_tx ?tx_meta db tx_ops = transact_report ?tx_meta db tx_ops

let transact_conn ?(tx_meta = []) conn tx_data =
  let context : Conn.transact_context =
    { store
    ; store_tail
    ; storage_tail_datom_count
    ; storage_tail_compaction_threshold
    ; transact = (fun ~tx_meta db tx_data -> transact_report ~tx_meta db tx_data)
    }
  in
  Conn.transact context ~tx_meta conn tx_data

let apply_report (conn : conn) (report : tx_report) : tx_report =
  let context : Conn.transact_context =
    { store
    ; store_tail
    ; storage_tail_datom_count
    ; storage_tail_compaction_threshold
    ; transact = (fun ~tx_meta db tx_data -> transact_report ~tx_meta db tx_data)
    }
  in
  Conn.apply_report context conn report

let transact_bang ?tx_meta conn tx_data = transact_conn ?tx_meta conn tx_data

let transact_async ?tx_meta conn tx_data = transact_conn ?tx_meta conn tx_data

let last_tempid = ref 0

let tempid ?part ?value () =
  match part, value with
  | Some "db.part/tx", _ | Some ":db.part/tx", _ -> CurrentTx
  | _, Some value when value > 0 -> Entity_id (validate_entity_id value)
  | _, Some value -> Temp_id (string_of_int value)
  | _ ->
    decr last_tempid;
    Temp_id (string_of_int !last_tempid)

let resolve_tempid ?db:_ tempids tempid = List.assoc_opt tempid tempids

let entid_ref = Db_access_impl.entid_ref
let datoms = Db_access_impl.datoms
let fold_datoms = Db_access_impl.fold_datoms
let datoms_ref = Db_access_impl.datoms_ref
let datoms_list db index ?e ?a ?v ?tx () =
  Db_access_impl.datoms_list db index ?e ?a ?v ?tx ()

let find_datom = Db_access_impl.find_datom
let find_datom_ref = Db_access_impl.find_datom_ref
let seek_datoms = Db_access_impl.seek_datoms
let seek_datoms_ref = Db_access_impl.seek_datoms_ref
let rseek_datoms = Db_access_impl.rseek_datoms
let rseek_datoms_ref = Db_access_impl.rseek_datoms_ref
let index_range = Db_access_impl.index_range

let diff = Db_impl.diff

let db_hash = Db_impl.hash

let db_hash_cache_size = Db_impl.hash_cache_size

let squuid = Db_impl.squuid

let squuid_time_millis = Db_impl.squuid_time_millis

let reset_conn ?(tx_meta = []) conn db =
  let context : Conn.reset_context =
    { store; datoms = (fun db -> datoms_list db Eavt ()) }
  in
  Conn.reset context ~tx_meta conn db

let reset_conn_bang ?tx_meta conn db = reset_conn ?tx_meta conn db

module Entity_refs_impl = Entity_refs.Make (struct
  let lookup_ref_entity_id db attr value = lookup_ref_entity_id_db db attr value
  let entid = entid_db
  let ident_attr = ident_attr
  let normalize_value = normalize_value
end)

let entity_id_of_ref = Entity_refs_impl.entity_id_of_ref
let resolve_ref_value = Entity_refs_impl.resolve_ref_value

let values_compare_equal_fast left right =
  match left, right with
  | Nil, Nil -> true
  | Int64 left, Int64 right ->
    left = right
  | Ref left, Ref right ->
    left = right
  | Int64 left, Ref right ->
    left = Int64.of_int right
  | Ref left, Int64 right ->
    Int64.of_int left = right
  | String left, String right
  | Symbol left, Symbol right
  | Keyword left, Keyword right
  | Uuid left, Uuid right
  | Regex left, Regex right ->
    left = right
  | Bool left, Bool right -> left = right
  | Instant left, Instant right -> left = right
  | TxRef, TxRef -> true
  | _ -> compare_value left right = 0

(* upstream -search db [nil attr v]: avet slice when the attr is indexed
   (a ref, unique, or :db/index attr), else an aevt scan filtered by value *)
let search_attr_value db attr value =
  if Db_access_impl.is_avet_accessible db attr then
    Db_access_impl.datoms db Avet ~a:attr ~v:value ()
  else
    Db_access_impl.search_datoms db Aevt ~a:attr ()
    |> Seq.filter (fun datom -> values_compare_equal_fast datom.v value)

(* Entity lookups skip the full datoms accessor (arg resolution, duplicate
   merge, filter_pred) when none of it applies, but still stream the bounded
   slice. Direct PSet.slice materializes the whole entity slice before
   returning a sequence, which dominates hostile wide-entity render traffic on
   storage-backed indexes. *)
let entity_index_datoms_seq db entity_id =
  let bound = datom ~e:entity_id ~a:"" ~v:Nil () in
  let cmp left right = compare left.e right.e in
  PSet.slice_seq ~from_:bound ~to_:bound ~cmp db.eavt_index |> PSet.to_seq

let entity_attr_index_datoms_seq db entity_id attr =
  let bound = datom ~e:entity_id ~a:attr ~v:Nil () in
  let cmp left right =
    match compare left.e right.e with
    | 0 -> Util.compare_attr left.a right.a
    | c -> c
  in
  PSet.slice_seq ~from_:bound ~to_:bound ~cmp db.eavt_index |> PSet.to_seq

let entity_eavt_seq db entity_id =
  match db.duplicate_datoms, db.filter_pred with
  | [], None -> entity_index_datoms_seq db entity_id
  | _ -> datoms db Eavt ~e:entity_id ()

let iter_entity_eavt f db entity_id =
  fold_datoms (fun () datom -> f datom) () db Eavt ~e:entity_id ()

let entity_attr_eavt_seq db entity_id attr =
  match db.duplicate_datoms, db.filter_pred with
  | [], None -> entity_attr_index_datoms_seq db entity_id attr
  | _ -> datoms db Eavt ~e:entity_id ~a:attr ()

let entity_context =
  { Entity.datoms_by_entity = entity_eavt_seq
  ; datoms_by_entity_attr = entity_attr_eavt_seq
  ; datoms_by_avet_ref = (fun db attr entity_id -> search_attr_value db attr (Ref entity_id))
  ; all_datoms = (fun db -> datoms db Eavt ())
  ; compare_value
  ; cardinality
  ; is_ref_attr
  ; is_component
  ; reverse_ref
  ; is_reverse_ref
  ; entity_id_of_ref
  }

let entity db entity_ref =
  Entity.entity entity_context db entity_ref

let entity_attr_raw = Entity.entity_attr_raw

let entity_attr entity attr =
  Entity.entity_attr entity_context entity attr

let entity_attrs = Entity.entity_attrs

let entity_db = Entity.entity_db

let is_entity = Entity.is_entity

let entity_equal = Entity.entity_equal

let entity_hash = Entity.entity_hash

let touch entity =
  Entity.touch entity_context entity

module Pull_api_impl = Pull_api

let pull_api_context : Pull_api_impl.context =
  { compare_value
  ; entity
  ; entity_attr_raw
  ; entity_attrs
  ; iter_datoms_by_entity = iter_entity_eavt
  ; all_datoms = (fun db -> datoms db Eavt ())
  ; datoms_by_avet_ref = (fun db attr entity_id -> search_attr_value db attr (Ref entity_id))
  ; cardinality
  ; is_ref_attr
  ; is_component
  ; is_reverse_ref
  ; reverse_ref
  ; entity_id_of_ref
  }

let with_timeout_ms = Query_timeout.with_timeout_ms

let pull ?visitor db selector entity_ref =
  Pull_api_impl.pull ?visitor pull_api_context db selector entity_ref

let pull_many ?visitor db selector entity_refs =
  Pull_api_impl.pull_many ?visitor pull_api_context db selector entity_refs

module Parser_impl = Parser

let read_edn = Parser_impl.read_edn

let query_value_of_form form = normalize_value (Parser_impl.query_value_of_form form)

let query_form_of_value = Parser_impl.query_form_of_value

module Data_readers_impl = Data_readers

let data_readers_context : Data_readers_impl.context =
  { tx0
  ; read_edn
  ; query_value_of_form
  ; datom
  ; validate_schema
  ; empty_db = (fun ?(schema = []) () -> empty_db ~schema ())
  ; max_eid_with_entity_id = Db_impl.max_eid_with_entity_id
  ; max_eid_in_value
  ; resolve_value_for_attr =
      (fun db attr datoms tx max_eid tempids value ->
        let datom_db = init_db ~schema:db.schema datoms in
        let value, max_eid, tempids =
          resolve_value_for_attr db attr datom_db tx max_eid
            (Transact_impl.tempid_map_of_list tempids) value
        in
        value, max_eid, Transact_impl.tempid_map_order tempids)
  ; init_db = (fun ?(schema = []) datoms -> init_db ~schema datoms)
  }

module Data_readers = struct
  let attr_of_edn_key = Data_readers_impl.attr_of_edn_key
  let tx_attr_of_edn_key = Data_readers_impl.tx_attr_of_edn_key
  let tx_op_name_of_edn_form = Data_readers_impl.tx_op_name_of_edn_form
  let is_edn_attr_key = Data_readers_impl.is_edn_attr_key
  let keyword_name_of_form = Data_readers_impl.keyword_name_of_form
  let entity_ref_of_edn_form form = Data_readers_impl.entity_ref_of_edn_form data_readers_context form
  let tx_data_of_edn_form form = Data_readers_impl.tx_data_of_edn_form data_readers_context form
  let parse_tx_data_string input = Data_readers_impl.parse_tx_data_string data_readers_context input
  let schema_of_edn_form form = Data_readers_impl.schema_of_edn_form data_readers_context form
  let schema_of_edn_string input = Data_readers_impl.schema_of_edn_string data_readers_context input
  let db_from_reader_form form = Data_readers_impl.db_from_reader_form data_readers_context form
  let db_from_reader_string input = Data_readers_impl.db_from_reader_string data_readers_context input
end

let parse_tx_data_string = Data_readers.parse_tx_data_string
let schema_of_edn_string = Data_readers.schema_of_edn_string
let db_from_reader_string = Data_readers.db_from_reader_string

let db_with_string input db =
  db_with (parse_tx_data_string input) db

let transact_string ?tx_meta db input =
  transact ?tx_meta db (parse_tx_data_string input)

let with_tx_string ?tx_meta db input =
  with_tx ?tx_meta db (parse_tx_data_string input)

let transact_conn_string ?tx_meta conn input =
  transact_conn ?tx_meta conn (parse_tx_data_string input)

let transact_bang_string ?tx_meta conn input =
  transact_conn_string ?tx_meta conn input

let transact_async_string ?tx_meta conn input =
  transact_conn_string ?tx_meta conn input

module Pull_parser_impl = Pull_parser

let pull_parser_context : Pull_parser_impl.context =
  { cardinality
  ; is_ref_attr
  ; is_reverse_ref
  ; reverse_ref
  ; query_value_of_form
  ; read_edn
  ; split_keyword
  }

let parse_pull_pattern db form =
  Pull_parser_impl.parse_pattern pull_parser_context db form

let parse_pull_pattern_string db input =
  Pull_parser_impl.parse_pattern_string pull_parser_context db input

let resolve_query_value db value = resolve_ref_value ~preserve_vector:true db value

let query_result_context db : Query.result_resolution_context =
  { validate_entity_id
  ; resolve_query_value = resolve_query_value db
  ; lookup_ref_entity_id = (fun attr value -> entity_id_of_ref db (Lookup_ref (attr, value)))
  }

let query_match_context db : Query.match_context =
  { result_resolution_context = query_result_context db
  ; source_db = db
  ; ident_entity_id = (fun ident -> entid db ident_attr (Keyword ident))
  ; unresolved_lookup_ref_message
  ; value_equal
  ; coerce_tuple_lookup_value = (fun attr value -> coerce_tuple_lookup_value_db db attr value)
  }

let query_result_entity_id db result =
  Query.query_result_entity_id (query_result_context db) result

let bind_var db name value bindings =
  if List.mem_assoc name bindings then
    Query.bind_var (query_result_context db) name value bindings
  else
    Some ((name, value) :: bindings)

(* A bound term in entity position that cannot resolve to an entity id makes
   the pattern unsatisfiable — upstream `-search` finds no datoms. A term
   carrying no binding (variable, wildcard) imposes no constraint. *)
type entity_term_resolution =
  | Resolved_eid of int
  | Unresolved_eid
  | No_eid_constraint

let query_entity_id_term db = function
  | QEntity entity_id -> Resolved_eid entity_id
  | QIdent ident ->
    (match entid db ident_attr (Keyword ident) with
     | Some entity_id -> Resolved_eid entity_id
     | None -> Unresolved_eid)
  | QValue (Int64 entity_id) ->
    (match Util.int64_to_int entity_id with
     | Some entity_id -> Resolved_eid entity_id
     | None -> Unresolved_eid)
  | QValue value ->
    (match Query.query_result_entity_id (query_result_context db) (Result_value value) with
     | Some entity_id -> Resolved_eid entity_id
     | None ->
       (* match_query_term resolves keyword idents in entity position *)
       (match resolve_query_value db value with
        | Some (Keyword ident) ->
          (match entid db ident_attr (Keyword ident) with
           | Some entity_id -> Resolved_eid entity_id
           | None -> Unresolved_eid)
        | _ -> Unresolved_eid))
  | _ -> No_eid_constraint

let query_value_term = function
  | QValue value -> Some value
  (* a variable bound to an entity id substitutes to QEntity; in value position
     that entity is the ref value of the datom *)
  | QEntity entity_id -> Some (Ref entity_id)
  | _ -> None

let query_tx_term = function
  | Some (QValue (Int64 tx)) -> Util.int64_to_int tx
  | _ -> None

let query_attr_uses_avet db attr =
  is_ref_attr db attr || is_unique db attr || is_indexed db attr

let query_value_uses_avet = function
  | Nil | List _ | Vector _ | Map _ | Set _ | Tuple _ | TxRef -> false
  | Int64 _ | Float _ | String _ | Symbol _ | Bool _ | Keyword _ | Uuid _ | Instant _ | Regex _ | Ref _ | Ref_to _ -> true

let resolve_query_value_for_attr db attr value =
  match ref_attr_for_value_resolution db attr, entity_ref_of_ref_attr_value value with
  | Some _, Some entity_ref ->
    Option.map (fun entity_id -> Ref entity_id) (entid_ref db entity_ref)
  | _ -> resolve_query_value db value

let datom_value_matcher db attr value =
  match resolve_query_value_for_attr db attr value with
  | None -> None
  | Some value ->
    let value =
      if is_tuple_attr db attr then
        coerce_tuple_lookup_value_db db attr value
      else
        normalize_value value
    in
    let ident_entity_value =
      match value, ref_attr_for_value_resolution db attr with
      | Keyword ident, None -> Option.map (fun entity_id -> Ref entity_id) (entid db ident_attr (Keyword ident))
      | _ -> None
    in
    Some
      ( value
      , ident_entity_value
      , fun datom ->
        values_compare_equal_fast datom.v value
        ||
        match ident_entity_value with
        | Some entity_value -> values_compare_equal_fast datom.v entity_value
        | None -> false )

let datoms_by_attr_value ?e db attr value =
  match datom_value_matcher db attr value with
  | None -> []
  | Some (value, ident_entity_value, datom_value_matches) ->
    match e with
    | Some entity_id ->
      datoms_list db Eavt ~e:entity_id ~a:attr ()
      |> List.filter datom_value_matches
    | None when query_value_uses_avet value && query_attr_uses_avet db attr ->
      let primary = datoms_list db Avet ~a:attr ~v:value () in
      (match ident_entity_value with
       | None -> primary
       | Some entity_value ->
         let aliases = datoms_list db Avet ~a:attr ~v:entity_value () in
         List.merge (Util.compare_datom Aevt) primary aliases)
    | None ->
      datoms_list db Aevt ~a:attr ()
      |> List.filter datom_value_matches

let pattern_value_needs_attr_resolution db attr value =
  is_tuple_attr db attr
  ||
  match ref_attr_for_value_resolution db attr, entity_ref_of_ref_attr_value value with
  | Some _, Some _ -> true
  | _ ->
    (match value with
     | Keyword ident -> Option.is_some (entid db ident_attr (Keyword ident))
     | _ -> false)

let primary_attr_datoms db index attr =
  let attr_prefix_datoms index index_set =
    let bound = datom ~e:0 ~a:attr ~v:Nil () in
    let compare_prefix left right = Util.compare_attr left.a right.a in
    let cmp left right =
      if right == bound then compare_prefix left right
      else if left == bound then -compare_prefix right left
      else Util.compare_datom index left right
    in
    PSet.slice ~from_:bound ~to_:bound ~cmp index_set
  in
  match index with
  | Aevt ->
    (match Hashtbl.find_opt db.aevt_by_attr attr with
     | Some datoms -> datoms
     | None ->
       let datoms = attr_prefix_datoms Aevt db.aevt_index in
       Hashtbl.replace db.aevt_by_attr attr datoms;
       datoms)
  | Avet ->
    (match Hashtbl.find_opt db.avet_by_attr attr with
     | Some datoms -> datoms
     | None ->
       let datoms = attr_prefix_datoms Avet db.avet_index in
       Hashtbl.replace db.avet_by_attr attr datoms;
       datoms)
  | Eavt -> PSet.to_list db.eavt_index

let primary_attr_datoms_seq db index ?e ~a ?v ?tx () =
  let datoms = primary_attr_datoms db index a in
  match e, v, tx with
  | None, None, None -> List.to_seq datoms
  | _ ->
    datoms
    |> List.to_seq
    |> Seq.filter (fun datom ->
      (match e with
       | Some entity_id -> datom.e = entity_id
       | None -> true)
      &&
      (match v with
       | Some value -> values_compare_equal_fast datom.v value
       | None -> true)
      &&
      match tx with
      | Some tx -> datom.tx = tx
      | None -> true)

let query_attr_datoms_seq db index ?e ~a ?v ?tx () =
  match db.duplicate_datoms with
  | [] -> datoms db index ?e ~a ?v ?tx ()
  | _ -> primary_attr_datoms_seq db index ?e ~a ?v ?tx ()

let pattern_datoms db e_term a_term v_term tx_term =
  match query_entity_id_term db e_term with
  | Unresolved_eid -> Seq.empty
  | resolution ->
    let e =
      match resolution with
      | Resolved_eid entity_id -> Some entity_id
      | Unresolved_eid | No_eid_constraint -> None
    in
  let v = query_value_term v_term in
  let tx = query_tx_term tx_term in
  let matches_optional_e_tx datom =
    (match e with
     | Some entity_id -> datom.e = entity_id
     | None -> true)
    &&
    match tx with
    | Some tx -> datom.tx = tx
    | None -> true
  in
  match a_term, v with
  | QAttr attr, Some value when not (pattern_value_needs_attr_resolution db attr value) ->
    if query_value_uses_avet value && query_attr_uses_avet db attr then
      query_attr_datoms_seq db Avet ?e ~a:attr ~v:value ?tx ()
    else
      query_attr_datoms_seq db Aevt ?e ~a:attr ~v:value ?tx ()
  | QAttr attr, Some value ->
    datoms_by_attr_value ?e db attr value
    |> List.to_seq
    |> Seq.filter matches_optional_e_tx
  | QAttr attr, _ ->
    (* An e-bounded attr probe resolves to one streaming (e, a) eavt slice
       when no duplicate bookkeeping or filter applies. *)
    (match e, db.duplicate_datoms, db.filter_pred with
     | Some entity_id, [], None -> entity_attr_index_datoms_seq db entity_id attr
     | _ -> query_attr_datoms_seq db Aevt ?e ~a:attr ?tx ())
  | QValue (Keyword attr | String attr | Symbol attr), _ ->
    (* A definite attr name that skipped bound_attr_pattern_term resolves
       like QAttr — never a full eavt scan. *)
    query_attr_datoms_seq db Aevt ?e ~a:attr ?tx ()
  | (QValue _ | QEntity _), _ ->
    (* A resolved non-attr constant in attr position cannot match any
       datom — answer empty instead of scanning eavt. *)
    Seq.empty
  | _ -> datoms db Eavt ?e ?v ?tx ()

let fold_pattern_datoms db e_term a_term v_term tx_term ~init ~f =
  match query_entity_id_term db e_term with
  | Unresolved_eid -> init
  | resolution ->
    let e =
      match resolution with
      | Resolved_eid entity_id -> Some entity_id
      | Unresolved_eid | No_eid_constraint -> None
    in
  let v = query_value_term v_term in
  let tx = query_tx_term tx_term in
  let matches_optional_e_tx datom =
    (match e with
     | Some entity_id -> datom.e = entity_id
     | None -> true)
    &&
    match tx with
    | Some tx -> datom.tx = tx
    | None -> true
  in
  match a_term, v with
  | QAttr attr, Some value when not (pattern_value_needs_attr_resolution db attr value) ->
    if query_value_uses_avet value && query_attr_uses_avet db attr then
      fold_datoms f init db Avet ?e ~a:attr ~v:value ?tx ()
    else
      fold_datoms f init db Aevt ?e ~a:attr ~v:value ?tx ()
  | QAttr attr, Some value ->
    datoms_by_attr_value ?e db attr value
    |> List.fold_left (fun acc datom -> if matches_optional_e_tx datom then f acc datom else acc) init
  | QAttr attr, _ ->
    fold_datoms f init db Aevt ?e ~a:attr ?tx ()
  | QValue (Keyword attr | String attr | Symbol attr), _ ->
    fold_datoms f init db Aevt ?e ~a:attr ?tx ()
  | (QValue _ | QEntity _), _ -> init
  | _ -> fold_datoms f init db Eavt ?e ?v ?tx ()

let pattern_comparison_datoms db terms predicate threshold =
  let attr =
    match terms with
    | [ _; QAttr attr; _ ]
    | [ _; QAttr attr; _; _ ]
    | [ _; QAttr attr; _; _; _ ]
      when (not (is_reverse_ref attr)) && query_attr_uses_avet db attr ->
      Some attr
    | _ -> None
  in
  let entity_constraint =
    match terms with
    | e_term :: _ -> query_entity_id_term db e_term
    | [] -> No_eid_constraint
  in
  let tx_constraint =
    match terms with
    | [ _; _; _; tx_term ] | [ _; _; _; tx_term; _ ] -> query_tx_term (Some tx_term)
    | _ -> None
  in
  let matches_constraints datom =
    (match entity_constraint with
     | Resolved_eid entity_id -> datom.e = entity_id
     | Unresolved_eid -> false
     | No_eid_constraint -> true)
    &&
    match tx_constraint with
    | Some tx -> datom.tx = tx
    | None -> true
  in
  let constrain datoms = Seq.filter matches_constraints datoms in
  match attr, predicate with
  | Some attr, GreaterThan | Some attr, GreaterOrEqual -> Some (constrain (index_range db attr ~start:threshold ()))
  | Some attr, LessThan | Some attr, LessOrEqual -> Some (constrain (index_range db attr ~stop:threshold ()))
  | _ -> None

let match_data_pattern_with_context context bindings e_term a_term v_term datom =
  Query.match_pattern_clause context bindings e_term a_term v_term datom

let match_data_pattern_tx_with_context context bindings e_term a_term v_term tx_term datom =
  Query.match_pattern_tx_clause context bindings e_term a_term v_term tx_term datom

let match_data_pattern_tx_op_with_context context bindings e_term a_term v_term tx_term op_term datom =
  Query.match_pattern_tx_op_clause context bindings e_term a_term v_term tx_term op_term datom

let query_source_context db : Query.source_context =
  let match_context = query_match_context db in
  let context_for source_db =
    if source_db == db then match_context else query_match_context source_db in
  { match_context
  ; pattern_datoms
  ; fold_pattern_datoms
  ; pattern_comparison_datoms
  ; match_data_pattern = (fun source_db bindings e a v datom ->
      match_data_pattern_with_context (context_for source_db) bindings e a v datom)
  ; match_data_pattern_tx = (fun source_db bindings e a v tx datom ->
      match_data_pattern_tx_with_context (context_for source_db) bindings e a v tx datom)
  ; match_data_pattern_tx_op = (fun source_db bindings e a v tx op datom ->
      match_data_pattern_tx_op_with_context (context_for source_db) bindings e a v tx op datom)
  }

let eval_query_term db bindings = function
  | QVar name -> List.assoc_opt name bindings
  | term -> Query.eval_query_term (query_match_context db) bindings term

let collect_query_terms_exn db bindings terms =
  Query.collect_query_terms_exn (query_match_context db) bindings terms


(* Clause evaluation (missing?, get-else, ...) issues many bounded
   (e, a) eavt lookups per row; route them through streaming index slices
   when no duplicate bookkeeping or filter applies — identical datoms as
   the full accessor, which still runs otherwise. *)
let query_eval_datoms db index ?e ?a ?v ?tx () =
  match index, e, a, v, tx, db.duplicate_datoms, db.filter_pred with
  | Eavt, Some entity_id, Some attr, None, None, [], None ->
    entity_attr_index_datoms_seq db entity_id attr
  | Eavt, Some entity_id, None, None, None, [], None ->
    entity_index_datoms_seq db entity_id
  | _ -> datoms db index ?e ?a ?v ?tx ()

let query_evaluator_context : Query_eval.evaluator_context =
  { result_resolution_context = query_result_context
  ; match_context = query_match_context
  ; datoms = query_eval_datoms
  ; is_reverse_ref
  ; reverse_ref
  ; compare_value
  ; split_keyword
  ; normalize_value
  }

let value_of_query_result = Query_eval.value_of_query_result
let value_has_count = Query_eval.value_has_count
let value_is_not_empty = Query_eval.value_is_not_empty
let matches_value_predicate = Query_eval.matches_value_predicate
let matches_numeric_predicate = Query_eval.matches_numeric_predicate
let comparison_chain_matches = Query_eval.comparison_chain_matches
let all_values_equal = Query_eval.all_values_equal
let matches_boolean_predicate = Query_eval.matches_boolean_predicate
let split_at = Query_eval.split_at
let values_equal = Query_eval.values_equal
let string_starts_with = Query_eval.string_starts_with
let string_ends_with = Query_eval.string_ends_with
let string_includes = Query_eval.string_includes

let string_includes_prefilter input query =
  query = "" || (String.contains input query.[0] && string_includes input query)
let string_is_blank = Query_eval.string_is_blank
let value_contains = Query_eval.value_contains

let source_db default_db sources name =
  Query.source_db default_db sources name


let match_query_source_pattern default_db source bindings terms =
  Query.match_query_source_pattern (query_source_context default_db) default_db source bindings terms

let match_source_pattern default_db sources source_name bindings terms =
  Query.match_source_pattern (query_source_context default_db) default_db sources source_name bindings terms

let match_relation_source_pattern default_db sources source_name bindings terms =
  Query.match_relation_source_pattern (query_source_context default_db) default_db sources source_name bindings terms

module Query_runtime_impl = Query_runtime.Make (struct
  let parse_pull_pattern = parse_pull_pattern
  let empty_db () = empty_db ()
  let query_form_of_value = query_form_of_value
  let source_db = source_db
  let query_result_entity_id = query_result_entity_id
  let pull = pull
  let query_match_context = query_match_context
  let eval_query_term = eval_query_term
  let bind_var = bind_var
  let resolve_query_value = resolve_query_value
  let entity_id_of_ref = entity_id_of_ref
  let edn_string_of_value = edn_string_of_value
end)

let collect_find_specs = Query_runtime_impl.collect_find_specs
let has_aggregates = Query_runtime_impl.has_aggregates
let aggregate_rows = Query_runtime_impl.aggregate_rows
let aggregate_rows_with = Query_runtime_impl.aggregate_rows_with
let non_aggregate_rows_with = Query_runtime_impl.non_aggregate_rows_with
let rule_invocation_binding = Query_runtime_impl.rule_invocation_binding
let propagate_rule_binding = Query_runtime_impl.propagate_rule_binding
let rule_invocation_callables = Query_runtime_impl.rule_invocation_callables
let bind_relation_row = Query_runtime_impl.bind_relation_row
let collection_values_of_input = Query_runtime_impl.collection_values_of_input
let row_values_of_input = Query_runtime_impl.row_values_of_input
let eval_ground_term_tuple = Query_runtime_impl.eval_ground_term_tuple
let eval_ground_term_relation = Query_runtime_impl.eval_ground_term_relation
let initial_query_context = Query_runtime_impl.initial_query_context

module Query_where_impl = Query_where.Make (struct
  let query_evaluator_context = query_evaluator_context
  let edn_string_of_value = edn_string_of_value
  let query_source_context = query_source_context
  let query_match_context = query_match_context
  let eval_query_term = eval_query_term
  let collect_query_terms_exn = collect_query_terms_exn
  let bind_var = bind_var
  let match_query_source_pattern = match_query_source_pattern
  let match_source_pattern = match_source_pattern
  let match_relation_source_pattern = match_relation_source_pattern
  let bind_relation_row = bind_relation_row
  let collection_values_of_input = collection_values_of_input
  let row_values_of_input = row_values_of_input
  let eval_ground_term_tuple = eval_ground_term_tuple
  let eval_ground_term_relation = eval_ground_term_relation
  let rule_invocation_binding = rule_invocation_binding
  let rule_invocation_callables = rule_invocation_callables
  let propagate_rule_binding = propagate_rule_binding
  let query_result_entity_id = query_result_entity_id
  let is_ref_attr = is_ref_attr
  let cardinality_one db attr = cardinality db attr = One
  let normalize_value = normalize_value
end)

let eval_clauses ?active_rules ?callables ?default_source db sources rules input_bindings where =
  Query_where_impl.eval_clauses ?active_rules ?callables ?default_source db sources rules input_bindings where
let eval_relation_rows = Query_where_impl.eval_relation_rows

let parser_query_context : Parser_impl.query_context =
  { empty_db = (fun () -> empty_db ())
  ; parse_pull_pattern
  ; value_of_query_result
  ; string_is_blank
  ; string_includes
  ; string_starts_with
  ; string_ends_with
  ; matches_value_predicate
  ; matches_numeric_predicate
  ; matches_boolean_predicate
  ; comparison_chain_matches
  ; all_values_equal
  ; value_has_count
  ; value_is_not_empty
  ; value_contains
  ; split_at
  ; values_equal
  }

let parse_find form = Parser_impl.parse_find parser_query_context form

let validate_rule_arities = Parser_impl.validate_rule_arities

let parse_binding = Parser_impl.parse_binding
let parse_in = Parser_impl.parse_in
let parse_with = Parser_impl.parse_with


let parse_query_return form = Parser_impl.parse_query_return parser_query_context form
let parse_query_return_map form = Parser_impl.parse_query_return_map parser_query_context form
let parse_query form = Parser_impl.parse_query parser_query_context form
let parse_query_string input = Parser_impl.parse_query_string parser_query_context input
let parse_query_string_with_pull_context ?default_pull_db ?pull_db_for_source input =
  Parser_impl.parse_query_string_with_pull_context parser_query_context ?default_pull_db ?pull_db_for_source input
let parse_query_return_string input = Parser_impl.parse_query_return_string parser_query_context input
let parse_query_return_string_with_pull_context ?default_pull_db ?pull_db_for_source input =
  Parser_impl.parse_query_return_string_with_pull_context parser_query_context ?default_pull_db ?pull_db_for_source input
let parse_query_return_map_string input = Parser_impl.parse_query_return_map_string parser_query_context input
let parse_query_return_map_string_with_pull_context ?default_pull_db ?pull_db_for_source input =
  Parser_impl.parse_query_return_map_string_with_pull_context parser_query_context ?default_pull_db ?pull_db_for_source input

module Pull_parser = struct
  let parse_pattern = parse_pull_pattern
  let parse_pattern_string = parse_pull_pattern_string
end

module Parser = struct
  let read_edn = read_edn
  let section_forms = Parser_impl.section_forms
  let query_form_section = Parser_impl.query_form_section
  let query_form_sections = Parser_impl.query_form_sections
  let query_form_map = Parser_impl.query_form_map
  let query_form_sequence = Parser_impl.query_form_sequence
  let query_symbol_name = Parser_impl.query_symbol_name
  let query_callable_name = Parser_impl.query_callable_name
  let is_plain_input_symbol = Parser_impl.is_plain_input_symbol
  let is_query_input_symbol = Parser_impl.is_query_input_symbol
  let query_input_name = Parser_impl.query_input_name
  let query_source_name = Parser_impl.query_source_name
  let is_query_source_symbol = Parser_impl.is_query_source_symbol
  let is_plain_rule_symbol = Parser_impl.is_plain_rule_symbol
  let aggregate_of_symbol = Parser_impl.aggregate_of_symbol
  let amount_aggregate_of_symbol = Parser_impl.amount_aggregate_of_symbol
  let dynamic_amount_aggregate_of_symbol = Parser_impl.dynamic_amount_aggregate_of_symbol
  let parse_find_arg = Parser_impl.parse_find_arg
  let parse_find_args = Parser_impl.parse_find_args
  let parse_output_var = Parser_impl.parse_output_var
  let parse_output_vars = Parser_impl.parse_output_vars
  let parse_flat_output_vars = Parser_impl.parse_flat_output_vars
  let parse_collection_output_var = Parser_impl.parse_collection_output_var
  let parse_relation_output_vars = Parser_impl.parse_relation_output_vars
  let nonempty_input_vars = Parser_impl.nonempty_input_vars
  let input_relation_vars = Parser_impl.input_relation_vars
  let input_var_of_form = Parser_impl.input_var_of_form
  let flat_input_vars = Parser_impl.flat_input_vars
  let parse_nested_input_binding = Parser_impl.parse_nested_input_binding
  let nested_relation_binding = Parser_impl.nested_relation_binding
  let parse_input_binding = Parser_impl.parse_input_binding
  let parse_inputs = Parser_impl.parse_inputs
  let input_declares_rules_var = Parser_impl.input_declares_rules_var
  let ensure_distinct_input_rules_var = Parser_impl.ensure_distinct_input_rules_var
  let parse_with_var = Parser_impl.parse_with_var
  let parse_with_section = Parser_impl.parse_with_section
  let parse_return_map_labels = Parser_impl.parse_return_map_labels
  let parse_return_map_section = Parser_impl.parse_return_map_section
  let lookup_ref_of_form = Parser_impl.lookup_ref_of_form
  let parse_pattern_term = Parser_impl.parse_pattern_term
  let comparison_predicate_of_symbol = Parser_impl.comparison_predicate_of_symbol
  let value_predicate_of_symbol = Parser_impl.value_predicate_of_symbol
  let numeric_predicate_of_symbol = Parser_impl.numeric_predicate_of_symbol
  let boolean_predicate_of_symbol = Parser_impl.boolean_predicate_of_symbol
  let unary_string_predicate_clause_of_symbol = Parser_impl.unary_string_predicate_clause_of_symbol
  let binary_string_predicate_clause_of_symbol = Parser_impl.binary_string_predicate_clause_of_symbol
  let equality_predicate_of_symbol = Parser_impl.equality_predicate_of_symbol
  let arithmetic_op_of_symbol = Parser_impl.arithmetic_op_of_symbol
  let query_attr_name = Parser_impl.query_attr_name
  let parse_data_pattern_clause = Parser_impl.parse_data_pattern_clause
  let parse_rule_expr = Parser_impl.parse_rule_expr
  let parse_source_pattern_clause = Parser_impl.parse_source_pattern_clause
  let parse_missing_clause = Parser_impl.parse_missing_clause
  let parse_get_else_clause = Parser_impl.parse_get_else_clause
  let parse_two_output_vars = Parser_impl.parse_two_output_vars
  let parse_get_some_clause = Parser_impl.parse_get_some_clause
  let parse_get_clause = Parser_impl.parse_get_clause
  let parse_core_value_function = Parser_impl.parse_core_value_function
  let parse_collection_function = Parser_impl.parse_collection_function
  let parse_flat_value_function = Parser_impl.parse_flat_value_function
  let ground_values_of_form = Parser_impl.ground_values_of_form
  let ground_relation_rows_of_form = Parser_impl.ground_relation_rows_of_form
  let dynamic_ground_term = Parser_impl.dynamic_ground_term
  let parse_ground_function = Parser_impl.parse_ground_function
  let parse_value_metadata_function = Parser_impl.parse_value_metadata_function
  let parse_string_transform_function = Parser_impl.parse_string_transform_function
  let parse_binding = parse_binding
  let parse_in = parse_in
  let parse_with = parse_with
  let parse_find = parse_find
  let parse_clause form = Parser_impl.parse_pattern_clause parser_query_context form
  let parse_rules form = Parser_impl.parse_rules parser_query_context (Some form)
  let parse_query = parse_query
  let parse_query_string = parse_query_string
  let parse_query_return = parse_query_return
  let parse_query_return_string = parse_query_return_string
  let parse_query_return_map = parse_query_return_map
  let parse_query_return_map_string = parse_query_return_map_string
end

let pull_string ?visitor db input entity_ref =
  pull ?visitor db (parse_pull_pattern_string db input) entity_ref

let pull_many_string ?visitor db input entity_refs =
  pull_many ?visitor db (parse_pull_pattern_string db input) entity_refs

module Pull_api = struct
  let pull = pull
  let pull_string = pull_string
  let pull_many = pull_many
  let pull_many_string = pull_many_string
end

module Query_api_impl = Query_api.Make (struct
  let empty_db () = empty_db ()
  let validate_rule_arities = validate_rule_arities
  let initial_query_context = initial_query_context
  let eval_clauses = eval_clauses
  let eval_relation_rows = eval_relation_rows
  let has_aggregates = has_aggregates
  let aggregate_rows = aggregate_rows
  let aggregate_rows_with = aggregate_rows_with
  let non_aggregate_rows_with = non_aggregate_rows_with
  let collect_find_specs = collect_find_specs
  let parse_query_string_with_pull_context = parse_query_string_with_pull_context
  let parse_query_return_string_with_pull_context = parse_query_return_string_with_pull_context
  let parse_query_return_map_string_with_pull_context = parse_query_return_map_string_with_pull_context
  let compare_value = compare_value
end)

module Query_impl = Query

let query_context = Query_api_impl.query_context

module Query = struct
  type closure_index = Query_impl.closure_index =
    { up : (int, value list) Hashtbl.t
    ; down : (int, int list) Hashtbl.t
    ; leaf_up : (int, value list) Hashtbl.t
    ; leaf_down : (value, int list) Hashtbl.t
    ; anc : (int, value list) Hashtbl.t
    ; desc : (int, int list) Hashtbl.t
    }

  type query_closure_cache = Query_impl.query_closure_cache =
    { closures : (string * string, closure_index) Hashtbl.t
    }

  type query_callables = Query_impl.query_callables =
    { callable_predicates : (string * (query_result list -> bool)) list
    ; callable_functions : (string * (query_result list -> query_result list option)) list
    ; callable_aggregates : (string * (query_result list -> query_result)) list
    ; callable_aliases : (string * string) list
    ; closure_cache : query_closure_cache option
    }

  type result_resolution_context = Query_impl.result_resolution_context =
    { validate_entity_id : int -> entity_id
    ; resolve_query_value : value -> value option
    ; lookup_ref_entity_id : attr -> value -> entity_id option
    }

  type match_context = Query_impl.match_context =
    { result_resolution_context : result_resolution_context
    ; source_db : db
    ; ident_entity_id : string -> entity_id option
    ; unresolved_lookup_ref_message : attr -> value -> string
    ; value_equal : value -> value -> bool
    ; coerce_tuple_lookup_value : attr -> value -> value
    }

  type source_context = Query_impl.source_context =
    { match_context : match_context
    ; pattern_datoms : db -> query_term -> query_term -> query_term -> query_term option -> datom Seq.t
    ; fold_pattern_datoms :
        'a.
        db ->
        query_term ->
        query_term ->
        query_term ->
        query_term option ->
        init:'a ->
        f:('a -> datom -> 'a) ->
        'a
    ; pattern_comparison_datoms :
        db -> query_term list -> comparison_predicate -> value -> datom Seq.t option
    ; match_data_pattern :
        db ->
        (string * query_result) list ->
        query_term ->
        query_term ->
        query_term ->
        datom ->
        (string * query_result) list option
    ; match_data_pattern_tx :
        db ->
        (string * query_result) list ->
        query_term ->
        query_term ->
        query_term ->
        query_term ->
        datom ->
        (string * query_result) list option
    ; match_data_pattern_tx_op :
        db ->
        (string * query_result) list ->
        query_term ->
        query_term ->
        query_term ->
        query_term ->
        query_term ->
        datom ->
        (string * query_result) list option
    }

  type input_context = Query_impl.input_context =
    { resolve_query_input_result : query_result -> query_result option
    ; bind_var :
        string ->
        query_result ->
        (string * query_result) list ->
        (string * query_result) list option
    ; entity_id_of_ref : entity_ref -> entity_id option
  }

  let empty_query_callables = Query_impl.empty_query_callables

  type simple_row_slot =
    | Simple_entity_slot
    | Simple_value_slot of attr
    | Simple_value_table of query_result option array

  let simple_same_entity_constant_rows ?inputs db query =
    let ( let* ) = Option.bind in
    match db.max_datom_e > 50_000, inputs, query.rules, query.with_vars with
    | true, _, _, _ -> None
    | false, Some _, _, _ | false, _, _ :: _, _ | false, _, _, _ :: _ -> None
    | false, None, [], [] ->
      let* find_vars =
        query.find
        |> List.fold_left
             (fun vars -> function
               | Find_var var -> Option.map (fun vars -> var :: vars) vars
               | _ -> None)
             (Some [])
        |> Option.map List.rev
      in
      let pattern_summary =
        List.fold_left
          (fun acc -> function
            | Pattern (QVar entity_var, QAttr attr, value_term)
              when (not (is_reverse_ref attr)) && cardinality db attr = One ->
              (match acc with
               | None -> None
               | Some (e_var, value_var_attrs, constant_patterns) ->
                 let e_var =
                   match e_var with
                   | None -> Some entity_var
                   | Some existing when existing = entity_var -> e_var
                   | Some _ -> None
                 in
                 (match e_var, value_term with
                  | None, _ -> None
                  | Some _, QVar value_var when value_var <> entity_var ->
                    Some (e_var, (value_var, attr) :: value_var_attrs, constant_patterns)
                  | Some _, QValue value ->
                    Some (e_var, value_var_attrs, (attr, value) :: constant_patterns)
                  | _ -> None))
            | _ -> None)
          (Some (None, [], []))
          query.where
      in
      let* e_var, value_var_attrs, constant_patterns =
        Option.bind pattern_summary (function
          | Some e_var, value_var_attrs, constant_patterns ->
            Some (e_var, List.rev value_var_attrs, List.rev constant_patterns)
          | None, _, _ -> None)
      in
      if constant_patterns = [] then
        None
      else
        let duplicate_value_var =
          let seen = Hashtbl.create (List.length value_var_attrs) in
          List.exists
            (fun (value_var, _) ->
              if Hashtbl.mem seen value_var then true
              else (
                Hashtbl.add seen value_var ();
                false ))
            value_var_attrs
        in
        if duplicate_value_var
           || not (List.for_all (fun (v, _) -> List.mem v find_vars) value_var_attrs)
        then
          None
        else
          (* Each constant clause either resolves into a datom set (when an
             avet seek can produce it) or stays a per-entity predicate to
             be decided once the driver is known. *)
          let constants =
            constant_patterns
            |> List.map (fun (attr, value) ->
              match datom_value_matcher db attr value with
              | None -> `Unresolvable
              | Some (value, ident_entity_value, datom_value_matches) ->
                if
                  Option.is_none ident_entity_value
                  && query_value_uses_avet value
                  && query_attr_uses_avet db attr
                then `Avet (attr, value)
                else `Verify (attr, datom_value_matches))
          in
          if List.exists (( = ) `Unresolvable) constants then
            Some []
          else
            let direct_index_ok = db.duplicate_datoms = [] && Option.is_none db.filter_pred in
            let iter_avet_exact attr value f =
              let bound = datom ~e:0 ~a:attr ~v:value () in
              let cmp left right =
                if right == bound then (
                  let c = Util.compare_attr left.a right.a in
                  if c <> 0 then c else compare_value left.v right.v)
                else if left == bound then (
                  let c = Util.compare_attr right.a left.a in
                  if c <> 0 then -c else -compare_value right.v left.v)
                else
                  Util.compare_datom Avet left right
              in
              PSet.iter_range ~from_:bound ~to_:bound ~cmp f db.avet_index
            in
            let e_cmp left right = Int.compare left.e right.e in
            let ea_cmp left right =
              let c = Int.compare left.e right.e in
              if c <> 0 then c else Util.compare_attr left.a right.a
            in
            let iter_entity_eavt entity_id f =
              let bound = datom ~e:entity_id ~a:"" ~v:Nil () in
              PSet.iter_range ~from_:bound ~to_:bound ~cmp:e_cmp f db.eavt_index
            in
            let iter_entity_attr_eavt entity_id attr f =
              let bound = datom ~e:entity_id ~a:attr ~v:Nil () in
              PSet.iter_range ~from_:bound ~to_:bound ~cmp:ea_cmp f db.eavt_index
            in
            let avet_specs =
              List.filter_map (function `Avet (a, v) -> Some (a, v) | _ -> None) constants
            in
            let verifiers =
              List.filter_map
                (function `Verify (attr, m) -> Some (attr, m) | _ -> None)
                constants
            in
            (* Single-AVET fast path without materializing scan_datoms when
               there is only one AVET clause and no duplicate/filter overhead. *)
            match avet_specs, verifiers, value_var_attrs, find_vars with
            | [ (driver_attr, driver_val) ], [], [], [ fv ]
              when direct_index_ok && fv = e_var ->
              let rows_rev = ref [] in
              iter_avet_exact driver_attr driver_val (fun d ->
                Query_timeout.poll ();
                rows_rev := [ Result_entity d.e ] :: !rows_rev);
              Some (List.rev !rows_rev)
            | [ (driver_attr, driver_val) ], verifiers, value_var_attrs, find_vars
              when direct_index_ok ->
              let verifier_arr = Array.of_list verifiers in
              let n_ver = Array.length verifier_arr in
              let ver_ok = Array.make n_ver false in
              let slot_specs =
                Array.of_list
                  (List.map
                     (fun var ->
                       if var = e_var then `Entity
                       else `Attr (List.assoc var value_var_attrs))
                     find_vars)
              in
              let n_slots = Array.length slot_specs in
              let slot_vals = Array.make n_slots None in
              let single_attr_slot =
                if n_ver > 0 then None
                else
                  let found = ref None in
                  let multi = ref false in
                  for i = 0 to n_slots - 1 do
                    match slot_specs.(i) with
                    | `Attr attr ->
                      (match !found with
                       | None -> found := Some (i, attr)
                       | Some (_, existing) when String.equal existing attr -> ()
                       | Some _ -> multi := true)
                    | `Entity -> ()
                  done;
                  if !multi then None else !found
              in
              let need_eavt =
                n_ver > 0
                || Array.exists (function `Attr _ -> true | `Entity -> false) slot_specs
              in
              let starts_with_entity =
                n_slots > 0 && slot_specs.(0) = `Entity
              in
              let prev_e = ref (-1) in
              let strictly_inc = ref starts_with_entity in
              let build_row entity_id =
                match n_slots with
                | 1 ->
                  (match slot_specs.(0) with
                   | `Entity -> Some [ Result_entity entity_id ]
                   | `Attr _ -> Option.map (fun v -> [ v ]) slot_vals.(0))
                | 2 ->
                  let v0 =
                    match slot_specs.(0) with
                    | `Entity -> Some (Result_entity entity_id)
                    | `Attr _ -> slot_vals.(0)
                  in
                  let v1 =
                    match slot_specs.(1) with
                    | `Entity -> Some (Result_entity entity_id)
                    | `Attr _ -> slot_vals.(1)
                  in
                  (match v0, v1 with
                   | Some a, Some b -> Some [ a; b ]
                   | _ -> None)
                | 3 ->
                  let get_slot i =
                    match slot_specs.(i) with
                    | `Entity -> Some (Result_entity entity_id)
                    | `Attr _ -> slot_vals.(i)
                  in
                  (match get_slot 0, get_slot 1, get_slot 2 with
                   | Some a, Some b, Some c -> Some [ a; b; c ]
                   | _ -> None)
                | _ ->
                  let rec loop i acc =
                    if i < 0 then Some acc
                    else
                      let v =
                        match slot_specs.(i) with
                        | `Entity -> Some (Result_entity entity_id)
                        | `Attr _ -> slot_vals.(i)
                      in
                      match v with
                      | Some x -> loop (i - 1) (x :: acc)
                      | None -> None
                  in
                  loop (n_slots - 1) []
              in
              let a_cmp left right = Util.compare_attr left.a right.a in
              let driver_eids = ref [] in
              let driver_count = ref 0 in
              let driver_prev = ref (-1) in
              let driver_unique = ref true in
              iter_avet_exact driver_attr driver_val (fun d ->
                let eid = d.e in
                if eid = !driver_prev then driver_unique := false
                else (
                  driver_prev := eid;
                  incr driver_count;
                  driver_eids := eid :: !driver_eids));
              let rows_rev = ref [] in
              if
                need_eavt
                && !driver_count >= 256
                && !driver_unique
                && db.max_datom_e <= 50_000
                && n_ver < 200
              then (
                let max_e = db.max_datom_e in
                let allowed = Bytes.make (max_e + 1) '\000' in
                List.iter
                  (fun eid ->
                    if eid >= 0 && eid <= max_e then Bytes.unsafe_set allowed eid '\001')
                  !driver_eids;
                let want = ref '\001' in
                for i = 0 to n_ver - 1 do
                  let attr, pred = verifier_arr.(i) in
                  let w = !want in
                  let next_w = Char.chr (i + 2) in
                  let b = datom ~e:0 ~a:attr ~v:Nil () in
                  PSet.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                    (fun d ->
                      let eid = d.e in
                      if eid >= 0 && eid <= max_e
                         && Bytes.unsafe_get allowed eid = w
                         && pred d
                      then
                        Bytes.unsafe_set allowed eid next_w)
                    db.aevt_index;
                  want := next_w
                done;
                let final_w = !want in
                let single_slot_attr =
                  match slot_specs with
                  | [| `Entity; `Attr target_attr |] -> Some (target_attr, true)
                  | [| `Attr target_attr; `Entity |] -> Some (target_attr, false)
                  | _ -> None
                in
                match single_slot_attr with
                | Some (target_attr, entity_first) ->
                  let b = datom ~e:0 ~a:target_attr ~v:Nil () in
                  let last_e = ref (-1) in
                  PSet.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                    (fun d ->
                      let eid = d.e in
                      if eid >= 0 && eid <= max_e
                         && Bytes.unsafe_get allowed eid = final_w
                         && eid <> !last_e
                      then (
                        last_e := eid;
                        let v = Query_impl.result_of_datom_v d in
                        let row =
                          if entity_first then [ Result_entity eid; v ]
                          else [ v; Result_entity eid ]
                        in
                        if !strictly_inc then (
                          if eid > !prev_e then prev_e := eid
                          else strictly_inc := false);
                        rows_rev := row :: !rows_rev))
                    db.aevt_index
                | None ->
                  let slot_tables =
                    Array.init n_slots (fun i ->
                      match slot_specs.(i) with
                      | `Entity -> None
                      | `Attr target_attr ->
                        let tbl = Array.make (max_e + 1) None in
                        let b = datom ~e:0 ~a:target_attr ~v:Nil () in
                        PSet.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                          (fun d ->
                            let eid = d.e in
                            if eid >= 0 && eid <= max_e
                               && Bytes.unsafe_get allowed eid = final_w
                               && Array.unsafe_get tbl eid = None
                            then
                              Array.unsafe_set tbl eid (Some (Query_impl.result_of_datom_v d)))
                          db.aevt_index;
                        Some tbl)
                  in
                  List.iter
                    (fun eid ->
                      if eid >= 0 && eid <= max_e && Bytes.unsafe_get allowed eid = final_w then (
                        for i = 0 to n_slots - 1 do
                          match slot_tables.(i) with
                          | None -> ()
                          | Some tbl -> slot_vals.(i) <- Array.unsafe_get tbl eid
                        done;
                        match build_row eid with
                        | None -> ()
                        | Some row ->
                          if !strictly_inc then (
                            if eid > !prev_e then prev_e := eid
                            else strictly_inc := false);
                          rows_rev := row :: !rows_rev))
                    (List.rev !driver_eids))
              else
                List.iter
                  (fun entity_id ->
                    Query_timeout.poll ();
                    let ok =
                      if not need_eavt then true
                      else
                        match single_attr_slot with
                        | Some (_, target_attr) ->
                          for i = 0 to n_slots - 1 do slot_vals.(i) <- None done;
                          let first_v = ref None in
                          iter_entity_attr_eavt entity_id target_attr (fun d ->
                            if !first_v = None then
                              first_v := Some (Query_impl.result_of_datom_v d));
                          (match !first_v with
                           | None -> false
                           | Some v ->
                             for i = 0 to n_slots - 1 do
                               match slot_specs.(i) with
                               | `Attr _ -> slot_vals.(i) <- Some v
                               | `Entity -> ()
                             done;
                             true)
                        | None ->
                          for i = 0 to n_ver - 1 do ver_ok.(i) <- false done;
                          for i = 0 to n_slots - 1 do slot_vals.(i) <- None done;
                          iter_entity_eavt entity_id (fun d ->
                            for i = 0 to n_ver - 1 do
                              if not ver_ok.(i) then
                                let attr, pred = verifier_arr.(i) in
                                if String.equal d.a attr && pred d then ver_ok.(i) <- true
                            done;
                            for i = 0 to n_slots - 1 do
                              match slot_specs.(i) with
                              | `Attr attr when slot_vals.(i) = None && String.equal d.a attr ->
                                slot_vals.(i) <- Some (Query_impl.result_of_datom_v d)
                              | _ -> ()
                            done);
                          let rec check_ver i =
                            if i >= n_ver then true
                            else if ver_ok.(i) then check_ver (i + 1)
                            else false
                          in
                          check_ver 0
                    in
                    if ok then
                      match build_row entity_id with
                      | None -> ()
                      | Some row ->
                        if !strictly_inc then (
                          if entity_id > !prev_e then prev_e := entity_id
                          else strictly_inc := false);
                        rows_rev := row :: !rows_rev)
                  (List.rev !driver_eids);
              let rows = List.rev !rows_rev in
              Some (if !strictly_inc then rows else List.sort_uniq compare rows)
            | _ ->
              let sets =
                List.map (fun (attr, value) -> datoms_list db Avet ~a:attr ~v:value ()) avet_specs
              in
              let scan_datoms, rest_sets, pending_verifiers =
                match
                  List.sort
                    (fun left right -> compare (List.length left) (List.length right))
                    sets
                with
                | driver :: rest -> driver, rest, verifiers
                | [] ->
                  (match verifiers with
                   | (attr, datom_value_matches) :: rest ->
                     ( datoms_list db Aevt ~a:attr () |> List.filter datom_value_matches
                     , []
                     , rest )
                   | [] -> [], [], [])
              in
              let attr_lean_ok =
                let driver_count = List.length scan_datoms in
                let memo = Hashtbl.create 8 in
                fun attr ->
                  match Hashtbl.find_opt memo attr with
                  | Some ok -> ok
                  | None ->
                    let ok =
                      match Hashtbl.find_opt db.aevt_by_attr attr with
                      | Some datoms -> driver_count * 4 <= List.length datoms
                      | None -> driver_count * 4 <= PSet.count db.eavt_index / 4
                    in
                    Hashtbl.replace memo attr ok;
                    ok
              in
              let constant_sets, verifiers =
                List.fold_left
                  (fun (sets, verifiers) (attr, datom_value_matches) ->
                    if attr_lean_ok attr then
                      sets, (attr, datom_value_matches) :: verifiers
                    else
                      (datoms_list db Aevt ~a:attr () |> List.filter datom_value_matches) :: sets
                    , verifiers)
                  (rest_sets, [])
                  pending_verifiers
              in
              let constant_sets =
                constant_sets
                |> List.map (fun datoms ->
                  let entities = Bytes.make (db.max_datom_e + 1) '\000' in
                  List.iter
                    (fun datom ->
                      if datom.e >= 0 && datom.e < Bytes.length entities then
                        Bytes.set entities datom.e '\001')
                    datoms;
                  entities)
              in
              let datom_of_attr entity_datoms attr =
                List.find_opt (fun datom -> datom.a = attr) entity_datoms
              in
              let entity_allowed entity_id entity_datoms =
                List.for_all
                  (fun entities ->
                    entity_id >= 0
                    && entity_id < Bytes.length entities
                    && Bytes.get entities entity_id = '\001')
                  constant_sets
                && List.for_all
                     (fun (attr, datom_value_matches) ->
                       match datom_of_attr entity_datoms attr with
                       | Some datom ->
                         (match db.filter_pred with
                          | Some pred -> pred datom
                          | None -> true)
                         && datom_value_matches datom
                       | None -> false)
                     verifiers
              in
              let slot_for_find_var var =
                if var = e_var then
                  Some Simple_entity_slot
                else
                  Option.map
                    (fun attr ->
                      if attr_lean_ok attr then
                        Simple_value_slot attr
                      else (
                        let values = Array.make (db.max_datom_e + 1) None in
                        primary_attr_datoms db Aevt attr
                        |> List.iter (fun datom ->
                          if datom.e >= 0 && datom.e < Array.length values then
                            values.(datom.e) <- Some (Query_impl.result_of_datom_v datom));
                        Simple_value_table values))
                    (List.assoc_opt var value_var_attrs)
              in
              let* row_slots =
                find_vars
                |> List.fold_left
                     (fun slots var ->
                       match slots with
                       | None -> None
                       | Some slots -> Option.map (fun slot -> slot :: slots) (slot_for_find_var var))
                     (Some [])
                |> Option.map List.rev
              in
              let need_entity_datoms =
                verifiers <> []
                || List.exists (function Simple_value_slot _ -> true | _ -> false) row_slots
              in
              let value_of_slot entity_id entity_datoms = function
                | Simple_entity_slot -> Some (Result_entity entity_id)
                | Simple_value_slot attr ->
                  Option.map
                    (fun datom -> Query_impl.result_of_datom_v datom)
                    (datom_of_attr entity_datoms attr)
                | Simple_value_table values ->
                  if entity_id >= 0 && entity_id < Array.length values then
                    values.(entity_id)
                  else None
              in
              let row_for_entity entity_id entity_datoms =
                row_slots
                |> List.fold_left
                     (fun row slot ->
                       match row with
                       | None -> None
                       | Some row ->
                         Option.map
                           (fun value -> value :: row)
                           (value_of_slot entity_id entity_datoms slot))
                     (Some [])
                |> Option.map List.rev
              in
              scan_datoms
              |> List.filter_map (fun datom ->
                Query_timeout.poll ();
                let entity_id = datom.e in
                let in_sets =
                  List.for_all
                    (fun entities ->
                      entity_id >= 0
                      && entity_id < Bytes.length entities
                      && Bytes.get entities entity_id = '\001')
                    constant_sets
                in
                match in_sets with
                | false -> None
                | true ->
                  let entity_datoms =
                    if need_entity_datoms then entity_index_datoms db entity_id else []
                  in
                  if entity_allowed entity_id entity_datoms then
                    row_for_entity entity_id entity_datoms
                  else None)
              |> List.sort_uniq compare
              |> fun rows -> Some rows

  let q ?inputs db query =
    match simple_same_entity_constant_rows ?inputs db query with
    | Some rows -> rows
    | None -> Query_impl.q query_context ?inputs db query

  let query_string_cache : (string, query) Hashtbl.t = Hashtbl.create 32
  let cached_query_string input =
    match Hashtbl.find_opt query_string_cache input with
    | Some query -> query
    | None ->
      let query = parse_query_string input in
      Hashtbl.replace query_string_cache input query;
      query

  let q_string ?inputs db input =
    let query =
      if string_includes input "pull" then
        parse_query_string_with_pull_context ~default_pull_db:db input
      else cached_query_string input
    in
    Query_timeout.with_query query (q ?inputs db)

  let q_with = Query_impl.q_with query_context
  let q_with_string = Query_impl.q_with_string query_context
  let q_sources = Query_impl.q_sources query_context
  let q_sources_string = Query_impl.q_sources_string query_context

  let only_source_inputs inputs =
    List.for_all
      (function
        | Input_source_decl _ -> true
        | _ -> false)
      inputs

  (* reverse attr spelling: _a means the source side — an entity
     "has" _a when another entity references it through a. The set of
     such entities is the ref targets of a's datoms. *)
  let reverse_base_attr attr =
    if String.length attr > 1 && attr.[0] = '_' then
      Some (String.sub attr 1 (String.length attr - 1))
    else
      None

  let entity_ids_with_attr db attr =
    let rec collect previous acc = function
      | [] -> List.rev acc
      | datom :: rest ->
        if Some datom.e = previous then
          collect previous acc rest
        else
          collect (Some datom.e) (datom.e :: acc) rest
    in
    collect None [] (primary_attr_datoms db Aevt attr)

  (* missing? keeps reverse navigation upstream: a reverse missing attr
     holds on entities referenced inbound through the base ref attr *)
  let entity_ids_with_missing_attr db attr =
    match reverse_base_attr attr with
    | Some base ->
      primary_attr_datoms db Aevt base
      |> List.filter_map (fun (datom : datom) ->
             (match datom.v with Ref id -> Some id | _ -> None))
      |> List.sort_uniq compare
    | None -> entity_ids_with_attr db attr

  let exact_attr_value_entity_ids db attr value =
    match resolve_query_value_for_attr db attr value with
    | None -> []
    | Some value ->
      if query_attr_uses_avet db attr then
        if db.duplicate_datoms = [] && Option.is_none db.filter_pred && query_value_uses_avet value then (
          let bound = datom ~e:0 ~a:attr ~v:value () in
          let cmp left right =
            if right == bound then (
              let c = Util.compare_attr left.a right.a in
              if c <> 0 then c else compare_value left.v right.v)
            else if left == bound then (
              let c = Util.compare_attr right.a left.a in
              if c <> 0 then -c else -compare_value right.v left.v)
            else
              Util.compare_datom Avet left right
          in
          let acc = ref [] in
          let prev = ref (-1) in
          PSet.iter_range ~from_:bound ~to_:bound ~cmp
            (fun d ->
              if d.e <> !prev then (
                prev := d.e;
                acc := d.e :: !acc))
            db.avet_index;
          List.rev !acc)
        else
          datoms db Avet ~a:attr ~v:value ()
          |> Seq.map (fun datom -> datom.e)
          |> List.of_seq
          |> List.sort_uniq compare
      else
        let value_matches =
          match value with
          | String wanted ->
            fun actual ->
              (match actual with
               | String actual ->
                 (wanted = "" || String.contains actual wanted.[0]) && String.equal actual wanted
               | _ -> false)
          | _ -> fun actual -> value_equal actual value
        in
        let rec collect acc = function
          | [] -> acc
          | datom :: rest ->
            let acc =
              if value_matches datom.v then
                datom.e :: acc
              else
                acc
            in
            collect acc rest
        in
        collect [] (primary_attr_datoms db Aevt attr)
        |> fun entity_ids ->
        collect entity_ids (Option.value (Hashtbl.find_opt db.duplicate_aevt_by_attr attr) ~default:[])
        |> List.sort_uniq compare

  let intersect_sorted_entity_ids left right =
    let rec loop acc left right =
      match left, right with
      | [], _ | _, [] -> List.rev acc
      | left_id :: left_rest, right_id :: right_rest ->
        if left_id = right_id then
          loop (left_id :: acc) left_rest right_rest
        else if left_id < right_id then
          loop acc left_rest right
        else
          loop acc left right_rest
    in
    loop [] left right

  (* Inline rule invocations whose bodies are plain clauses: params are
     replaced by the invocation's terms and body-local vars are renamed
     fresh so they cannot collide with the outer query — the same
     rewriting the generic engine does by evaluating the body in a
     nested binding. Multiple same-name rules wrap the expansions in an
     Or. Recursive or unhandled bodies leave the Rule clause in place
     and the collect below falls back to the generic engine. *)
  let expand_rule_clauses rules clauses =
    let fresh = ref 0 in
    let subst_terms_in_clause env clause =
      let term = function
        | QVar var -> (match List.assoc_opt var env with Some t -> t | None -> QVar var)
        | t -> t
      in
      let var_name name =
        match List.assoc_opt name env with
        | None -> Some name
        | Some (QVar v) -> Some v
        | Some _ -> None
      in
      let rec one = function
        | Pattern (e, a, v) -> Some (Pattern (term e, term a, term v))
        | PatternTx (e, a, v, tx) -> Some (PatternTx (term e, term a, term v, term tx))
        | PatternTxOp (e, a, v, tx, op) -> Some (PatternTxOp (term e, term a, term v, term tx, term op))
        | SourcePattern (s, e, a, v) -> Some (SourcePattern (s, term e, term a, term v))
        | SourcePatternTx (s, e, a, v, tx) -> Some (SourcePatternTx (s, term e, term a, term v, term tx))
        | SourcePatternTxOp (s, e, a, v, tx, op) -> Some (SourcePatternTxOp (s, term e, term a, term v, term tx, term op))
        | SourceRelationPattern (s, ts) -> Some (SourceRelationPattern (s, List.map term ts))
        | Missing (e, a) -> Some (Missing (term e, term a))
        | SourceMissing (s, e, a) -> Some (SourceMissing (s, term e, term a))
        | GetElse (e, a, d, out) -> Option.map (fun out -> GetElse (term e, term a, term d, out)) (var_name out)
        | SourceGetElse (s, e, a, d, out) -> Option.map (fun out -> SourceGetElse (s, term e, term a, term d, out)) (var_name out)
        | GetSome (e, attrs, a, out) ->
          Option.map (fun out -> GetSome (term e, List.map term attrs, a, out)) (var_name out)
        | SourceGetSome (s, e, attrs, a, out) ->
          Option.map (fun out -> SourceGetSome (s, term e, List.map term attrs, a, out)) (var_name out)
        | GetValue (m, k, out) -> Option.map (fun out -> GetValue (term m, term k, out)) (var_name out)
        | GetDefaultValue (m, k, d, out) -> Option.map (fun out -> GetDefaultValue (term m, term k, term d, out)) (var_name out)
        | CountValue (t, out) -> Option.map (fun out -> CountValue (term t, out)) (var_name out)
        | EmptyValue t -> Some (EmptyValue (term t))
        | NotEmptyValue t -> Some (NotEmptyValue (term t))
        | ContainsValue (c, k) -> Some (ContainsValue (term c, term k))
        | ValuePredicate (op, t) -> Some (ValuePredicate (op, term t))
        | NumericPredicate (op, t) -> Some (NumericPredicate (op, term t))
        | ComparisonPredicate (op, l, r) -> Some (ComparisonPredicate (op, term l, term r))
        | ComparisonPredicateN (op, ts) -> Some (ComparisonPredicateN (op, List.map term ts))
        | EqualityPredicate (op, ts) -> Some (EqualityPredicate (op, List.map term ts))
        | ArithmeticValue (op, ts, out) -> Option.map (fun out -> ArithmeticValue (op, List.map term ts, out)) (var_name out)
        | CompareValue (l, r, out) -> Option.map (fun out -> CompareValue (term l, term r, out)) (var_name out)
        | ExtremumValue (op, ts, out) -> Option.map (fun out -> ExtremumValue (op, List.map term ts, out)) (var_name out)
        | BooleanPredicate (op, t) -> Some (BooleanPredicate (op, term t))
        | BooleanNotPredicate t -> Some (BooleanNotPredicate (term t))
        | BooleanNotValue (t, out) -> Option.map (fun out -> BooleanNotValue (term t, out)) (var_name out)
        | IdentityValue (t, out) -> Option.map (fun out -> IdentityValue (term t, out)) (var_name out)
        | BooleanAndPredicate ts -> Some (BooleanAndPredicate (List.map term ts))
        | BooleanAndValue (ts, out) -> Option.map (fun out -> BooleanAndValue (List.map term ts, out)) (var_name out)
        | BooleanOrPredicate ts -> Some (BooleanOrPredicate (List.map term ts))
        | BooleanOrValue (ts, out) -> Option.map (fun out -> BooleanOrValue (List.map term ts, out)) (var_name out)
        | RandomValue _ as c -> Some c
        | RandomIntValue (b, out) -> Option.map (fun out -> RandomIntValue (term b, out)) (var_name out)
        | DifferPredicate ts -> Some (DifferPredicate (List.map term ts))
        | IdenticalPredicate (l, r) -> Some (IdenticalPredicate (term l, term r))
        | TypeValue (t, out) -> Option.map (fun out -> TypeValue (term t, out)) (var_name out)
        | MetaValue (t, out) -> Option.map (fun out -> MetaValue (term t, out)) (var_name out)
        | NameValue (t, out) -> Option.map (fun out -> NameValue (term t, out)) (var_name out)
        | NamespaceValue (t, out) -> Option.map (fun out -> NamespaceValue (term t, out)) (var_name out)
        | KeywordFromName (t, out) -> Option.map (fun out -> KeywordFromName (term t, out)) (var_name out)
        | KeywordFromNamespaceName (t, ns, out) -> Option.map (fun out -> KeywordFromNamespaceName (term t, term ns, out)) (var_name out)
        | StringIncludesValue (a, b) -> Some (StringIncludesValue (term a, term b))
        | StringStartsWithValue (a, b) -> Some (StringStartsWithValue (term a, term b))
        | StringEndsWithValue (a, b) -> Some (StringEndsWithValue (term a, term b))
        | StringLowerCaseValue (t, out) -> Option.map (fun out -> StringLowerCaseValue (term t, out)) (var_name out)
        | StringUpperCaseValue (t, out) -> Option.map (fun out -> StringUpperCaseValue (term t, out)) (var_name out)
        | StringCapitalizeValue (t, out) -> Option.map (fun out -> StringCapitalizeValue (term t, out)) (var_name out)
        | StringReverseValue (t, out) -> Option.map (fun out -> StringReverseValue (term t, out)) (var_name out)
        | StringTrimValue (t, out) -> Option.map (fun out -> StringTrimValue (term t, out)) (var_name out)
        | StringTrimLeftValue (t, out) -> Option.map (fun out -> StringTrimLeftValue (term t, out)) (var_name out)
        | StringTrimRightValue (t, out) -> Option.map (fun out -> StringTrimRightValue (term t, out)) (var_name out)
        | StringTrimNewlineValue (t, out) -> Option.map (fun out -> StringTrimNewlineValue (term t, out)) (var_name out)
        | StringIndexOfValue (a, b, out) -> Option.map (fun out -> StringIndexOfValue (term a, term b, out)) (var_name out)
        | StringLastIndexOfValue (a, b, out) -> Option.map (fun out -> StringLastIndexOfValue (term a, term b, out)) (var_name out)
        | StringSubstringValue (t, a, b, out) -> Option.map (fun out -> StringSubstringValue (term t, term a, b, out)) (var_name out)
        | StringBuildValue (ts, out) -> Option.map (fun out -> StringBuildValue (List.map term ts, out)) (var_name out)
        | PrintStringValue (ts, out) -> Option.map (fun out -> PrintStringValue (List.map term ts, out)) (var_name out)
        | PrintLineStringValue (ts, out) -> Option.map (fun out -> PrintLineStringValue (List.map term ts, out)) (var_name out)
        | PrStringValue (ts, out) -> Option.map (fun out -> PrStringValue (List.map term ts, out)) (var_name out)
        | PrnStringValue (ts, out) -> Option.map (fun out -> PrnStringValue (List.map term ts, out)) (var_name out)
        | StringJoinPlainValue (t, out) -> Option.map (fun out -> StringJoinPlainValue (term t, out)) (var_name out)
        | StringJoinValue (a, b, out) -> Option.map (fun out -> StringJoinValue (term a, term b, out)) (var_name out)
        | StringReplaceValue (a, b, c, out) -> Option.map (fun out -> StringReplaceValue (term a, term b, term c, out)) (var_name out)
        | StringReplaceFirstValue (a, b, c, out) -> Option.map (fun out -> StringReplaceFirstValue (term a, term b, term c, out)) (var_name out)
        | StringEscapeValue (a, b, out) -> Option.map (fun out -> StringEscapeValue (term a, term b, out)) (var_name out)
        | RePatternValue _ as c -> Some c
        | ReFindValue (a, b, out) -> Option.map (fun out -> ReFindValue (term a, term b, out)) (var_name out)
        | ReMatchesValue (a, b, out) -> Option.map (fun out -> ReMatchesValue (term a, term b, out)) (var_name out)
        | ReSeqValue (a, b, out) -> Option.map (fun out -> ReSeqValue (term a, term b, out)) (var_name out)
        | ReFindPredicate (a, b) -> Some (ReFindPredicate (term a, term b))
        | ReMatchesPredicate (a, b) -> Some (ReMatchesPredicate (term a, term b))
        | StringBlankValue t -> Some (StringBlankValue (term t))
        | StringSplitValue (a, b, out) -> Option.map (fun out -> StringSplitValue (term a, term b, out)) (var_name out)
        | StringSplitLimitValue (a, b, c, out) -> Option.map (fun out -> StringSplitLimitValue (term a, term b, term c, out)) (var_name out)
        | StringSplitLinesValue (t, out) -> Option.map (fun out -> StringSplitLinesValue (term t, out)) (var_name out)
        | (Ground _ | GroundCollection _ | GroundTuple _ | GroundRelation _) as c -> Some c
        | GroundTerm (t, out) -> Option.map (fun out -> GroundTerm (term t, out)) (var_name out)
        | GroundTermCollection (t, out) -> Option.map (fun out -> GroundTermCollection (term t, out)) (var_name out)
        | GroundTermTuple (t, outs) ->
          let rec sub_vars = function
            | [] -> Some []
            | n :: rest -> Option.bind (var_name n) (fun n -> Option.map (fun r -> n :: r) (sub_vars rest))
          in
          Option.map (fun outs -> GroundTermTuple (term t, outs)) (sub_vars outs)
        | GroundTermRelation (t, outs) ->
          let rec sub_vars = function
            | [] -> Some []
            | n :: rest -> Option.bind (var_name n) (fun n -> Option.map (fun r -> n :: r) (sub_vars rest))
          in
          Option.map (fun outs -> GroundTermRelation (term t, outs)) (sub_vars outs)
        | VectorValue (ts, out) -> Option.map (fun out -> VectorValue (List.map term ts, out)) (var_name out)
        | ListValue (ts, out) -> Option.map (fun out -> ListValue (List.map term ts, out)) (var_name out)
        | SetValue (ts, out) -> Option.map (fun out -> SetValue (List.map term ts, out)) (var_name out)
        | HashMapValue (ts, out) -> Option.map (fun out -> HashMapValue (List.map term ts, out)) (var_name out)
        | ArrayMapValue (ts, out) -> Option.map (fun out -> ArrayMapValue (List.map term ts, out)) (var_name out)
        | RangeEndValue (t, out) -> Option.map (fun out -> RangeEndValue (term t, out)) (var_name out)
        | RangeValue (a, b, out) -> Option.map (fun out -> RangeValue (term a, term b, out)) (var_name out)
        | RangeStepValue (a, b, c, out) -> Option.map (fun out -> RangeStepValue (term a, term b, term c, out)) (var_name out)
        | TupleFunction (ts, out) -> Option.map (fun out -> TupleFunction (List.map term ts, out)) (var_name out)
        | UntupleFunction (t, outs) ->
          let rec sub_vars = function
            | [] -> Some []
            | n :: rest -> Option.bind (var_name n) (fun n -> Option.map (fun r -> n :: r) (sub_vars rest))
          in
          Option.map (fun outs -> UntupleFunction (term t, outs)) (sub_vars outs)
        | Predicate (n, ts, f) -> Some (Predicate (n, List.map term ts, f))
        | Function (n, ts, outs, f) ->
          let rec sub_vars = function
            | [] -> Some []
            | n :: rest -> Option.bind (var_name n) (fun n -> Option.map (fun r -> n :: r) (sub_vars rest))
          in
          Option.map (fun outs -> Function (n, List.map term ts, outs, f)) (sub_vars outs)
        | DynamicPredicate (n, ts) -> Some (DynamicPredicate (n, List.map term ts))
        | DynamicFunction (n, ts, outs) ->
          let rec sub_vars = function
            | [] -> Some []
            | n :: rest -> Option.bind (var_name n) (fun n -> Option.map (fun r -> n :: r) (sub_vars rest))
          in
          Option.map (fun outs -> DynamicFunction (n, List.map term ts, outs)) (sub_vars outs)
        | DynamicFunctionCollection (n, ts, out) -> Option.map (fun out -> DynamicFunctionCollection (n, List.map term ts, out)) (var_name out)
        | DynamicFunctionRelation (n, ts, outs) ->
          let rec sub_vars = function
            | [] -> Some []
            | n :: rest -> Option.bind (var_name n) (fun n -> Option.map (fun r -> n :: r) (sub_vars rest))
          in
          Option.map (fun outs -> DynamicFunctionRelation (n, List.map term ts, outs)) (sub_vars outs)
        | SourceClause (s, c) -> Option.map (fun c -> SourceClause (s, c)) (one c)
        | Not cs -> Option.map (fun cs -> Not cs) (many cs)
        | SourceNot (s, cs) -> Option.map (fun cs -> SourceNot (s, cs)) (many cs)
        | NotJoin (vs, cs) ->
          Option.bind (sub_names vs) (fun vs -> Option.map (fun cs -> NotJoin (vs, cs)) (many cs))
        | SourceNotJoin (s, vs, cs) ->
          Option.bind (sub_names vs) (fun vs -> Option.map (fun cs -> SourceNotJoin (s, vs, cs)) (many cs))
        | Or brs -> Option.map (fun bs -> Or bs) (branches brs)
        | SourceOr (s, brs) -> Option.map (fun bs -> SourceOr (s, bs)) (branches brs)
        | OrJoin (vs, brs) ->
          Option.bind (sub_names vs) (fun vs -> Option.map (fun bs -> OrJoin (vs, bs)) (branches brs))
        | SourceOrJoin (s, vs, brs) ->
          Option.bind (sub_names vs) (fun vs -> Option.map (fun bs -> SourceOrJoin (s, vs, bs)) (branches brs))
        | OrJoinRequired (rvs, vs, brs) ->
          Option.bind (sub_names rvs)
            (fun rvs ->
              Option.bind (sub_names vs)
                (fun vs -> Option.map (fun bs -> OrJoinRequired (rvs, vs, bs)) (branches brs)))
        | SourceOrJoinRequired (s, rvs, vs, brs) ->
          Option.bind (sub_names rvs)
            (fun rvs ->
              Option.bind (sub_names vs)
                (fun vs -> Option.map (fun bs -> SourceOrJoinRequired (s, rvs, vs, bs)) (branches brs)))
        | (Rule _ | SourceRule _) as c -> Some c
      and many clauses =
        match clauses with
        | [] -> Some []
        | c :: rest -> Option.bind (one c) (fun c -> Option.map (fun r -> c :: r) (many rest))
      and branches bs =
        match bs with
        | [] -> Some []
        | b :: rest -> Option.bind (many b) (fun b -> Option.map (fun r -> b :: r) (branches rest))
      and sub_names names =
        match names with
        | [] -> Some []
        | n :: rest -> Option.bind (var_name n) (fun n -> Option.map (fun r -> n :: r) (sub_names rest))
      in
      one clause
    in
    let rec expand ~depth ~seen clauses =
      let rec go acc = function
        | [] -> Some (List.rev acc)
        | Rule (name, terms) :: rest ->
          (match expand_invocation ~depth ~seen name terms with
           | Some expansion -> go (List.rev_append expansion acc) rest
           | None -> go (Rule (name, terms) :: acc) rest)
        | (SourceRule _ as c) :: rest -> go (c :: acc) rest
        | clause :: rest -> go (clause :: acc) rest
      in
      go [] clauses
    and expand_invocation ~depth ~seen name terms =
      if depth > 8 || List.mem name seen then None
      else
        match Query.matching_rules rules name (List.length terms) with
        | [] -> None
        | candidates ->
          let expand_body rule =
            (* params -> invocation terms; body-local vars -> fresh names *)
            let env = List.combine rule.rule_params terms in
            let body_vars =
              List.concat_map Query.vars_of_clause rule.rule_body
              |> List.filter (fun v -> not (List.mem_assoc v env))
              |> List.sort_uniq compare
            in
            let env =
              env
              @ List.map
                  (fun var ->
                    incr fresh;
                    var, QVar (var ^ "#" ^ string_of_int !fresh))
                  body_vars
            in
            let rec sub = function
              | [] -> Some []
              | c :: rest ->
                Option.bind (subst_terms_in_clause env c)
                  (fun c -> Option.map (fun r -> c :: r) (sub rest))
            in
            match sub rule.rule_body with
            | None -> None
            | Some expanded -> expand ~depth:(depth + 1) ~seen:(name :: seen) expanded
          in
          match List.map expand_body candidates with
          | [] -> None
          | [ Some single ] -> Some single
          | bodies when List.for_all Option.is_some bodies ->
            Some [ Or (List.map Option.get bodies) ]
          | _ -> None
    in
    expand ~depth:0 ~seen:[] clauses

  let value_of_query_result = function
    | Result_value value -> Some value
    | Result_entity entity_id -> Some (Ref entity_id)
    | Result_attr attr -> Some (Keyword attr)
    | Result_db _ | Result_pull _ -> None

  (* collection inputs ([?var ...] args) map a var to the values it
     ranges over — a membership constraint, not a scalar binding *)
  let coll_input_bindings query inputs =
    let rec collect acc declarations args =
      match declarations, args with
      | [], _ -> Some (List.rev acc)
      | Input_source_decl _ :: rest, _ -> collect acc rest args
      | Input_rules_decl :: rest, Arg_rules _ :: args -> collect acc rest args
      | Input_collection_decl var :: rest, Arg_collection values :: args ->
        collect ((var, values) :: acc) rest args
      | (_ :: rest), (_ :: args) -> collect acc rest args
      | _ :: _, [] -> None
    in
    collect [] query.inputs inputs
  (* ground checks after ident resolution: a clause left with no
     variables is evaluated directly against the index *)
  let clause_bool db =
    (* patterns treat _-prefixed attrs literally, matching upstream; only
       missing? keeps reverse navigation (upstream supports it there) *)
    let attr_present e a =
      match datoms db Eavt ~e ~a () () with
      | Seq.Cons _ -> true
      | Seq.Nil -> false
    in
    let attr_present_missing e a =
      match reverse_base_attr a with
      | Some base ->
        primary_attr_datoms db Aevt base
        |> List.exists (fun (datom : datom) -> datom.v = Ref e)
      | None -> attr_present e a
    in
    let value_present e a v =
      match datoms db Eavt ~e ~a ~v () () with
      | Seq.Cons _ -> true
      | Seq.Nil -> false
    in
    let rec clause_bool = function
      | Pattern (QEntity e, QAttr a, QWildcard) -> Some (attr_present e a)
      | Pattern (QEntity e, QAttr a, QValue v) -> Some (value_present e a v)
      | Missing (QEntity e, QAttr a) -> Some (not (attr_present_missing e a))
      | Not clauses ->
        (match clauses_bool clauses with
         | Some b -> Some (not b)
         | None -> None)
      | Or branches ->
        let rec any acc = function
          | [] -> acc
          | branch :: rest ->
            (match clauses_bool branch with
             | Some true -> Some true
             | Some false -> any acc rest
             | None -> (match acc with Some true -> acc | _ -> None))
        in
        any (Some false) branches
      | _ -> None
    and clauses_bool clauses =
      List.fold_left
        (fun acc clause ->
          match acc, clause_bool clause with
          | Some acc', Some b -> Some (acc' && b)
          | Some false, _ -> Some false
          | _, None -> None
          | None, Some _ -> None)
        (Some true) clauses
    in
    clause_bool
  (* Rule bodies expanded inline bind a property entity var through
     [?x :db/ident K] — the property attr elsewhere is the keyword
     itself, so ?x only ever shows up in entity position (its own
     attribute clauses: tags, public?, valueType, ...). Resolve each
     such var to its (unique) entity: entity-position uses become
     QEntity e, the ident clause drops out, and any clause left
     without variables becomes a ground check evaluated here. A
     missing ident or a failed check means the join has no rows —
     the query result is empty. A var in attr/value position stays
     unresolved — the generic engine doesn't resolve entities there
     either. *)
  let resolve_ident_entity_vars db ?resolve clauses =
    let ident_attr = "db/ident" in
    let ident_const = function
      | QValue (Keyword k | String k | Symbol k) -> Some k
      | QVar var ->
        (match resolve with
         | Some resolve ->
           (match resolve var with
            | Some (Keyword k | String k | Symbol k) -> Some k
            | _ -> None)
         | None -> None)
      | _ -> None
    in
    (* every mention of var must sit at a substitutable position —
       entity or attr position of a pattern-ish clause (or/not wrappers
       recurse); join-var lists and value/output positions are not *)
    let term_has var = function QVar v -> v = var | _ -> false in
    let rec var_ok var clause =
      match clause with
      | Pattern (_, a, v) | SourcePattern (_, _, a, v) ->
        not (term_has var a) && not (term_has var v)
      | PatternTx (_, a, v, tx) | SourcePatternTx (_, _, a, v, tx) ->
        not (term_has var a) && not (term_has var v) && not (term_has var tx)
      | PatternTxOp (_, a, v, tx, op) | SourcePatternTxOp (_, _, a, v, tx, op) ->
        not (term_has var a) && not (term_has var v) && not (term_has var tx)
        && not (term_has var op)
      | Missing (_, a) | SourceMissing (_, _, a) -> not (term_has var a)
      | GetElse (_, a, default, output) | SourceGetElse (_, _, a, default, output) ->
        not (term_has var a) && not (term_has var default) && output <> var
      | Or branches | SourceOr (_, branches) ->
        List.for_all (List.for_all (var_ok var)) branches
      | OrJoin (vars, branches) | SourceOrJoin (_, vars, branches) ->
        not (List.mem var vars) && List.for_all (List.for_all (var_ok var)) branches
      | OrJoinRequired (required_vars, vars, branches)
      | SourceOrJoinRequired (_, required_vars, vars, branches) ->
        not (List.mem var required_vars || List.mem var vars)
        && List.for_all (List.for_all (var_ok var)) branches
      | Not cs | SourceNot (_, cs) -> List.for_all (var_ok var) cs
      | NotJoin (vars, cs) | SourceNotJoin (_, vars, cs) ->
        not (List.mem var vars) && List.for_all (var_ok var) cs
      | SourceClause (_, c) -> var_ok var c
      | c -> not (List.mem var (Query.vars_of_clause c))
    in
    let subst var eid clause =
      let sub_e = function QVar v when v = var -> QEntity eid | t -> t in
      let rec go = function
        | Pattern (e, a, v) -> Pattern (sub_e e, a, v)
        | PatternTx (e, a, v, tx) -> PatternTx (sub_e e, a, v, tx)
        | PatternTxOp (e, a, v, tx, op) -> PatternTxOp (sub_e e, a, v, tx, op)
        | SourcePattern (s, e, a, v) -> SourcePattern (s, sub_e e, a, v)
        | SourcePatternTx (s, e, a, v, tx) -> SourcePatternTx (s, sub_e e, a, v, tx)
        | SourcePatternTxOp (s, e, a, v, tx, op) -> SourcePatternTxOp (s, sub_e e, a, v, tx, op)
        | Missing (e, a) -> Missing (sub_e e, a)
        | SourceMissing (s, e, a) -> SourceMissing (s, sub_e e, a)
        | GetElse (e, a, d, out) -> GetElse (sub_e e, a, d, out)
        | SourceGetElse (s, e, a, d, out) -> SourceGetElse (s, sub_e e, a, d, out)
        | Or bs -> Or (List.map (List.map go) bs)
        | SourceOr (s, bs) -> SourceOr (s, List.map (List.map go) bs)
        | OrJoin (vars, bs) -> OrJoin (vars, List.map (List.map go) bs)
        | SourceOrJoin (s, vars, bs) -> SourceOrJoin (s, vars, List.map (List.map go) bs)
        | OrJoinRequired (req, vars, bs) -> OrJoinRequired (req, vars, List.map (List.map go) bs)
        | SourceOrJoinRequired (s, req, vars, bs) ->
          SourceOrJoinRequired (s, req, vars, List.map (List.map go) bs)
        | Not cs -> Not (List.map go cs)
        | SourceNot (s, cs) -> SourceNot (s, List.map go cs)
        | NotJoin (vars, cs) -> NotJoin (vars, List.map go cs)
        | SourceNotJoin (s, vars, cs) -> SourceNotJoin (s, vars, List.map go cs)
        | SourceClause (s, c) -> SourceClause (s, go c)
        | c -> c
      in
      go clause
    in
    (* drop ground clauses that check out, fail fast on false ones,
       keep unresolvable ones for the generic machinery *)
    let finish clauses =
      let rec go acc = function
        | [] -> `Ok (List.rev acc)
        | clause :: rest when Query.vars_of_clause clause = [] ->
          (match clause_bool db clause with
           | Some true -> go acc rest
           | Some false -> `Empty
           | None -> go (clause :: acc) rest)
        | clause :: rest -> go (clause :: acc) rest
      in
      go [] clauses
    in
    let rec resolve_all clauses =
      let candidate =
        List.find_map
          (function
            | Pattern (QVar var, QAttr attr, term)
              when attr = ident_attr -> Option.map (fun k -> var, k) (ident_const term)
            | _ -> None)
          clauses
      in
      match candidate with
      | None -> `Ok clauses
      | Some (var, ident) ->
        if
          List.exists
            (fun c -> List.mem var (Query.vars_of_clause c) && not (var_ok var c))
            clauses
        then `Ok clauses
        else
          (match entid db ident_attr (Keyword ident) with
           | None -> `Empty
           | Some eid ->
             let dropped = ref false in
             resolve_all
               (List.filter_map
                  (fun c ->
                    match c with
                    | Pattern (QVar v, QAttr attr, _)
                      when v = var && attr = ident_attr && not !dropped ->
                      dropped := true;
                      None
                    | _ -> Some (subst var eid c))
                  clauses))
    in
    match resolve_all clauses with
    | `Empty -> `Empty
    | `Ok clauses -> finish clauses
  (* Upstream evaluates clauses left to right and requires every var in
     a not/missing? clause to be bound by the clauses before it (or by
     :in inputs) — violating queries raise. Fast paths collect clauses
     out of order, so they must decline when this invariant does not
     hold and let the generic engine produce the same error. *)
  let clauses_respect_binding_order query clauses =
    let seeded () =
      let bound = Hashtbl.create 16 in
      List.iter
        (fun var -> Hashtbl.replace bound var ())
        (List.concat_map Query.vars_of_input query.inputs);
      bound
    in
    let rec walk bound = function
      | [] -> true
      | clause :: rest ->
        let vars = Query.vars_of_clause clause in
        (match clause with
         | Not _ | SourceNot (_, _) | NotJoin (_, _) | SourceNotJoin (_, _, _)
         | Missing _ | SourceMissing (_, _, _) ->
           List.for_all (fun var -> Hashtbl.mem bound var) vars && walk bound rest
         | Or branches | SourceOr (_, branches) ->
           let branch_vars =
             List.map
               (fun branch -> List.sort_uniq compare (List.concat_map Query.vars_of_clause branch))
               branches
           in
           (match branch_vars with
            | first :: rest' when List.for_all (fun bs -> bs = first) rest' ->
              (* upstream requires every or-branch to bind the same free
                 vars — check the rule even for hand-built queries *)
              List.for_all (fun branch -> walk (Hashtbl.copy bound) branch) branches
              && (List.iter (fun var -> Hashtbl.replace bound var ()) vars; walk bound rest)
            | _ -> false)
         | _ ->
           List.iter (fun var -> Hashtbl.replace bound var ()) vars;
           walk bound rest)
    in
    walk (seeded ()) clauses

  let rec simple_attr_entity_ids db ?resolve ?coll find_var query =
    match query.where, query.rules, query.with_vars with
    | patterns, rules, [] when rules <> [] ->
      (match expand_rule_clauses rules patterns with
       | Some expanded ->
         simple_attr_entity_ids db ?resolve ?coll find_var { query with where = expanded; rules = [] }
       | None -> None)
    | patterns, [], []
      when not (List.mem find_var (List.concat_map Query.vars_of_input query.inputs))
        && clauses_respect_binding_order query patterns ->
      (* Same relaxation as simple_attr_entity_collection: a value var used
         exactly once and not bound by an input is a wildcard for the purpose
         of constraining find_var's entity set. *)
      let input_vars = List.concat_map Query.vars_of_input query.inputs in
      (* An attr term that is input-bound to a concrete attr name behaves
         exactly like the literal QAttr — [?e ?a ?v] with ?a bound becomes
         a plain attr pattern. Unbound attr vars stay vars and the collect
         below falls through to the generic engine. *)
      let attr_term = function
        | QVar var ->
          (match resolve with
           | Some resolve ->
             (match resolve var with
              | Some (Keyword name | String name | Symbol name) -> QAttr name
              | _ -> QVar var)
           | None -> QVar var)
        | QValue (Keyword name | String name | Symbol name) -> QAttr name
        | term -> term
      in
      let patterns =
        List.map
          (function
            | Pattern (e, a, v) -> Pattern (e, attr_term a, v)
            | PatternTx (e, a, v, tx) -> PatternTx (e, attr_term a, v, tx)
            | PatternTxOp (e, a, v, tx, op) -> PatternTxOp (e, attr_term a, v, tx, op)
            | Missing (e, a) -> Missing (e, attr_term a)
            | GetElse (e, a, d, out) -> GetElse (e, attr_term a, d, out)
            | clause -> clause)
          patterns
      in
      (match resolve_ident_entity_vars db ?resolve patterns with
       | `Empty -> Some []
       | `Ok patterns ->
      let var_counts = Hashtbl.create 8 in
      List.iter
        (fun var ->
          Hashtbl.replace var_counts var (1 + Option.value ~default:0 (Hashtbl.find_opt var_counts var)))
        (List.concat_map Query.vars_of_clause patterns);
      let free_value_var var =
        var <> find_var
        && not (List.mem var input_vars)
        && Hashtbl.find_opt var_counts var = Some 1
      in
      (* A value var bound by one pattern on find_var and constrained only
         by comparison predicates ((>= ?v ?in) etc.) contributes the set of
         entities whose attr value lands in the merged range — the pattern
         and predicates are consumed into a `Range entry. *)
      let resolve_const = function
        | QValue value -> Some value
        | QVar var ->
          (match resolve with
           | Some resolve -> resolve var
           | None -> None)
        | _ -> None
      in
      let coll_resolve var =
        match coll with
        | Some coll ->
          Option.map
            (List.filter_map value_of_query_result)
            (List.assoc_opt var coll)
        | None -> None
      in
      let pred_bound = function
        | ComparisonPredicate (op, QVar var, other) | ComparisonPredicateN (op, [ QVar var; other ]) ->
          (match op, resolve_const other with
           | (GreaterThan | GreaterOrEqual | LessThan | LessOrEqual), Some bound ->
             Some (var, `Var (op, bound))
           | _ -> None)
        | ComparisonPredicate (op, other, QVar var) | ComparisonPredicateN (op, [ other; QVar var ]) ->
          (match op, resolve_const other with
           | GreaterThan, Some bound -> Some (var, `Var (LessThan, bound))
           | GreaterOrEqual, Some bound -> Some (var, `Var (LessOrEqual, bound))
           | LessThan, Some bound -> Some (var, `Var (GreaterThan, bound))
           | LessOrEqual, Some bound -> Some (var, `Var (GreaterOrEqual, bound))
           | _ -> None)
        | _ -> None
      in
      (* string/equality predicates on a value var: attributes the
         predicate to the var when the other side resolves to a
         constant — like pred_bound but for non-numeric clauses *)
      let str_pred_bound = function
        | StringIncludesValue (QVar var, other) ->
          (match resolve_const other with
           | Some (String s) -> Some (var, `Includes s)
           | _ -> None)
        | StringStartsWithValue (QVar var, other) ->
          (match resolve_const other with
           | Some (String s) -> Some (var, `Starts s)
           | _ -> None)
        | StringEndsWithValue (QVar var, other) ->
          (match resolve_const other with
           | Some (String s) -> Some (var, `Ends s)
           | _ -> None)
        | EqualityPredicate (pred, terms) ->
          (match pred, terms with
           | EqualValues, [ QVar var; other ] | EqualValues, [ other; QVar var ] ->
             (match resolve_const other with
              | Some value -> Some (var, `Eq value)
              | None -> None)
           | NotEqualValues, [ QVar var; other ] | NotEqualValues, [ other; QVar var ] ->
             (match resolve_const other with
              | Some value -> Some (var, `Neq value)
              | None -> None)
           | _ -> None)
        | _ -> None
      in
      (* Range/cross-ref analysis is scoped to the clause list being
         collected — try_ref_target re-enters on a partition, and a var
         whose pattern and predicates split across partitions simply
         stays generic. *)
      let rec collect_patterns_for ~seen for_var clauses =
        let range_preds = Hashtbl.create 8 in
        List.iter
          (fun clause ->
            match pred_bound clause with
            | Some (var, bound) ->
              Hashtbl.replace range_preds var
                (bound :: Option.value ~default:[] (Hashtbl.find_opt range_preds var))
            | None -> ())
          clauses;
        (* eligible: v's occurrences = 1 value-position pattern on find_var +
           only the collected predicates *)
        let range_entry_of var =
          let preds = Option.value ~default:[] (Hashtbl.find_opt range_preds var) in
          if Hashtbl.find_opt var_counts var <> Some (List.length preds + 1)
            || var = for_var || List.mem var input_vars then
            None
          else
            let attr =
              List.find_map
                (function
                  | Pattern (QVar entity_var, QAttr attr, QVar value_var)
                    when entity_var = for_var && value_var = var -> Some attr
                  | _ -> None)
                clauses
            in
            match attr with
            | None -> None
            | Some attr ->
              (* merge bounds: lower bounds take the max value (ties pick
                 strict), upper bounds the min *)
              let tighten keep_max (v, s) = function
                | None -> Some (v, s)
                | Some (bv, bs) ->
                  let c = compare_value v bv in
                  if (keep_max && c > 0) || ((not keep_max) && c < 0) then Some (v, s)
                  else if c = 0 then Some (v, s || bs)
                  else Some (bv, bs)
              in
              let lo, hi =
                List.fold_left
                  (fun (lo, hi) bound ->
                    match bound with
                    | `Var ((GreaterThan | GreaterOrEqual) as op, bound) ->
                      tighten true (bound, op = GreaterThan) lo, hi
                    | `Var ((LessThan | LessOrEqual) as op, bound) ->
                      lo, tighten false (bound, op = LessThan) hi
                    | _ -> lo, hi)
                  (None, None)
                  preds
              in
              Some (`Range (attr, lo, hi))
        in
        let range_vars =
          Hashtbl.fold (fun var _ acc -> var :: acc) range_preds []
          |> List.filter_map (fun var -> Option.map (fun entry -> var, entry) (range_entry_of var))
        in
        let range_var_entry var = List.assoc_opt var range_vars in
        let str_preds = Hashtbl.create 8 in
        List.iter
          (fun clause ->
            match str_pred_bound clause with
            | Some (var, bound) ->
              Hashtbl.replace str_preds var
                (bound :: Option.value ~default:[] (Hashtbl.find_opt str_preds var))
            | None -> ())
          clauses;
        let str_entry_of var =
          let preds = Option.value ~default:[] (Hashtbl.find_opt str_preds var) in
          if Hashtbl.find_opt var_counts var <> Some (List.length preds + 1)
            || var = for_var || List.mem var input_vars
            || Hashtbl.mem range_preds var then
            None
          else
            List.find_map
              (function
                | Pattern (QVar entity_var, QAttr attr, QVar value_var)
                  when entity_var = for_var && value_var = var ->
                  Some (`Str (attr, preds))
                | _ -> None)
              clauses
        in
        let str_vars =
          Hashtbl.fold (fun var _ acc -> var :: acc) str_preds []
          |> List.filter_map (fun var -> Option.map (fun entry -> var, entry) (str_entry_of var))
        in
        let str_var_entry var = List.assoc_opt var str_vars in
        (* contains? predicates on a value var: [(contains? ?c ?v)] where
           ?v is bound by one [for_var :attr ?v] pattern — following
           value_contains exactly: Set/Map → member/key membership,
           List/Vector/Tuple → Int64 index range, scalars → nothing.
           The container resolves from a scalar input or from each
           collection-input element. A contains? appearing before the
           binding pattern drops every row upstream — an empty set. *)
        let contains_preds = Hashtbl.create 8 in
        List.iter
          (fun clause ->
            match clause with
            | ContainsValue (QVar cvar, QVar v)
              when v <> for_var && not (List.mem v input_vars) ->
              Hashtbl.replace contains_preds v
                ((cvar, clause) :: Option.value ~default:[] (Hashtbl.find_opt contains_preds v))
            | _ -> ())
          clauses;
        let contains_entry_of var =
          let preds = Option.value ~default:[] (Hashtbl.find_opt contains_preds var) in
          if preds = [] || var = for_var || List.mem var input_vars
            || Hashtbl.mem range_preds var || Hashtbl.mem str_preds var then
            None
          else
            (* allowed values per contains? clause — the intersection
               of all of them; a contains? before the binding drops
               every row (matches upstream left-to-right eval) *)
            let allowed_of cvar clause bind_idx =
              let before =
                match List.find_index (fun c -> c == clause) clauses with
                | Some this_idx -> bind_idx < this_idx
                | _ -> false
              in
              if not before then Some []
              else
                let one = function
                  | List vs | Vector vs ->
                    Some (List.init (List.length vs) (fun i -> Int64 (Int64.of_int i)))
                  | Tuple vs ->
                    (* value option elements; the index range only needs
                       the length *)
                    Some (List.init (List.length vs) (fun i -> Int64 (Int64.of_int i)))
                  | Set vs -> Some vs
                  | Map entries -> Some (List.map fst entries)
                  | _ -> Some []
                in
                (match resolve_const (QVar cvar), coll_resolve cvar with
                 | Some value, _ -> one value
                 | None, Some elements ->
                   (try Some (List.concat_map (fun e -> Option.get (one e)) elements)
                    with _ -> None)
                 | None, None -> None)
            in
            let binding_pattern_idx =
              List.find_index
                (function
                  | Pattern (QVar e, QAttr _, QVar vv) -> e = for_var && vv = var
                  | _ -> false)
                clauses
            in
            (match binding_pattern_idx with
             | Some pat_idx ->
               (match
                  List.find_map
                    (function
                      | Pattern (QVar e, QAttr a, QVar vv) when e = for_var && vv = var -> Some a
                      | _ -> None)
                    clauses
                with
                | Some attr
                  when Hashtbl.find_opt var_counts var = Some (List.length preds + 1) ->
                  (match List.map (fun (cvar, clause) -> allowed_of cvar clause pat_idx) preds with
                   | alloweds when List.for_all Option.is_some alloweds ->
                     let allowed =
                       match List.filter_map (fun x -> x) alloweds with
                       | first :: rest ->
                         List.fold_left
                           (fun acc other ->
                             List.filter (fun v -> List.exists (fun w -> compare_value v w = 0) other) acc)
                           first rest
                       | [] -> []
                     in
                     Some (`InColl (attr, allowed))
                   | _ -> None)
                | _ -> None)
             | None ->
               (* no top-level binding: an or whose every branch is a
                  single [for_var :attr var] pattern binds var too —
                  each branch becomes a membership entry *)
               (match
                  List.find_index
                    (function
                      | Or branches ->
                        List.for_all
                          (function
                            | [ Pattern (QVar e, QAttr _, QVar vv) ] -> e = for_var && vv = var
                            | _ -> false)
                          branches
                      | _ -> false)
                    clauses
                with
                | None -> None
                | Some or_idx ->
                  let or_branches =
                    List.find_map
                      (function
                        | Or branches
                          when List.for_all
                                 (function
                                   | [ Pattern (QVar e, QAttr _, QVar vv) ] -> e = for_var && vv = var
                                   | _ -> false)
                                 branches ->
                          Some
                            (List.map
                               (function
                                 | [ Pattern (_, QAttr a, _) ] -> a
                                 | _ -> assert false)
                               branches)
                        | _ -> None)
                      clauses
                  in
                  (match or_branches with
                   | Some attrs ->
                     (* vars_of_clause dedupes within a clause: var
                        shows once for the or itself however many
                        branches bind it *)
                     if Hashtbl.find_opt var_counts var = Some (List.length preds + 1) then
                     (match List.map (fun (cvar, clause) -> allowed_of cvar clause or_idx) preds with
                      | alloweds when List.for_all Option.is_some alloweds ->
                        let allowed =
                          match List.filter_map (fun x -> x) alloweds with
                          | first :: rest ->
                            List.fold_left
                              (fun acc other ->
                                List.filter (fun v -> List.exists (fun w -> compare_value v w = 0) other) acc)
                              first rest
                          | [] -> []
                        in
                        Some (`Or (List.map (fun a -> [ `InColl (a, allowed) ]) attrs))
                      | _ -> None)
                     else None
                   | _ -> None)))
        in
        let contains_vars =
          Hashtbl.fold (fun var _ acc -> var :: acc) contains_preds []
          |> List.filter_map (fun var -> Option.map (fun entry -> var, entry) (contains_entry_of var))
        in
        let contains_var_entry var = List.assoc_opt var contains_vars in
        (* cross-ref edges: [?e :ref ?v] where every other clause
           mentioning v constrains v in entity position — v's entity set
           comes from a recursive collect (depth-bounded by [seen]), and
           the edge becomes a value-membership filter on the ref attr *)
        let cross_entry_of clause =
          match clause with
          | Pattern (QVar e, QAttr a, QVar v)
            when e = for_var && v <> for_var && is_ref_attr db a
              && not (List.mem v input_vars) && not (List.mem v seen)
              && not (Hashtbl.mem range_preds v) && not (Hashtbl.mem str_preds v) ->
            let mentions v' clause' = List.mem v' (Query.vars_of_clause clause') in
            (* v's constraint component: the transitive closure over
               shared vars — a clause can bind a var that only shows up
               inside v's or-branches (contains? on the or's value var),
               so pull every clause sharing a var with what we already
               have until fixpoint *)
            let seed = List.filter (fun c -> c != clause && mentions v c) clauses in
            let rec closure acc =
              let vars = List.concat_map Query.vars_of_clause acc in
              let more =
                List.filter
                  (fun c ->
                    c != clause
                    && not (List.exists (fun c' -> c' == c) acc)
                    && List.exists (fun x -> List.mem x vars) (Query.vars_of_clause c))
                  clauses
              in
              if more = [] then acc else closure (acc @ more)
            in
            let v_clauses = closure seed in
            (* the component is consumable iff every clause in it falls
               to the recursive collect — a clause on an unrelated var
               simply fails there. v itself must not be projected: the
               `ValueIn entry only filters, it cannot produce v's
               values per row *)
            if v_clauses <> []
              && not
                   (List.mem v
                      (List.concat_map Query.vars_of_find_spec query.find)) then
              (match collect_patterns_for ~seen:(for_var :: seen) v v_clauses with
               | Some v_entries -> Some (v, `ValueIn (a, v_entries), v_clauses)
               | None -> None)
            else None
          | _ -> None
        in
        let cross_results = List.filter_map cross_entry_of clauses in
        let cross_entries = List.map (fun (v, entry, _) -> v, entry) cross_results in
        let cross_consumed = List.concat_map (fun (_, _, cs) -> cs) cross_results in
        let cross_var_entry var = List.assoc_opt var cross_entries in
        let rec collect acc = function
          | [] -> Some (List.rev_append acc (List.map snd range_vars @ List.map snd str_vars @ List.map snd contains_vars @ List.map snd cross_entries))
        | Pattern (QVar entity_var, QAttr attr, QWildcard) :: rest when for_var = entity_var ->
          collect (`Attr attr :: acc) rest
        | Pattern (QVar entity_var, QAttr attr, QValue value) :: rest when for_var = entity_var ->
          collect (`Value (attr, value) :: acc) rest
        | Pattern (QVar entity_var, QAttr attr, QVar value_var) :: rest
          when for_var = entity_var && free_value_var value_var ->
          collect (`Attr attr :: acc) rest
        | Pattern (QVar entity_var, QAttr attr, QVar value_var) :: rest
          when for_var = entity_var
            && Option.is_some (resolve_const (QVar value_var))
            && not (Hashtbl.mem range_preds value_var) ->
          (* input-bound value var: a point lookup, same as a literal.
             A bound var that also carries comparison predicates stays
             generic — the predicates check the bound value globally,
             not the attr range. *)
          (match resolve_const (QVar value_var) with
           | Some value -> collect (`Value (attr, value) :: acc) rest
           | None -> collect acc rest)
        | Pattern (QVar entity_var, QAttr _, QVar value_var) :: rest
          when for_var = entity_var
            && (Option.is_some (range_var_entry value_var)
                || Option.is_some (str_var_entry value_var)
                || Option.is_some (contains_var_entry value_var)
                || Option.is_some (cross_var_entry value_var)) ->
          (* pattern consumed into a `Range/`Str/`ValueIn entry *)
          collect acc rest
        | Pattern (QVar entity_var, QAttr attr, QVar value_var) :: rest
          when for_var = entity_var && Option.is_some (coll_resolve value_var) ->
          (* a collection-bound value var is a membership constraint on
             the attr's values *)
          collect (`InColl (attr, Option.get (coll_resolve value_var)) :: acc) rest
        | Not [ Pattern (QVar entity_var, QAttr attr, QWildcard) ] :: rest when for_var = entity_var ->
          collect (`Neg attr :: acc) rest
        | Not [ Pattern (QVar entity_var, QAttr attr, QVar value_var) ] :: rest
          when for_var = entity_var && free_value_var value_var ->
          collect (`Neg attr :: acc) rest
        | Not [ Pattern (QVar entity_var, QAttr attr, QValue value) ] :: rest when for_var = entity_var ->
          collect (`NegValue (attr, value) :: acc) rest
        | Missing (QVar entity_var, QAttr attr) :: rest when for_var = entity_var ->
          collect (`NegMissing attr :: acc) rest
        | (GetElse (QVar e, _, _, out) | SourceGetElse ("$", QVar e, _, _, out)) :: rest
          when e = for_var && out <> for_var && not (List.mem out input_vars)
            && Hashtbl.find_opt var_counts out = Some 1 ->
          (* a get-else whose output var is used once is a free
             projection — it reads for_var but adds no constraint on
             the entity set *)
          collect acc rest
        | SourceMissing ("$", QVar entity_var, QAttr attr) :: rest when for_var = entity_var ->
          collect (`NegMissing attr :: acc) rest
        | clause :: rest
          when (match pred_bound clause with
                | Some (var, _) -> Option.is_some (range_var_entry var)
                | None ->
                  (match str_pred_bound clause with
                   | Some (var, _) -> Option.is_some (str_var_entry var)
                   | None ->
                     (match clause with
                      | ContainsValue (_, QVar v) -> Option.is_some (contains_var_entry v)
                      | _ -> false))) ->
          (* comparison/string predicate consumed into a `Range/`Str
             entry *)
          collect acc rest
        | clause :: rest
          when List.exists (fun c -> c == clause) cross_consumed ->
          (* pulled into a cross-ref component — already folded into
             the `ValueIn entry *)
          collect acc rest
        | Or branches :: rest ->
          (* An or-clause over find_var contributes the union of its
             branches' entity sets. A value var inside the or is safe
             iff it appears nowhere outside this or — measured as its
             global occurrence count equal to its or-internal count
             (vars_of_clause recurses into or branches, so the global
             count includes these). *)
          let or_var_counts = Hashtbl.create 8 in
          List.iter
            (fun var ->
              Hashtbl.replace or_var_counts var (1 + Option.value ~default:0 (Hashtbl.find_opt or_var_counts var)))
            (List.concat_map (List.concat_map Query.vars_of_clause) branches);
          let or_local var =
            var <> find_var
            && not (List.mem var input_vars)
            && Hashtbl.find_opt var_counts var = Hashtbl.find_opt or_var_counts var
          in
          (* branch-local ground eval: ident resolution can leave
             var-free clauses inside a branch (e.g. [?pe :block/tags
             :Property] with ?pe substituted). A var-free clause
             evaluating to false kills its branch; a branch reduced
             to all-true clauses constrains nothing, so the whole or
             is always satisfied and contributes no entity filter. *)
          let rec collect_branch acc = function
            | [] -> if acc = [] then `Unconstrained else `Entries (List.rev acc)
            | clause :: rest when Query.vars_of_clause clause = [] ->
              (match clause_bool db clause with
               | Some true -> collect_branch acc rest
               | Some false -> `Dead
               | None -> `Fail)
            | Pattern (QVar e, QAttr a, QWildcard) :: rest when e = for_var -> collect_branch (`Attr a :: acc) rest
            | Pattern (QVar e, QAttr a, QValue v) :: rest when e = for_var ->
              collect_branch (`Value (a, v) :: acc) rest
            | Pattern (QVar e, QAttr a, QVar v) :: rest when e = for_var && or_local v ->
              collect_branch (`Attr a :: acc) rest
            | Missing (QVar e, QAttr a) :: rest when e = for_var -> collect_branch (`NegMissing a :: acc) rest
            | _ -> `Fail
          in
          let rec collect_branches acc = function
            | [] -> `Ok (List.rev acc)
            | branch :: rest ->
              (match collect_branch [] branch with
               | `Entries entries -> collect_branches (entries :: acc) rest
               | `Dead -> collect_branches acc rest
               | `Unconstrained -> `Unconstrained
               | `Fail -> `Fail)
          in
          (match collect_branches [] branches with
           | `Ok branch_entries -> collect (`Or branch_entries :: acc) rest
           | `Unconstrained -> collect acc rest
           | `Fail ->
             (* every branch a single [for_var :attr vv] where vv is
                otherwise bound only by contains? — contains_entry_of
                already folded it into an `Or of `InColl branches *)
             let shared_var =
               match branches with
               | [ Pattern (QVar e, QAttr _, QVar vv) ] :: _ when e = for_var ->
                 if
                   List.for_all
                     (function
                       | [ Pattern (QVar e', QAttr _, QVar vv') ] -> e' = for_var && vv' = vv
                       | _ -> false)
                     branches
                 then Some vv
                 else None
               | _ -> None
             in
             (match Option.bind shared_var contains_var_entry with
              | Some entry -> collect (entry :: acc) rest
              | None -> None))
        | _ -> None
        in
        collect [] clauses
      in
      let rec union_sorted acc left right =
        match left, right with
        | [], r -> List.rev_append acc r
        | l, [] -> List.rev_append acc l
        | l :: ls, r :: rs ->
          if l = r then union_sorted (l :: acc) ls rs
          else if l < r then union_sorted (l :: acc) ls right
          else union_sorted (r :: acc) left rs
      in
      let entity_ids_for_pattern = function
        | `Attr attr -> entity_ids_with_attr db attr
        | `Value (attr, value) -> exact_attr_value_entity_ids db attr value
        | `Neg attr -> entity_ids_with_attr db attr
        | `NegMissing attr -> entity_ids_with_missing_attr db attr
        | `NegValue (attr, value) -> exact_attr_value_entity_ids db attr value
        | `Range (attr, lo, hi) ->
          let keep (datom : datom) =
            (match lo with
             | None -> true
             | Some (bound, strict) ->
               let c = compare_value datom.v bound in
               if strict then c > 0 else c >= 0)
            && (match hi with
                | None -> true
                | Some (bound, strict) ->
                  let c = compare_value datom.v bound in
                  if strict then c < 0 else c <= 0)
          in
          primary_attr_datoms db Aevt attr
          |> List.filter keep
          |> List.map (fun (datom : datom) -> datom.e)
          |> List.sort_uniq compare
        | `Str (attr, constraints) ->
          let keep (datom : datom) =
            List.for_all
              (function
                | `Eq value -> compare_value datom.v value = 0
                | `Neq value -> compare_value datom.v value <> 0
                | `Includes needle ->
                  (match datom.v with String s -> Built_ins.string_includes s needle | _ -> false)
                | `Starts prefix ->
                  (match datom.v with String s -> Built_ins.string_starts_with s prefix | _ -> false)
                | `Ends suffix ->
                  (match datom.v with String s -> Built_ins.string_ends_with s suffix | _ -> false))
              constraints
          in
          primary_attr_datoms db Aevt attr
          |> List.filter keep
          |> List.map (fun (datom : datom) -> datom.e)
          |> List.sort_uniq compare
        | `InColl (attr, values) ->
          (* attr membership against a bound collection *)
          let set = Query_api_impl.Query_value_table.create (List.length values) in
          List.iter (fun value -> Query_api_impl.Query_value_table.replace set value ()) values;
          primary_attr_datoms db Aevt attr
          |> List.filter_map (fun (datom : datom) ->
               if Query_api_impl.Query_value_table.mem set datom.v then Some datom.e else None)
          |> List.sort_uniq compare
        | `EntitySet ids -> List.sort_uniq compare ids
        | `Or _ | `ValueIn _ -> assert false (* handled below *)
      in
      let rec subtract_sorted acc left right =
        match left, right with
        | [], _ | _, [] -> List.rev_append acc left
        | l :: ls, r :: rs ->
          if l = r then subtract_sorted acc ls rs
          else if l < r then subtract_sorted (l :: acc) ls right
          else subtract_sorted acc left rs
      in
      let rec entity_ids_for_entry = function
        | `Or branch_entries ->
          (* each branch is a small intersection; the or is their union *)
          Some
            (List.fold_left
               (fun union entries ->
                 match entries with
                 | [] -> union
                 | first :: rest ->
                   let branch_ids = List.fold_left (fun ids e -> intersect_sorted_entity_ids ids (entity_ids_for_pattern e)) (entity_ids_for_pattern first) rest in
                   union_sorted [] union branch_ids)
               []
               branch_entries)
        | `Neg _ | `NegMissing _ | `NegValue _ -> None
        | `ValueIn (attr, v_entries) ->
          (* upstream binds v through the edge then filters it — the
             inner candidate universe is the entities referenced by
             this attr, which also covers entries that are pure Neg
             (an unseeded collect would wrongly yield the empty set) *)
          let edge_datoms = primary_attr_datoms db Aevt attr in
          let targets =
            List.filter_map
              (fun (datom : datom) -> match datom.v with Ref id -> Some id | _ -> None)
              edge_datoms
            |> List.sort_uniq compare
          in
          (match eval_collected ~seed:targets v_entries with
           | Some ids ->
             let set = Hashtbl.create (List.length ids) in
             List.iter (fun id -> Hashtbl.replace set id ()) ids;
             Some
               (edge_datoms
                |> List.filter_map (fun (datom : datom) ->
                     match datom.v with
                     | Ref id when Hashtbl.mem set id -> Some datom.e
                     | _ -> None)
                |> List.sort_uniq compare)
           | None -> Some [])
        | entry -> Some (entity_ids_for_pattern entry)
      and eval_collected ?seed entries =
        let positives = List.filter_map entity_ids_for_entry entries in
        let base =
          match seed, positives with
          | Some ids, pos -> Some (List.fold_left intersect_sorted_entity_ids ids pos)
          | None, first :: rest -> Some (List.fold_left intersect_sorted_entity_ids first rest)
          | None, [] -> None
        in
        Option.map
          (fun base ->
            let direct_eavt_ok = db.duplicate_datoms = [] && Option.is_none db.filter_pred in
            let ea_cmp left right =
              let c = Int.compare left.e right.e in
              if c <> 0 then c else Util.compare_attr left.a right.a
            in
            let a_cmp left right = Util.compare_attr left.a right.a in
            let neg_entries =
              List.filter
                (function `Neg _ | `NegMissing _ | `NegValue _ -> true | _ -> false)
                entries
            in
            List.fold_left
              (fun entity_ids neg_entry ->
                if entity_ids = [] then []
                else
                  let count = List.length entity_ids in
                  match neg_entry with
                  | `NegValue (attr, raw_value)
                    when direct_eavt_ok && not (is_reverse_ref attr) ->
                    (match resolve_query_value_for_attr db attr raw_value with
                     | None -> entity_ids
                     | Some target_val ->
                       if count >= 256 && db.max_datom_e <= 50_000 then (
                         let max_e = db.max_datom_e in
                         let keep = Bytes.make (max_e + 1) '\000' in
                         List.iter
                           (fun eid ->
                             if eid >= 0 && eid <= max_e then Bytes.unsafe_set keep eid '\001')
                           entity_ids;
                         let b = datom ~e:0 ~a:attr ~v:Nil () in
                         PSet.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                           (fun d ->
                             let eid = d.e in
                             if eid >= 0 && eid <= max_e
                                && Bytes.unsafe_get keep eid = '\001'
                                && value_equal d.v target_val
                             then
                               Bytes.unsafe_set keep eid '\000')
                           db.aevt_index;
                         List.filter
                           (fun eid ->
                             eid >= 0 && eid <= max_e && Bytes.unsafe_get keep eid = '\001')
                           entity_ids)
                       else if count * 4 <= PSet.count db.eavt_index then
                         List.filter
                           (fun eid ->
                             let matched = ref false in
                             let b = datom ~e:eid ~a:attr ~v:Nil () in
                             PSet.iter_range ~from_:b ~to_:b ~cmp:ea_cmp
                               (fun d ->
                                 if (not !matched) && value_equal d.v target_val then matched := true)
                               db.eavt_index;
                             not !matched)
                           entity_ids
                       else
                         subtract_sorted [] entity_ids (entity_ids_for_pattern neg_entry))
                  | `Neg attr
                    when direct_eavt_ok && not (is_reverse_ref attr) ->
                    if count >= 256 && db.max_datom_e <= 50_000 then (
                      let max_e = db.max_datom_e in
                      let keep = Bytes.make (max_e + 1) '\000' in
                      List.iter
                        (fun eid ->
                          if eid >= 0 && eid <= max_e then Bytes.unsafe_set keep eid '\001')
                        entity_ids;
                      let b = datom ~e:0 ~a:attr ~v:Nil () in
                      PSet.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                        (fun d ->
                          let eid = d.e in
                          if eid >= 0 && eid <= max_e then Bytes.unsafe_set keep eid '\000')
                        db.aevt_index;
                      List.filter
                        (fun eid ->
                          eid >= 0 && eid <= max_e && Bytes.unsafe_get keep eid = '\001')
                        entity_ids)
                    else if count * 4 <= PSet.count db.eavt_index then
                      List.filter
                        (fun eid ->
                          let matched = ref false in
                          let b = datom ~e:eid ~a:attr ~v:Nil () in
                          PSet.iter_range ~from_:b ~to_:b ~cmp:ea_cmp
                            (fun _ -> matched := true)
                            db.eavt_index;
                          not !matched)
                        entity_ids
                    else
                      subtract_sorted [] entity_ids (entity_ids_for_pattern neg_entry)
                  | _ ->
                    subtract_sorted [] entity_ids (entity_ids_for_pattern neg_entry))
              base
              neg_entries)
          base
      in
      (* [?s :a1] [?s :ref ?p] — find_var reached through ref edges from
         one shared source var: src entity-set via the same collectors,
         then per-entity ref-value union, then target-side entries. *)
      let try_ref_target () =
        let edge_of = function
          | Pattern (QVar src, QAttr edge_attr, QVar v)
            when v = find_var && src <> find_var && is_ref_attr db edge_attr ->
            Some (src, edge_attr)
          | _ -> None
        in
        let edges = List.filter_map edge_of patterns in
        match edges with
        | [] -> None
        | (src_var, _) :: _ ->
          if List.exists (fun (s, _) -> s <> src_var) edges || List.mem src_var input_vars then
            None
          else
            let is_edge clause = Option.is_some (edge_of clause) in
            let non_edges = List.filter (fun clause -> not (is_edge clause)) patterns in
            let src_clauses, target_clauses =
              List.partition
                (fun clause -> match clause with Pattern (QVar e, _, _) -> e = src_var | _ -> false)
                non_edges
            in
            let src_var_counts = Hashtbl.create 8 in
            List.iter
              (fun var ->
                Hashtbl.replace src_var_counts var
                  (1 + Option.value ~default:0 (Hashtbl.find_opt src_var_counts var)))
              (List.concat_map Query.vars_of_clause src_clauses);
            let src_local var =
              var <> find_var
              && var <> src_var
              && not (List.mem var input_vars)
              && Hashtbl.find_opt var_counts var = Hashtbl.find_opt src_var_counts var
            in
            let rec collect_src acc = function
              | [] -> Some (List.rev acc)
              | Pattern (QVar e, QAttr a, QWildcard) :: rest when e = src_var ->
                collect_src (`Attr a :: acc) rest
              | Pattern (QVar e, QAttr a, QValue v) :: rest when e = src_var ->
                collect_src (`Value (a, v) :: acc) rest
              | Pattern (QVar e, QAttr a, QVar v) :: rest when e = src_var && src_local v ->
                collect_src (`Attr a :: acc) rest
              | Not [ Pattern (QVar e, QAttr a, QWildcard) ] :: rest when e = src_var ->
                collect_src (`Neg a :: acc) rest
              | Not [ Pattern (QVar e, QAttr a, QValue v) ] :: rest when e = src_var ->
                collect_src (`NegValue (a, v) :: acc) rest
              | Missing (QVar e, QAttr a) :: rest | SourceMissing ("$", QVar e, QAttr a) :: rest
                when e = src_var ->
                collect_src (`Neg a :: acc) rest
              | _ -> None
            in
            (match collect_src [] src_clauses, collect_patterns_for ~seen:[] find_var target_clauses with
             | Some src_entries, Some target_entries ->
               (match eval_collected src_entries with
                | Some src_ids ->
                  let edge_attrs = List.map snd edges in
                  (* per-src ref_value lookups are an accessor call
                     each — build src->targets maps in one attr pass
                     per edge instead; a src contributes targets only
                     where every edge attr reaches something *)
                  let src_set = Hashtbl.create (List.length src_ids) in
                  List.iter (fun id -> Hashtbl.replace src_set id ()) src_ids;
                  let per_attr =
                    List.map
                      (fun attr ->
                        let m = Hashtbl.create 256 in
                        List.iter
                          (fun (datom : datom) ->
                            match datom.v with
                            | Ref id when Hashtbl.mem src_set datom.e ->
                              Hashtbl.replace m datom.e
                                (id :: Option.value ~default:[] (Hashtbl.find_opt m datom.e))
                            | _ -> ())
                          (primary_attr_datoms db Aevt attr);
                        m)
                      edge_attrs
                  in
                  let seed =
                    List.fold_left
                      (fun union entity_id ->
                        let target_lists =
                          List.filter_map (fun m -> Hashtbl.find_opt m entity_id) per_attr
                        in
                        match target_lists with
                        | first :: rest when List.length target_lists = List.length edge_attrs ->
                          let ids =
                            List.fold_left intersect_sorted_entity_ids
                              (List.sort_uniq compare first)
                              (List.map (List.sort_uniq compare) rest)
                          in
                          union_sorted [] union ids
                        | _ -> union)
                      []
                      src_ids
                  in
                  eval_collected ~seed target_entries
                | None -> None)
             | _ -> None)
      in
      (match collect_patterns_for ~seen:[] find_var patterns with
       | Some entries -> eval_collected entries
       | None -> try_ref_target ()))
    | _ -> None

  (* find_var projects the values of one [entity_var :attr find_var]
     pattern — the entity set comes from the matcher, one aevt pass over
     the attr emits distinct out values. A get-else clause also binds
     find_var: one scalar per entity (attr value or the default).
     Used by the value-var finds (?v, [?v ...], ?v .) that have no
     entity column. *)
  let value_var_projection db ?resolve ?coll find_var query =
    (* a default term usable as a per-row constant *)
    let const_value = function
      | QValue value -> Some value
      | QAttr attr -> Some (Keyword attr)
      | QVar var -> Option.bind resolve (fun r -> r var)
      | _ -> None
    in
    let counts = Hashtbl.create 8 in
    List.iter
      (fun v -> Hashtbl.replace counts v (1 + Option.value ~default:0 (Hashtbl.find_opt counts v)))
      (List.concat_map Query.vars_of_clause query.where);
    if Hashtbl.find_opt counts find_var <> Some 1 then None
    else
      match
        List.find_map
          (function
            | Pattern (QVar entity_var, QAttr attr, QVar v)
              when v = find_var && entity_var <> find_var -> Some (entity_var, `Attr attr)
            | GetElse (QVar entity_var, QAttr attr, default, out)
            | SourceGetElse ("$", QVar entity_var, QAttr attr, default, out)
              when out = find_var && entity_var <> find_var ->
              Option.map (fun default -> entity_var, `Else (attr, default)) (const_value default)
            | _ -> None)
          query.where
      with
      | None -> None
      | Some (entity_var, `Else (attr, default)) ->
        (* one output per entity: attr value when present, else default *)
        simple_attr_entity_ids db ?resolve ?coll entity_var query
        |> Option.map (fun entity_ids ->
               let out_of = function
                 | Ref id -> Result_entity id
                 | v -> Result_value v
               in
               let seen = Query_api_impl.Query_result_table.create (List.length entity_ids) in
               entity_ids
               |> List.filter_map (fun entity_id ->
                    let out =
                      match entity_attr_index_datoms db entity_id attr with
                      | (d : datom) :: _ -> out_of d.v
                      | [] -> out_of default
                    in
                    if Query_api_impl.Query_result_table.mem seen out then None
                    else (Query_api_impl.Query_result_table.replace seen out (); Some out)))
      | Some (entity_var, `Attr attr) ->
        simple_attr_entity_ids db ?resolve ?coll entity_var query
        |> Option.map (fun entity_ids ->
               let wanted = Bytes.make (db.max_datom_e + 1) '\000' in
               List.iter
                 (fun entity_id ->
                   if entity_id >= 0 && entity_id < Bytes.length wanted then
                     Bytes.set wanted entity_id '\001')
                 entity_ids;
               let keep =
                 match Option.bind resolve (fun r -> r find_var) with
                 | Some bound -> fun (d : datom) -> compare_value d.v bound = 0
                 | None -> fun _ -> true
               in
               let seen = Query_api_impl.Query_result_table.create (List.length entity_ids) in
               primary_attr_datoms db Aevt attr
               |> List.filter_map (fun (d : datom) ->
                    if d.e >= 0 && d.e < Bytes.length wanted
                      && Bytes.get wanted d.e = '\001' && keep d then
                      let out =
                        match d.v with
                        | Ref id -> Result_entity id
                        | _ -> Result_value d.v
                      in
                      if Query_api_impl.Query_result_table.mem seen out then None
                      else (Query_api_impl.Query_result_table.replace seen out (); Some out)
                    else None))

  let simple_attr_entity_collection db ?resolve ?coll query =
    (* [?e ...] collection is the same entity-ids walk as every other
       find shape — one matcher keeps all clause arms in one place. *)
    match query.find with
    | [ Find_var find_var ] ->
      (match simple_attr_entity_ids db ?resolve ?coll find_var query with
       | Some entity_ids ->
         Some (Query_collection (List.map (fun entity_id -> Result_entity entity_id) entity_ids))
       | None ->
         (* find_var may project a value column ([?v ...] over [u :a ?v]) *)
         Option.map (fun values -> Query_collection values)
           (value_var_projection db ?resolve ?coll find_var query))
    | _ -> None

  let simple_attr_entity_pull_collection db ?resolve ?coll query =
    match query.find with
    | [ Find_pull _ ] | [ Find_pull_form _ ] ->
    let cached lookup =
      let table = Hashtbl.create 32 in
      fun attr ->
        match Hashtbl.find_opt table attr with
        | Some value -> value
        | None ->
          let value = lookup db attr in
          Hashtbl.replace table attr value;
          value
    in
    let cardinality_cached = cached cardinality in
    let is_ref_attr_cached = cached is_ref_attr in
    let is_component_cached = cached is_component in
    let simple_pull_attrs selector =
      let rec collect acc = function
        | [] -> Some (List.rev acc)
        | Pull_id :: rest | Pull_attr "db/id" :: rest -> collect ("db/id" :: acc) rest
        | Pull_attr attr :: rest when (not (is_ref_attr_cached attr)) && not (is_component_cached attr) ->
          collect (attr :: acc) rest
        | _ -> None
      in
      collect [] selector
    in
    let pulled_value attr values =
      let scalar value = Pulled_scalar value in
      match cardinality_cached attr, values with
      | Many, [] -> None
      | Many, [ value ] -> Some (Pulled_many [ scalar value ])
      | Many, values -> Some (Pulled_many (values |> List.sort compare_value |> List.map scalar))
      | One, [] -> None
      | One, [ value ] -> Some (Pulled_scalar value)
      | One, first :: rest ->
        let value =
          List.fold_left
            (fun max_value value -> if compare_value max_value value < 0 then value else max_value)
            first
            rest
        in
        Some (Pulled_scalar value)
    in
    let direct_fold_simple_pull ~drop_empty attrs entity_ids =
      let sorted_specs =
        attrs
        |> List.sort (fun left right -> compare_value (Keyword left) (Keyword right))
        |> List.map (fun attr ->
             ( attr
             , Keyword attr
             , (if attr = "db/id" then One else cardinality_cached attr) ))
        |> Array.of_list
      in
      let k = Array.length sorted_specs in
      let n_entities = List.length entity_ids in
      if n_entities >= 256 && db.max_datom_e <= 50_000 then (
        let eids = Array.of_list entity_ids in
        let max_e = db.max_datom_e in
        let eid_to_idx = Array.make (max_e + 1) (-1) in
        for i = 0 to n_entities - 1 do
          let eid = Array.unsafe_get eids i in
          if eid >= 0 && eid <= max_e then Array.unsafe_set eid_to_idx eid i
        done;
        let a_cmp left right = Util.compare_attr left.a right.a in
        let one_cols =
          Array.init k (fun j ->
            let attr, _, card = sorted_specs.(j) in
            if attr = "db/id" || card = Many then [||]
            else
              let col = Array.make n_entities None in
              let b = datom ~e:0 ~a:attr ~v:Nil () in
              PSet.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                (fun d ->
                  let eid = d.e in
                  if eid >= 0 && eid <= max_e then
                    let idx = Array.unsafe_get eid_to_idx eid in
                    if idx >= 0 then
                      match Array.unsafe_get col idx with
                      | None -> Array.unsafe_set col idx (Some d.v)
                      | Some prev ->
                        if compare_value prev d.v < 0 then
                          Array.unsafe_set col idx (Some d.v))
                db.aevt_index;
              col)
        in
        let many_cols =
          Array.init k (fun j ->
            let attr, _, card = sorted_specs.(j) in
            if attr = "db/id" || card = One then [||]
            else
              let col = Array.make n_entities [] in
              let b = datom ~e:0 ~a:attr ~v:Nil () in
              PSet.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                (fun d ->
                  let eid = d.e in
                  if eid >= 0 && eid <= max_e then
                    let idx = Array.unsafe_get eid_to_idx eid in
                    if idx >= 0 then
                      Array.unsafe_set col idx (d.v :: Array.unsafe_get col idx))
                db.aevt_index;
              col)
        in
        let values = ref [] in
        for idx = n_entities - 1 downto 0 do
          let entity_id = Array.unsafe_get eids idx in
          let acc = ref [] in
          for j = k - 1 downto 0 do
            let attr, kw, card = sorted_specs.(j) in
            if attr = "db/id" then
              acc := (kw, Pulled_scalar (Int64 (Int64.of_int entity_id))) :: !acc
            else
              match card with
              | One ->
                (match Array.unsafe_get (Array.unsafe_get one_cols j) idx with
                 | Some v -> acc := (kw, Pulled_scalar v) :: !acc
                 | None -> ())
              | Many ->
                (match Array.unsafe_get (Array.unsafe_get many_cols j) idx with
                 | [] -> ()
                 | [ v ] -> acc := (kw, Pulled_many [ Pulled_scalar v ]) :: !acc
                 | vs ->
                   acc :=
                     (kw, Pulled_many (vs |> List.sort compare_value |> List.map (fun v -> Pulled_scalar v)))
                     :: !acc)
          done;
          let pulled_attrs = !acc in
          if (not drop_empty) || pulled_attrs <> [] then
            values := Result_pull { pulled_id = entity_id; pulled_attrs } :: !values
        done;
        Query_collection !values)
      else
      let slot_one = Array.make k None in
      let slot_many = Array.make k [] in
      let e_cmp left right = Int.compare left.e right.e in
      let pull_one entity_id =
        for i = 0 to k - 1 do
          slot_one.(i) <- None;
          slot_many.(i) <- []
        done;
        let bound = datom ~e:entity_id ~a:"" ~v:Nil () in
        PSet.iter_range ~from_:bound ~to_:bound ~cmp:e_cmp
          (fun d ->
            for i = 0 to k - 1 do
              let attr, _, card = sorted_specs.(i) in
              if attr <> "db/id" && String.equal d.a attr then
                match card with
                | One ->
                  (match slot_one.(i) with
                   | None -> slot_one.(i) <- Some d.v
                   | Some prev ->
                     if compare_value prev d.v < 0 then slot_one.(i) <- Some d.v)
                | Many ->
                  slot_many.(i) <- d.v :: slot_many.(i)
            done)
          db.eavt_index;
        let acc = ref [] in
        for i = k - 1 downto 0 do
          let attr, kw, card = sorted_specs.(i) in
          if attr = "db/id" then
            acc := (kw, Pulled_scalar (Int64 (Int64.of_int entity_id))) :: !acc
          else
            match card with
            | One ->
              (match slot_one.(i) with
               | Some v -> acc := (kw, Pulled_scalar v) :: !acc
               | None -> ())
            | Many ->
              (match slot_many.(i) with
               | [] -> ()
               | [ v ] -> acc := (kw, Pulled_many [ Pulled_scalar v ]) :: !acc
               | vs ->
                 acc :=
                   (kw, Pulled_many (vs |> List.sort compare_value |> List.map (fun v -> Pulled_scalar v)))
                   :: !acc)
        done;
        !acc
      in
      let values =
        if drop_empty then
          List.filter_map
            (fun entity_id ->
              match pull_one entity_id with
              | [] -> None
              | pulled_attrs -> Some (Result_pull { pulled_id = entity_id; pulled_attrs }))
            entity_ids
        else
          List.map
            (fun entity_id ->
              Result_pull { pulled_id = entity_id; pulled_attrs = pull_one entity_id })
            entity_ids
      in
      Query_collection values
    in
    let simple_pull_values attrs entity_ids =
      if db.duplicate_datoms = [] && Option.is_none db.filter_pred
         && List.length entity_ids * 4 <= PSet.count db.eavt_index
      then
        direct_fold_simple_pull ~drop_empty:false attrs entity_ids
      else
      let wanted = Bytes.make (db.max_datom_e + 1) '\000' in
      List.iter
        (fun entity_id ->
          if entity_id >= 0 && entity_id < Bytes.length wanted then
            Bytes.set wanted entity_id '\001')
        entity_ids;
      let wanted_entity entity_id =
        entity_id >= 0 && entity_id < Bytes.length wanted && Bytes.get wanted entity_id = '\001'
      in
      let attr_tables =
        attrs
        |> List.filter (fun attr -> attr <> "db/id")
        |> List.sort_uniq compare
        |> List.map (fun attr ->
          let table = Hashtbl.create (List.length entity_ids) in
          datoms db Aevt ~a:attr ()
          |> Seq.iter (fun datom ->
            if wanted_entity datom.e then
              let values = Option.value (Hashtbl.find_opt table datom.e) ~default:[] in
              Hashtbl.replace table datom.e (datom.v :: values));
          attr, table)
      in
      entity_ids
      |> List.map (fun entity_id ->
        let pulled_attrs =
          attrs
          |> List.filter_map (fun attr ->
            if attr = "db/id" then
              Some (Keyword "db/id", Pulled_scalar (Int64 (Int64.of_int entity_id)))
            else
              let values =
                Option.bind (List.assoc_opt attr attr_tables) (fun table -> Hashtbl.find_opt table entity_id)
                |> Option.value ~default:[]
              in
              Option.map (fun value -> Keyword attr, value) (pulled_value attr values))
          |> List.sort (fun (left, _) (right, _) -> compare_value left right)
        in
        Result_pull { pulled_id = entity_id; pulled_attrs })
      |> fun values -> Query_collection values
    in
    let direct_simple_pull_values attrs entity_ids =
      if db.duplicate_datoms = [] && Option.is_none db.filter_pred then
        direct_fold_simple_pull ~drop_empty:true attrs entity_ids
      else
      let wanted_attrs =
        attrs
        |> List.filter (fun attr -> attr <> "db/id")
        |> List.sort_uniq compare
      in
      let wanted_attr attr = List.mem attr wanted_attrs in
      let values_for_entity entity_id =
        let tables =
          datoms db Eavt ~e:entity_id ()
          |> Seq.fold_left
               (fun tables datom ->
                 if wanted_attr datom.a then
                   let values = Option.value (List.assoc_opt datom.a tables) ~default:[] in
                   (datom.a, datom.v :: values) :: List.remove_assoc datom.a tables
                 else
                   tables)
               []
        in
        attrs
        |> List.filter_map (fun attr ->
          if attr = "db/id" then
            Some (Keyword "db/id", Pulled_scalar (Int64 (Int64.of_int entity_id)))
          else
            let values = Option.value (List.assoc_opt attr tables) ~default:[] in
            Option.map (fun value -> Keyword attr, value) (pulled_value attr values))
        |> List.sort (fun (left, _) (right, _) -> compare_value left right)
      in
      entity_ids
      |> List.filter_map (fun entity_id ->
        match values_for_entity entity_id with
        | [] -> None
        | pulled_attrs -> Some (Result_pull { pulled_id = entity_id; pulled_attrs }))
      |> fun values -> Query_collection values
    in
    let entity_id_set entity_ids =
      let wanted = Bytes.make (db.max_datom_e + 1) '\000' in
      List.iter
        (fun entity_id ->
          if entity_id >= 0 && entity_id < Bytes.length wanted then
            Bytes.set wanted entity_id '\001')
        entity_ids;
      wanted
    in
    let attr_value_table attr entity_ids wanted =
      let wanted_entity entity_id =
        entity_id >= 0 && entity_id < Bytes.length wanted && Bytes.get wanted entity_id = '\001'
      in
      let table = Hashtbl.create (List.length entity_ids) in
      datoms db Aevt ~a:attr ()
      |> Seq.iter (fun datom ->
        if wanted_entity datom.e then
          let values = Option.value (Hashtbl.find_opt table datom.e) ~default:[] in
          Hashtbl.replace table datom.e (datom.v :: values));
      table
    in
    let ref_id_of_value attr = function
      | Ref entity_id -> Some entity_id
      | Int64 entity_id when is_ref_attr_cached attr -> Util.int64_to_int entity_id
      | _ -> None
    in
    let batch_nested_pull_values selector entity_ids =
      if List.length entity_ids < 100 then
        None
      else
      let nested_attrs selector =
        let rec collect acc = function
          | [] -> Some (List.rev acc)
          | Pull_id :: rest | Pull_attr "db/id" :: rest -> collect ("db/id" :: acc) rest
          | Pull_attr attr :: rest when (not (is_ref_attr_cached attr)) && not (is_component_cached attr) ->
            collect (attr :: acc) rest
          | _ -> None
        in
        collect [] selector
      in
      let rec collect_roots acc = function
        | [] -> Some (List.rev acc)
        | Pull_id :: rest | Pull_attr "db/id" :: rest -> collect_roots (`Attr "db/id" :: acc) rest
        | Pull_attr attr :: rest when (not (is_ref_attr_cached attr)) && not (is_component_cached attr) ->
          collect_roots (`Attr attr :: acc) rest
        | Pull_ref (attr, selector) :: rest when is_ref_attr_cached attr ->
          (match nested_attrs selector with
           | Some nested -> collect_roots (`Ref (attr, List.sort compare nested) :: acc) rest
           | None -> None)
        | _ -> None
      in
      match collect_roots [] selector with
      | None -> None
      | Some roots ->
        let root_key = function
          | `Attr attr | `Ref (attr, _) -> attr
        in
        let roots = List.sort (fun left right -> compare (root_key left) (root_key right)) roots in
        let root_attrs =
          roots
          |> List.filter_map (function
            | `Attr "db/id" -> None
            | `Attr attr | `Ref (attr, _) -> Some attr)
          |> List.sort_uniq compare
        in
        let root_wanted = entity_id_set entity_ids in
        let root_tables = List.map (fun attr -> attr, attr_value_table attr entity_ids root_wanted) root_attrs in
        let root_values attr entity_id =
          Option.bind (List.assoc_opt attr root_tables) (fun table -> Hashtbl.find_opt table entity_id)
          |> Option.value ~default:[]
        in
        let referenced_ids =
          roots
          |> List.concat_map (function
            | `Ref (attr, _) ->
              entity_ids
              |> List.concat_map (fun entity_id ->
                root_values attr entity_id
                |> List.filter_map (ref_id_of_value attr))
            | `Attr _ -> [])
          |> List.sort_uniq compare
        in
        let nested_attr_names =
          roots
          |> List.concat_map (function
            | `Ref (_, attrs) -> attrs
            | `Attr _ -> [])
          |> List.filter (fun attr -> attr <> "db/id")
          |> List.sort_uniq compare
        in
        let nested_wanted = entity_id_set referenced_ids in
        let nested_tables =
          List.map (fun attr -> attr, attr_value_table attr referenced_ids nested_wanted) nested_attr_names
        in
        let nested_values attr entity_id =
          Option.bind (List.assoc_opt attr nested_tables) (fun table -> Hashtbl.find_opt table entity_id)
          |> Option.value ~default:[]
        in
        let nested_entity attrs entity_id =
          let pulled_attrs =
            attrs
            |> List.filter_map (fun attr ->
              if attr = "db/id" then
                Some (Keyword "db/id", Pulled_scalar (Int64 (Int64.of_int entity_id)))
              else
                Option.map
                  (fun value -> Keyword attr, value)
                  (pulled_value attr (nested_values attr entity_id)))
          in
          Pulled_entity { pulled_id = entity_id; pulled_attrs }
        in
        let ref_value attr nested values =
          let ids =
            values
            |> List.sort compare_value
            |> List.filter_map (ref_id_of_value attr)
          in
          match cardinality_cached attr, ids with
          | Many, [] | One, [] -> None
          | Many, ids -> Some (Pulled_many (List.map (nested_entity nested) ids))
          | One, ids -> Some (nested_entity nested (List.hd (List.rev ids)))
        in
        let values =
        entity_ids
        |> List.map (fun entity_id ->
          let pulled_attrs =
            roots
            |> List.filter_map (function
              | `Attr "db/id" -> Some (Keyword "db/id", Pulled_scalar (Int64 (Int64.of_int entity_id)))
              | `Attr attr ->
                Option.map (fun value -> Keyword attr, value) (pulled_value attr (root_values attr entity_id))
            | `Ref (attr, nested) ->
              Option.map (fun value -> Keyword attr, value) (ref_value attr nested (root_values attr entity_id)))
        in
          Result_pull { pulled_id = entity_id; pulled_attrs })
        in
        Some (Query_collection values)
    in
    let title_tags_ident_pull_values selector entity_ids =
      let matches =
        match selector with
        | [ Pull_attr "block/title"; Pull_ref ("block/tags", [ Pull_attr "db/ident" ]) ]
        | [ Pull_ref ("block/tags", [ Pull_attr "db/ident" ]); Pull_attr "block/title" ] ->
          true
        | _ -> false
      in
      if not matches then
        None
      else
        let ident_cache = Hashtbl.create 64 in
        let tag_ident entity_id =
          match Hashtbl.find_opt ident_cache entity_id with
          | Some value -> value
          | None ->
            let value =
              datoms db Eavt ~e:entity_id ~a:"db/ident" ()
              |> Seq.find_map (fun datom -> Some datom.v)
            in
            Hashtbl.replace ident_cache entity_id value;
            value
        in
        let tag_entity entity_id =
          match tag_ident entity_id with
          | Some ident ->
            Some
              (Pulled_entity
                 { pulled_id = entity_id
                 ; pulled_attrs = [ Keyword "db/ident", Pulled_scalar ident ]
                 })
          | None -> None
        in
        let values =
          entity_ids
          |> List.map (fun entity_id ->
            let title = ref None in
            let tags = ref [] in
            datoms db Eavt ~e:entity_id ()
            |> Seq.iter (fun datom ->
              match datom.a, datom.v with
              | "block/title", value -> title := Some value
              | "block/tags", Ref tag_id -> tags := tag_id :: !tags
              | _ -> ());
            let pulled_attrs =
              []
              |> (fun attrs ->
                match !tags |> List.sort_uniq compare |> List.filter_map tag_entity with
                | [] -> attrs
                | tags -> (Keyword "block/tags", Pulled_many tags) :: attrs)
              |> (fun attrs ->
                match !title with
                | Some title -> attrs @ [ Keyword "block/title", Pulled_scalar title ]
                | None -> attrs)
            in
            Result_pull { pulled_id = entity_id; pulled_attrs })
        in
        Some (Query_collection values)
    in
    let cached_pull_context =
      { pull_api_context with
        cardinality = (fun _ attr -> cardinality_cached attr)
      ; is_ref_attr = (fun _ attr -> is_ref_attr_cached attr)
      ; is_component = (fun _ attr -> is_component_cached attr)
      }
    in
    let pull_values selector entity_ids =
      match selector, simple_pull_attrs selector with
      | [ Pull_wildcard ], _ when List.length entity_ids >= 10_000 ->
        Pull_api_impl.pull_wildcard_many_by_ids pull_api_context db entity_ids
        |> List.map (fun entity -> Result_pull entity)
        |> fun values -> Query_collection values
      | [ Pull_wildcard ], _ ->
        entity_ids
        |> List.filter_map (fun entity_id ->
          Pull_api_impl.pull cached_pull_context db selector (Entity_id entity_id)
          |> Option.map (fun entity -> Result_pull entity))
        |> fun values -> Query_collection values
      | _, Some attrs
        when List.length entity_ids <= 32
             || (List.length entity_ids <= 512 && List.mem "block/title" attrs) ->
        direct_simple_pull_values attrs entity_ids
      | _, Some attrs -> simple_pull_values attrs entity_ids
      | _ ->
        (match title_tags_ident_pull_values selector entity_ids with
         | Some result -> result
         | None ->
        (match batch_nested_pull_values selector entity_ids with
         | Some result -> result
         | None ->
           entity_ids
           |> List.filter_map (fun entity_id ->
             Pull_api_impl.pull cached_pull_context db selector (Entity_id entity_id)
             |> Option.map (fun entity -> Result_pull entity))
           |> fun values -> Query_collection values))
    in
    (match query.find with
     | [ Find_pull (find_var, selector) ] ->
       simple_attr_entity_ids db ?resolve ?coll find_var query
       |> Option.map (pull_values selector)
     | [ Find_pull_form (find_var, pattern) ] ->
       let selector = parse_pull_pattern db pattern in
       simple_attr_entity_ids db ?resolve ?coll find_var query
       |> Option.map (pull_values selector)
     | _ -> None)
    | _ -> None

  (* [(count ?e)]/(min ?e)/(max ?e) over an entity set is a fold over the
     collected ids — no relation materialization at all. *)
  let entity_aggregate_result aggregate entity_ids =
    (* upstream: an aggregate over an empty group yields no row at all —
       scalar nil, not zero or an exception *)
    match aggregate, entity_ids with
    | _, [] -> None
    | Count, _ -> Some (Result_value (Int64 (Int64.of_int (List.length entity_ids))))
    | Min, entity_id :: _ -> Some (Result_entity entity_id)
    | Max, _ -> Some (Result_entity (List.fold_left (fun _ id -> id) 0 entity_ids))
    | _ -> None

  let simple_attr_entity_relation db ?resolve ?coll query =
    (* [:find ?e :where ...] over find_var-only patterns is the same
       entity-ids walk as the collection form, wrapped as 1-elem rows. *)
    match query.find with
    | [ Find_var find_var ] ->
      (match simple_attr_entity_ids db ?resolve ?coll find_var query with
       | Some entity_ids ->
         Some (Query_relation (List.map (fun entity_id -> [ Result_entity entity_id ]) entity_ids))
       | None ->
         (* find_var may project a value column (?v over [u :a ?v]) *)
         Option.map (fun values -> Query_relation (List.map (fun v -> [ v ]) values))
           (value_var_projection db ?resolve ?coll find_var query))
    | [ Find_aggregate (((Count | Min | Max) as aggregate), [ QVar find_var ]) ] ->
      simple_attr_entity_ids db ?resolve ?coll find_var query
      |> Option.map (fun entity_ids ->
             Query_relation
               (match entity_aggregate_result aggregate entity_ids with
                | Some value -> [ [ value ] ]
                | None -> []))
    | find_vars
      when List.length find_vars >= 2
        && List.for_all (function Find_var _ -> true | _ -> false) find_vars ->
      (* rows (e, v1, v2 ...): every non-entity find var must be bound by
         exactly one [entity_var :attr out_var] pattern — the entity set
         comes from the matcher, then one aevt pass per out attr collects
         per-entity values and the rows are the per-entity product.
         Entities missing any out attr produce no rows (join semantics). *)
      let find_var_names =
        List.map (function Find_var v -> v | _ -> assert false) find_vars
      in
      let counts = Hashtbl.create 8 in
      List.iter
        (fun v -> Hashtbl.replace counts v (1 + Option.value ~default:0 (Hashtbl.find_opt counts v)))
        (List.concat_map Query.vars_of_clause query.where);
      let single_use var = Hashtbl.find_opt counts var = Some 1 in
      let attr_on entity_var value_var =
        if single_use value_var then
          List.find_map
            (function
              | Pattern (QVar e, QAttr attr, QVar v)
                when e = entity_var && v = value_var -> Some attr
              | _ -> None)
            query.where
        else None
      in
      (* candidate entity var: every other find var resolves on it.
         Prefer a var from the find clause; otherwise any var that
         occupies an entity position works — the find vars then project
         that var's attr values (e.g. [?p ?ref-page] over ?block). *)
      let entity_position_vars =
        List.filter_map
          (function Pattern (QVar u, _, _) -> Some u | _ -> None)
          query.where
        |> List.sort_uniq compare
      in
      let candidate =
        List.find_map
          (fun entity_var ->
            let others = List.filter (fun v -> v <> entity_var) find_var_names in
            if others <> [] && List.for_all (fun v -> Option.is_some (attr_on entity_var v)) others then
              Some entity_var
            else None)
          (find_var_names @ entity_position_vars |> List.sort_uniq compare)
      in
      (match candidate with
       | Some find_var ->
         simple_attr_entity_ids db ?resolve ?coll find_var query
         |> Option.map (fun entity_ids ->
                let wanted = Bytes.make (db.max_datom_e + 1) '\000' in
                List.iter
                  (fun entity_id ->
                    if entity_id >= 0 && entity_id < Bytes.length wanted then
                      Bytes.set wanted entity_id '\001')
                  entity_ids;
                let wanted_entity e =
                  e >= 0 && e < Bytes.length wanted && Bytes.get wanted e = '\001'
                in
                let out_of (d_v : value) =
                  match d_v with
                  | Ref id -> Result_entity id
                  | _ -> Result_value d_v
                in
                let out_vars = List.filter (fun v -> v <> find_var) find_var_names in
                (match out_vars with
                 | [ out_var ] ->
                   (* single out column: emit straight off one aevt pass —
                      no per-entity tables needed *)
                   let attr = Option.get (attr_on find_var out_var) in
                   let keep =
                     match Option.bind resolve (fun r -> r out_var) with
                     | Some bound -> fun (d : datom) -> compare_value d.v bound = 0
                     | None -> fun _ -> true
                   in
                   let entity_first = List.hd find_var_names = find_var in
                   let rows =
                     primary_attr_datoms db Aevt attr
                     |> List.filter_map (fun (d : datom) ->
                          if wanted_entity d.e && keep d then
                            let out = out_of d.v in
                            Some (if entity_first then [ Result_entity d.e; out ]
                                  else [ out; Result_entity d.e ])
                          else None)
                   in
                   Query_relation (Query_api_impl.dedup_entity_rows rows)
                 | _ ->
                   (* var -> values table via one aevt pass per out attr *)
                   let values_table var =
                     let attr = Option.get (attr_on find_var var) in
                     let keep =
                       match Option.bind resolve (fun r -> r var) with
                       | Some bound -> fun (d : datom) -> compare_value d.v bound = 0
                       | None -> fun _ -> true
                     in
                     let table = Hashtbl.create (List.length entity_ids) in
                     primary_attr_datoms db Aevt attr
                     |> List.iter (fun (d : datom) ->
                          if wanted_entity d.e && keep d then
                            Hashtbl.replace table d.e
                              (d.v :: Option.value ~default:[] (Hashtbl.find_opt table d.e)));
                     var, table
                   in
                   let tables = List.map values_table out_vars in
                   let values_of var entity_id =
                     Option.bind (List.assoc_opt var tables) (fun t -> Hashtbl.find_opt t entity_id)
                     |> Option.value ~default:[]
                     |> List.map out_of
                   in
                   (* emit rows honoring find order: entity col wherever it sits *)
                   let columns var =
                     if var = find_var then fun entity_id -> [ Result_entity entity_id ]
                     else fun entity_id -> values_of var entity_id
                   in
                   let row_for entity_id =
                     let rec product acc = function
                       | [] -> [ List.rev acc ]
                       | var :: rest ->
                         (match columns var entity_id with
                          | [] -> []
                          | values -> List.concat_map (fun v -> product (v :: acc) rest) values)
                     in
                     product [] find_var_names
                   in
                   let rows = List.concat_map row_for entity_ids in
                   Query_relation (Query_api_impl.dedup_entity_rows rows)))
       | None -> None)
    | _ -> None

  let simple_attr_entity_scalar db ?resolve ?coll query =
    (* [:find ?e . :where ...] — first entity of the sorted set, or
       none. Same matcher, scalar wrap. *)
    match query.find with
    | [ Find_var find_var ] ->
      (match simple_attr_entity_ids db ?resolve ?coll find_var query with
       | Some entity_ids ->
         Some (Query_scalar
               (match entity_ids with
                | entity_id :: _ -> Some (Result_entity entity_id)
                | [] -> None))
       | None ->
         (* find_var may project a value column (?v . over [u :a ?v]) *)
         Option.map
           (fun values ->
             Query_scalar (match values with v :: _ -> Some v | [] -> None))
           (value_var_projection db ?resolve ?coll find_var query))
    | [ Find_aggregate (((Count | Min | Max) as aggregate), [ QVar find_var ]) ] ->
      simple_attr_entity_ids db ?resolve ?coll find_var query
      |> Option.map (fun entity_ids ->
             Query_scalar (entity_aggregate_result aggregate entity_ids))
    | _ -> None

  let ref_target_pull_relation db query =
    let wildcard_selector = function
      | [ Pull_wildcard ] -> Some [ Pull_wildcard ]
      | _ -> None
    in
    let find_pull =
      match query.find with
      | [ Find_pull (find_var, selector) ] ->
        Option.map (fun selector -> find_var, selector) (wildcard_selector selector)
      | [ Find_pull_form (find_var, pattern) ] ->
        let selector = parse_pull_pattern db pattern in
        Option.map (fun selector -> find_var, selector) (wildcard_selector selector)
      | _ -> None
    in
    let missing_clause find_var = function
      | Missing (QVar var, QAttr attr)
      | SourceMissing ("$", QVar var, QAttr attr) when var = find_var ->
        Some attr
      | _ -> None
    in
    let ref_pattern find_var = function
      | Pattern (QVar source_var, QAttr attr, QVar target_var) when target_var = find_var ->
        Some (source_var, attr)
      | _ -> None
    in
    let required_pattern source_var = function
      | Pattern (QVar var, QAttr attr, QWildcard) when var = source_var -> Some attr
      | _ -> None
    in
    match find_pull, query.rules, query.with_vars, only_source_inputs query.inputs with
    | Some (find_var, [ Pull_wildcard ]), [], [], true ->
      let missing_attrs = List.filter_map (missing_clause find_var) query.where in
      let ref_patterns = List.filter_map (ref_pattern find_var) query.where in
      (match missing_attrs, ref_patterns with
       | [ missing_attr ], [ source_var, ref_attr ] ->
         let required_attrs = List.filter_map (required_pattern source_var) query.where in
         (match required_attrs with
          | [ required_attr ] ->
            let source_entities = Bytes.make (db.max_datom_e + 1) '\000' in
            entity_ids_with_attr db required_attr
            |> List.iter (fun entity_id ->
              if entity_id >= 0 && entity_id < Bytes.length source_entities then
                Bytes.set source_entities entity_id '\001');
            let source_has_required entity_id =
              entity_id >= 0
              && entity_id < Bytes.length source_entities
              && Bytes.get source_entities entity_id = '\001'
            in
            (* one aevt pass for the missing-attr holders beats a
               per-datom eavt accessor call on every edge target *)
            let has_missing = Bytes.make (db.max_datom_e + 1) '\000' in
            entity_ids_with_missing_attr db missing_attr
            |> List.iter (fun entity_id ->
              if entity_id >= 0 && entity_id < Bytes.length has_missing then
                Bytes.set has_missing entity_id '\001');
            let target_ids =
              primary_attr_datoms db Aevt ref_attr
              |> List.filter_map (fun datom ->
                match datom.v with
                | Ref target_id
                  when source_has_required datom.e
                    && (target_id < 0 || target_id >= Bytes.length has_missing
                        || Bytes.get has_missing target_id <> '\001') ->
                  Some target_id
                | _ -> None)
              |> List.sort_uniq compare
            in
            let rows =
              Pull_api_impl.pull_wildcard_many_by_ids pull_api_context db target_ids
              |> List.map (fun entity -> [ Result_pull entity ])
            in
            Some (Query_relation rows)
          | _ -> None)
       | _ -> None)
    | _ -> None

  let scalar_input_bindings db query inputs =
    let rec collect acc declarations args =
      match declarations, args with
      | [], _ -> Some (List.rev acc)
      | Input_source_decl _ :: rest, _ -> collect acc rest args
      | Input_rules_decl :: rest, Arg_rules _ :: args -> collect acc rest args
      | Input_scalar_decl var :: rest, Arg_scalar value :: args -> collect ((var, value) :: acc) rest args
      | Input_scalar_decl var :: rest, Arg_entity_ref entity_ref :: args ->
        let value =
          match entity_id_of_ref db entity_ref with
          | Some entity_id -> Result_entity entity_id
          | None -> Result_value Nil
        in
        collect ((var, value) :: acc) rest args
      | (_ :: rest), (_ :: args) -> collect acc rest args
      | _ :: _, [] -> None
    in
    collect [] query.inputs inputs

  let input_rules query inputs =
    let rec collect declarations args =
      match declarations, args with
      | [], _ -> Some []
      | Input_source_decl _ :: rest, _ -> collect rest args
      | Input_rules_decl :: rest, Arg_rules rules :: args ->
        Option.map (fun rest_rules -> rules @ rest_rules) (collect rest args)
      | (_ :: rest), (_ :: args) -> collect rest args
      | _ :: _, [] -> None
    in
    collect query.inputs inputs

  let exact_title_input_entity_ids db inputs query find_var =
    let title_pattern find_var = function
      | Pattern (QVar entity_var, QAttr "block/title", QVar title_var) when entity_var = find_var ->
        Some title_var
      | _ -> None
    in
    match scalar_input_bindings db query inputs, query.rules, query.with_vars with
    | Some input_bindings, [], [] ->
      (match List.filter_map (title_pattern find_var) query.where with
       | [ title_var ] ->
         (match List.assoc_opt title_var input_bindings with
          | Some (Result_value (String _)) -> None
          | Some _ -> Some []
          | None -> None)
       | _ -> None)
    | _ -> None

  let exact_title_scalar_query db inputs query =
    let find_var =
      match query.find with
      | [ Find_var find_var ] -> Some find_var
      | _ -> None
    in
    match find_var with
    | Some find_var ->
      (match exact_title_input_entity_ids db inputs query find_var with
       | Some [] -> Some (Query_scalar None)
       | Some entity_ids when List.length query.where = 1 ->
         let value =
           entity_ids
           |> List.sort compare
           |> List.find_map (fun entity_id -> Some (Result_entity entity_id))
         in
         Some (Query_scalar value)
       | _ -> None)
    | None -> None

  let exact_title_pull_collection db inputs query =
    let find_pull =
      match query.find with
      | [ Find_pull (find_var, _) ] -> Some find_var
      | [ Find_pull_form (find_var, _) ] -> Some find_var
      | _ -> None
    in
    match find_pull with
    | Some find_var ->
      (match exact_title_input_entity_ids db inputs query find_var with
       | Some [] -> Some (Query_collection [])
       | _ -> None)
    | None -> None

  let bound_entity_required_pull_relation db inputs query =
    let find_pull =
      match query.find with
      | [ Find_pull (find_var, selector) ] -> Some (find_var, selector)
      | [ Find_pull_form (find_var, pattern) ] -> Some (find_var, parse_pull_pattern db pattern)
      | _ -> None
    in
    let required_attr find_var = function
      | Pattern (QVar entity_var, QAttr attr, QWildcard) when entity_var = find_var -> Some attr
      | _ -> None
    in
    match find_pull, scalar_input_bindings db query inputs, query.rules, query.with_vars with
    | Some (find_var, selector), Some input_bindings, [], [] ->
      (match List.assoc_opt find_var input_bindings, List.filter_map (required_attr find_var) query.where with
       | Some input, [ attr ] ->
         (match query_result_entity_id db input with
          | Some entity_id ->
            let has_attr = Option.is_some (Seq.uncons (datoms db Eavt ~e:entity_id ~a:attr ())) in
            if has_attr then
              let rows =
                pull db selector (Entity_id entity_id)
                |> Option.map (fun entity -> [ [ Result_pull entity ] ])
                |> Option.value ~default:[]
              in
              Some (Query_relation rows)
            else
              Some (Query_relation [])
          | None -> Some (Query_relation []))
       | _ -> None)
    | _ -> None

  let bounded_timestamp_pull_relation db inputs query =
    let find_pull =
      match query.find with
      | [ Find_pull (find_var, selector) ] -> Some (find_var, selector)
      | [ Find_pull_form (find_var, pattern) ] ->
        Some (find_var, parse_pull_pattern db pattern)
      | _ -> None
    in
    let entity_pattern find_var = function
      | Pattern (QVar entity_var, QAttr attr, QVar value_var) when entity_var = find_var ->
        Some (`Value (attr, value_var))
      | Pattern (QVar entity_var, QAttr attr, QWildcard) when entity_var = find_var ->
        Some (`Required attr)
      | _ -> None
    in
    let missing_clause find_var = function
      | Missing (QVar var, QAttr attr)
      | SourceMissing ("$", QVar var, QAttr attr) when var = find_var ->
        Some attr
      | _ -> None
    in
    let lower_bound timestamp_var input_bindings = function
      | ComparisonPredicate (GreaterOrEqual, QVar var, QVar input_var) when var = timestamp_var ->
        Option.bind (List.assoc_opt input_var input_bindings) value_of_query_result
      | ComparisonPredicateN (GreaterOrEqual, [ QVar var; QVar input_var ]) when var = timestamp_var ->
        Option.bind (List.assoc_opt input_var input_bindings) value_of_query_result
      | _ -> None
    in
    let upper_bound timestamp_var input_bindings = function
      | ComparisonPredicate (LessOrEqual, QVar var, QVar input_var) when var = timestamp_var ->
        Option.bind (List.assoc_opt input_var input_bindings) value_of_query_result
      | ComparisonPredicateN (LessOrEqual, [ QVar var; QVar input_var ]) when var = timestamp_var ->
        Option.bind (List.assoc_opt input_var input_bindings) value_of_query_result
      | _ -> None
    in
    let entity_set_for_attr attr =
      let entities = Bytes.make (db.max_datom_e + 1) '\000' in
      entity_ids_with_attr db attr
      |> List.iter (fun entity_id ->
        if entity_id >= 0 && entity_id < Bytes.length entities then
          Bytes.set entities entity_id '\001');
      entities
    in
    let entity_in_set entities entity_id =
      entity_id >= 0 && entity_id < Bytes.length entities && Bytes.get entities entity_id = '\001'
    in
    let simple_pull_attrs selector =
      let rec collect acc = function
        | [] -> Some (List.rev acc)
        | Pull_id :: rest | Pull_attr "db/id" :: rest -> collect ("db/id" :: acc) rest
        | Pull_attr attr :: rest when (not (is_ref_attr db attr)) && not (is_component db attr) ->
          collect (attr :: acc) rest
        | _ -> None
      in
      collect [] selector
    in
    let simple_pulled_rows attrs entity_ids =
      let wanted = Bytes.make (db.max_datom_e + 1) '\000' in
      List.iter
        (fun entity_id ->
          if entity_id >= 0 && entity_id < Bytes.length wanted then
            Bytes.set wanted entity_id '\001')
        entity_ids;
      let wanted_entity entity_id =
        entity_id >= 0 && entity_id < Bytes.length wanted && Bytes.get wanted entity_id = '\001'
      in
      let attr_tables =
        attrs
        |> List.filter (fun attr -> attr <> "db/id")
        |> List.sort_uniq compare
        |> List.map (fun attr ->
          let table = Hashtbl.create (List.length entity_ids) in
          datoms db Aevt ~a:attr ()
          |> Seq.iter (fun datom ->
            if wanted_entity datom.e then
              Hashtbl.replace table datom.e datom.v);
          attr, table)
      in
      entity_ids
      |> List.map (fun entity_id ->
        let pulled_attrs =
          attrs
          |> List.filter_map (fun attr ->
            if attr = "db/id" then
              Some (Keyword "db/id", Pulled_scalar (Int64 (Int64.of_int entity_id)))
            else
              Option.bind (List.assoc_opt attr attr_tables) (fun table -> Hashtbl.find_opt table entity_id)
              |> Option.map (fun value -> Keyword attr, Pulled_scalar value))
          |> List.sort (fun (left, _) (right, _) -> compare_value left right)
        in
        [ Result_pull { pulled_id = entity_id; pulled_attrs } ])
    in
    let term_value bindings = function
      | QVar var -> Option.bind (List.assoc_opt var bindings) value_of_query_result
      | QValue value -> Some value
      | QEntity entity_id -> Some (Ref entity_id)
      | QAttr attr -> Some (Keyword attr)
      | QWildcard | QIdent _ | QLookupRef _ | QSource _ -> None
    in
    let derived_input_bindings input_bindings =
      query.where
      |> List.fold_left
           (fun bindings -> function
             | ArithmeticValue (op, terms, output_var) ->
               let values =
                 terms
                 |> List.fold_left
                      (fun values term ->
                        match values with
                        | None -> None
                        | Some values -> Option.map (fun value -> value :: values) (term_value bindings term))
                      (Some [])
                 |> Option.map List.rev
               in
               (match Option.bind values (Built_ins.eval_arithmetic op) with
                | Some value -> (output_var, Result_value value) :: List.remove_assoc output_var bindings
                | None -> bindings)
             | _ -> bindings)
           input_bindings
    in
    match find_pull, scalar_input_bindings db query inputs, query.rules, query.with_vars with
    | Some (find_var, selector), Some input_bindings, [], [] ->
      let input_bindings = derived_input_bindings input_bindings in
      let patterns = List.filter_map (entity_pattern find_var) query.where in
      let missing_attrs = List.filter_map (missing_clause find_var) query.where in
      let value_patterns =
        patterns
        |> List.filter_map (function
          | `Value (attr, value_var) -> Some (attr, value_var)
          | `Required _ -> None)
      in
      let required_attrs =
        patterns
        |> List.filter_map (function
          | `Required attr -> Some attr
          | `Value _ -> None)
      in
      (match value_patterns, missing_attrs with
       | _ :: _, ([] | [ _ ]) ->
         let timestamp_pattern =
           value_patterns
           |> List.find_map (fun (attr, value_var) ->
             let lower = List.find_map (lower_bound value_var input_bindings) query.where in
             let upper = List.find_map (upper_bound value_var input_bindings) query.where in
             match lower, upper with
             | Some _, _ | _, Some _ -> Some (attr, value_var, lower, upper)
             | _ -> None)
         in
         (match timestamp_pattern with
          | Some (timestamp_attr, timestamp_var, lower, upper) ->
            let required_attrs =
              value_patterns
              |> List.fold_left
                   (fun attrs (attr, value_var) ->
                     if value_var = timestamp_var then attrs else attr :: attrs)
                   required_attrs
            in
            let required_sets = List.map entity_set_for_attr required_attrs in
            let missing_set =
              match missing_attrs with
              | [ missing_attr ] ->
                let entities = Bytes.make (db.max_datom_e + 1) '\000' in
                entity_ids_with_missing_attr db missing_attr
                |> List.iter (fun entity_id ->
                  if entity_id >= 0 && entity_id < Bytes.length entities then
                    Bytes.set entities entity_id '\001');
                Some entities
              | [] -> None
              | _ -> None
            in
            let timestamp_datoms =
              match lower, upper with
              | Some lower, Some upper when values_compare_equal_fast lower upper ->
                search_attr_value db timestamp_attr lower
              | Some lower, _ ->
                if Db_access_impl.is_avet_accessible db timestamp_attr then
                  index_range db timestamp_attr ~start:lower ()
                else
                  Db_access_impl.search_datoms db Aevt ~a:timestamp_attr ()
                  |> Seq.filter (fun datom -> compare_value datom.v lower >= 0)
              | _, Some upper ->
                if Db_access_impl.is_avet_accessible db timestamp_attr then
                  index_range db timestamp_attr ~stop:upper ()
                else
                  Db_access_impl.search_datoms db Aevt ~a:timestamp_attr ()
                  |> Seq.filter (fun datom -> compare_value datom.v upper <= 0)
              | None, None -> Seq.empty
            in
            let entity_ids =
              timestamp_datoms
              |> Seq.filter_map (fun datom ->
                if
                  List.for_all (fun entities -> entity_in_set entities datom.e) required_sets
                  &&
                  (match missing_set with
                   | Some missing_set -> not (entity_in_set missing_set datom.e)
                   | None -> true)
                then
                  Some datom.e
                else
                  None)
              |> List.of_seq
              |> List.sort_uniq compare
            in
            let rows =
              match selector, simple_pull_attrs selector with
              | [ Pull_wildcard ], _ when List.length entity_ids >= 100 ->
                Pull_api_impl.pull_wildcard_many_by_ids pull_api_context db entity_ids
                |> List.map (fun entity -> [ Result_pull entity ])
              | [ Pull_wildcard ], _ ->
                entity_ids
                |> List.filter_map (fun entity_id -> pull db selector (Entity_id entity_id))
                |> List.map (fun entity -> [ Result_pull entity ])
              | _, Some attrs -> simple_pulled_rows attrs entity_ids
              | _ ->
                entity_ids
                |> List.filter_map (fun entity_id -> pull db selector (Entity_id entity_id))
                |> List.map (fun entity -> [ Result_pull entity ])
            in
            Some (Query_relation rows)
          | _ -> None)
       | _ -> None)
    | _ -> None

  let title_includes_rule_relation db inputs query =
    let find_var =
      match query.find with
      | [ Find_var find_var ] -> Some find_var
      | _ -> None
    in
    let rule_call find_var = function
      | Rule (rule_name, [ QVar entity_var; QVar query_var ]) when entity_var = find_var ->
        Some (rule_name, query_var)
      | _ -> None
    in
    let block_content_rule rule_name query_param rule =
      if rule.rule_name <> rule_name then
        false
      else
        match rule.rule_params with
        | [ entity_param; rule_query_param ] when rule_query_param = query_param ->
          let title_vars =
            rule.rule_body
            |> List.filter_map (function
              | Pattern (QVar entity_var, QAttr "block/title", QVar title_var) when entity_var = entity_param ->
                Some title_var
              | _ -> None)
          in
          (match title_vars with
           | [ title_var ] ->
             List.exists
               (function
                 | StringIncludesValue (QVar left, QVar right) when left = title_var && right = rule_query_param ->
                   true
                 | _ -> false)
               rule.rule_body
           | _ -> false)
        | _ -> false
    in
    match find_var, scalar_input_bindings db query inputs, input_rules query inputs, query.rules, query.with_vars with
    | Some find_var, Some input_bindings, Some input_rules, [], [] ->
      (match List.filter_map (rule_call find_var) query.where with
       | [ rule_name, query_var ] ->
         (match List.assoc_opt query_var input_bindings with
          | Some (Result_value (String query_text))
            when List.exists (block_content_rule rule_name query_var) input_rules ->
            let rec collect acc = function
              | [] -> acc
              | datom :: rest ->
                let acc =
                  match datom.v with
                  | String title when string_includes_prefilter title query_text -> datom.e :: acc
                  | _ -> acc
                in
                collect acc rest
            in
            let rows =
              collect [] (primary_attr_datoms db Aevt "block/title")
              |> fun entity_ids ->
              collect entity_ids (Option.value (Hashtbl.find_opt db.duplicate_aevt_by_attr "block/title") ~default:[])
              |> List.sort_uniq compare
              |> List.map (fun entity_id -> [ Result_entity entity_id ])
            in
            Some (Query_relation rows)
          | _ -> None)
       | _ -> None)
    | _ -> None

  let title_includes_pull_collection db inputs query =
    let find_pull =
      match query.find with
      | [ Find_pull (find_var, selector) ] -> Some (find_var, selector)
      | [ Find_pull_form (find_var, pattern) ] -> Some (find_var, parse_pull_pattern db pattern)
      | _ -> None
    in
    let input_bindings = scalar_input_bindings db query inputs in
    let class_pattern find_var = function
      | Pattern (QVar var, QAttr "block/tags", QValue (Keyword class_ident)) when var = find_var ->
        Some class_ident
      | _ -> None
    in
    let title_pattern find_var = function
      | Pattern (QVar var, QAttr "block/title", QVar title_var) when var = find_var -> Some title_var
      | _ -> None
    in
    let lower_clause input_var = function
      | StringLowerCaseValue (QVar var, output_var) when var = input_var -> Some output_var
      | _ -> None
    in
    let includes_clause title_lower query_lower = function
      | StringIncludesValue (QVar left, QVar right) when left = title_lower && right = query_lower -> true
      | _ -> false
    in
    match find_pull, input_bindings, query.rules, query.with_vars with
    | Some (find_var, selector), Some input_bindings, [], [] ->
      let class_idents = List.filter_map (class_pattern find_var) query.where in
      let title_vars = List.filter_map (title_pattern find_var) query.where in
      (match class_idents, title_vars with
       | [ class_ident ], [ title_var ] ->
         let query_vars =
           query.inputs
           |> List.filter_map (function
             | Input_scalar_decl var -> Some var
             | _ -> None)
         in
         let query_var =
           query_vars
           |> List.find_opt (fun var -> var <> title_var)
         in
         (match query_var with
          | None -> None
          | Some query_var ->
            let title_lower = List.find_map (lower_clause title_var) query.where in
            let query_lower = List.find_map (lower_clause query_var) query.where in
            (match title_lower, query_lower, List.assoc_opt query_var input_bindings with
             | Some title_lower, Some query_lower, Some (Result_value (String query_text))
               when List.exists (includes_clause title_lower query_lower) query.where ->
               let query_text = String.lowercase_ascii query_text in
               let class_id = entity_id_of_ref db (Ident class_ident) in
               (match class_id with
                | None -> Some (Query_collection [])
                | Some class_id ->
                  let tagged =
                    search_attr_value db "block/tags" (Ref class_id)
                    |> Seq.map (fun datom -> datom.e)
                    |> List.of_seq
                    |> List.sort_uniq compare
                  in
                  let wanted = Bytes.make (db.max_datom_e + 1) '\000' in
                  List.iter
                    (fun entity_id ->
                      if entity_id >= 0 && entity_id < Bytes.length wanted then
                        Bytes.set wanted entity_id '\001')
                    tagged;
                  let wanted_entity entity_id =
                    entity_id >= 0 && entity_id < Bytes.length wanted && Bytes.get wanted entity_id = '\001'
                  in
                  let entity_ids =
                    datoms db Aevt ~a:"block/title" ()
                    |> Seq.filter_map (fun datom ->
                      match datom.v with
                      | String title when wanted_entity datom.e && string_includes_prefilter (String.lowercase_ascii title) query_text ->
                        Some datom.e
                      | _ -> None)
                    |> List.of_seq
                    |> List.sort_uniq compare
                  in
                  entity_ids
                  |> List.filter_map (fun entity_id ->
                    pull db selector (Entity_id entity_id)
                    |> Option.map (fun entity -> Result_pull entity))
                  |> fun values -> Some (Query_collection values))
             | _ -> None))
       | _ -> None)
    | _ -> None

  let q_return_raw ?inputs db return query =
    match return, inputs with
    | Return_collection, None ->
      (match simple_attr_entity_collection db query with
       | Some result -> result
       | None ->
         (match simple_attr_entity_pull_collection db query with
          | Some result -> result
          | None ->
            let rows = q db query in
            rows
            |> List.filter_map (function
              | value :: _ -> Some value
              | [] -> None)
            |> fun values -> Query_collection values))
    | Return_collection, Some inputs ->
      let resolve =
        match scalar_input_bindings db query inputs with
        | Some bindings ->
          Some (fun var -> Option.bind (List.assoc_opt var bindings) value_of_query_result)
        | None -> None
      in
      let coll = coll_input_bindings query inputs in
      (match exact_title_pull_collection db inputs query with
       | Some result -> result
       | None ->
      (match title_includes_pull_collection db inputs query with
       | Some result -> result
       | None ->
      (match bounded_timestamp_pull_relation db inputs query with
       | Some (Query_relation rows) ->
         rows
         |> List.filter_map (function
           | value :: _ -> Some value
           | [] -> None)
         |> fun values -> Query_collection values
       | Some result -> result
       | None ->
         (match simple_attr_entity_collection db ?resolve ?coll query with
          | Some result -> result
          | None ->
         (match simple_attr_entity_pull_collection db ?resolve ?coll query with
          | Some result -> result
          | None ->
            let rows = q ~inputs db query in
            rows
            |> List.filter_map (function
              | value :: _ -> Some value
              | [] -> None)
            |> fun values -> Query_collection values)))))
    | Return_relation, None ->
      (match simple_attr_entity_pull_collection db query with
       | Some (Query_collection values) -> Query_relation (List.map (fun value -> [ value ]) values)
       | Some result -> result
       | None ->
      (match simple_attr_entity_relation db query with
       | Some result -> result
       | None ->
      (match ref_target_pull_relation db query with
       | Some result -> result
       | None ->
         let rows = q db query in
         Query_relation rows)))
    | Return_relation, Some inputs ->
      let resolve =
        match scalar_input_bindings db query inputs with
        | Some bindings ->
          Some (fun var -> Option.bind (List.assoc_opt var bindings) value_of_query_result)
        | None -> None
      in
      let coll = coll_input_bindings query inputs in
      (match bound_entity_required_pull_relation db inputs query with
       | Some result -> result
       | None ->
      (match title_includes_rule_relation db inputs query with
       | Some result -> result
       | None ->
      (match bounded_timestamp_pull_relation db inputs query with
       | Some result -> result
       | None ->
      (match simple_attr_entity_relation db ?resolve ?coll query with
       | Some result -> result
       | None ->
         let rows = q ~inputs db query in
         Query_relation rows))))
    | Return_scalar, Some inputs ->
      let resolve =
        match scalar_input_bindings db query inputs with
        | Some bindings ->
          Some (fun var -> Option.bind (List.assoc_opt var bindings) value_of_query_result)
        | None -> None
      in
      let coll = coll_input_bindings query inputs in
      (match exact_title_scalar_query db inputs query with
       | Some result -> result
       | None ->
      (match simple_attr_entity_scalar db ?resolve ?coll query with
       | Some result -> result
       | None ->
         let rows = q ~inputs db query in
         let value =
           Option.bind
             (List.nth_opt rows 0)
             (function
               | value :: _ -> Some value
               | [] -> None)
         in
         Query_scalar value))
    | Return_scalar, None ->
      (match simple_attr_entity_scalar db query with
       | Some result -> result
       | None ->
         let rows = q db query in
         let value =
           Option.bind
             (List.nth_opt rows 0)
             (function
               | value :: _ -> Some value
               | [] -> None)
         in
         Query_scalar value)
    | _ ->
      let rows = q ?inputs db query in
    (match return with
    | Return_relation -> Query_relation rows
    | Return_collection ->
      rows
      |> List.filter_map (function
        | value :: _ -> Some value
        | [] -> None)
      |> fun values -> Query_collection values
    | Return_tuple -> Query_tuple (List.nth_opt rows 0)
    | Return_scalar ->
      let value =
        Option.bind
          (List.nth_opt rows 0)
          (function
            | value :: _ -> Some value
            | [] -> None)
      in
      Query_scalar value)

  (* rows for the parsed-query entry: the same fast-path ladder as
     q_return, with each result unwrapped back to rows. Every helper
     self-guards — it only returns Some when it can produce exactly
     the rows the generic engine would. This shadows the earlier q
     (which only ran the same-entity check) so Datascript.q callers
     get the full ladder; q_string keeps its previous binding. *)
  let rows_of_result = function
    | Query_relation rows -> rows
    | Query_collection values -> List.map (fun value -> [ value ]) values
    | Query_scalar (Some value) -> [ [ value ] ]
    | Query_scalar None -> []
    | Query_tuple (Some row) -> [ row ]
    | Query_tuple None -> []
    | _ -> []

  let q_rows ?inputs db query =
    match simple_same_entity_constant_rows ?inputs db query with
    | Some rows -> rows
    | None ->
      (match inputs with
       | Some inputs ->
         let consume_rules = query.rules = [] in
         let provided = List.length inputs + 1 in
         let required =
           List.filter (Query_impl.query_input_consumes_argument ~consume_rules) query.inputs
           |> List.length
           |> ( + ) 1
         in
         if provided <> required then Query_impl.q query_context ~inputs db query
         else
         let resolve =
           match scalar_input_bindings db query inputs with
           | Some bindings ->
             Some (fun var -> Option.bind (List.assoc_opt var bindings) value_of_query_result)
           | None -> None
         in
         let coll = coll_input_bindings query inputs in
         (match bound_entity_required_pull_relation db inputs query with
          | Some result -> rows_of_result result
          | None ->
         (match title_includes_rule_relation db inputs query with
          | Some result -> rows_of_result result
          | None ->
         (match bounded_timestamp_pull_relation db inputs query with
          | Some result -> rows_of_result result
          | None ->
         (match exact_title_pull_collection db inputs query with
          | Some result -> rows_of_result result
          | None ->
         (match exact_title_scalar_query db inputs query with
          | Some result -> rows_of_result result
          | None ->
         (match simple_attr_entity_collection db ?resolve ?coll query with
          | Some result -> rows_of_result result
          | None ->
         (match simple_attr_entity_pull_collection db ?resolve ?coll query with
          | Some result -> rows_of_result result
          | None ->
         (match simple_attr_entity_relation db ?resolve ?coll query with
          | Some result -> rows_of_result result
          | None ->
         (match simple_attr_entity_scalar db ?resolve ?coll query with
          | Some result -> rows_of_result result
          | None -> Query_impl.q query_context ~inputs db query)))))))))
       | None ->
         (match simple_attr_entity_pull_collection db query with
          | Some result -> rows_of_result result
          | None ->
         (match simple_attr_entity_relation db query with
          | Some result -> rows_of_result result
          | None ->
         (match ref_target_pull_relation db query with
          | Some result -> rows_of_result result
          | None ->
         (match simple_attr_entity_collection db query with
          | Some result -> rows_of_result result
          | None ->
         (match simple_attr_entity_scalar db query with
          | Some result -> rows_of_result result
          | None -> Query_impl.q query_context db query))))))

  let q ?inputs db query =
    Query_timeout.with_query query (q_rows ?inputs db)

  let q_return ?inputs db return query =
    Query_timeout.with_query query (q_return_raw ?inputs db return)

  let q_return_string ?inputs db input =
    let return, query = parse_query_return_string_with_pull_context ~default_pull_db:db input in
    q_return ?inputs db return query

  let labels_of_return_map = function
    | Return_keys labels -> List.map (fun label -> Keyword label) labels
    | Return_syms labels -> List.map (fun label -> Symbol label) labels
    | Return_strs labels -> List.map (fun label -> String label) labels

  let map_query_row labels row =
    if List.length labels <> List.length row then
      invalid_arg "return map labels must match find count";
    List.combine labels row |> List.sort (fun (left, _) (right, _) -> compare_value left right)

  let q_return_map_raw ?inputs db return return_map query =
    let labels = labels_of_return_map return_map in
    let rows = q_rows ?inputs db query in
    match return with
    | Return_relation ->
      rows
      |> List.map (map_query_row labels)
      |> fun rows -> Query_relation_maps rows
    | Return_tuple ->
      List.nth_opt rows 0
      |> Option.map (map_query_row labels)
      |> fun row -> Query_tuple_map row
    | Return_collection | Return_scalar ->
      invalid_arg "return maps require relation or tuple query returns"

  let q_return_map ?inputs db return return_map query =
    Query_timeout.with_query query (q_return_map_raw ?inputs db return return_map)

  let q_return_map_string ?inputs db input =
    let return, return_map, query =
      parse_query_return_map_string_with_pull_context ~default_pull_db:db input
    in
    match return_map with
    | Some return_map -> q_return_map ?inputs db return return_map query
    | None -> q_return ?inputs db return query
  let return_map_label_count = Query_impl.return_map_label_count
  let return_map_name = Query_impl.return_map_name
  let validate_query_return_map = Query_impl.validate_query_return_map
  let has_aggregates = Query_impl.has_aggregates
  let collect_find_vars = Query_impl.collect_find_vars
  let group_by_key = Query_impl.group_by_key
  let grouping_vars_of_find = Query_impl.grouping_vars_of_find
  let aggregate_amount_value = Query_impl.aggregate_amount_value
  let resolve_dynamic_aggregate = Query_impl.resolve_dynamic_aggregate
  let aggregate_param_vars = Query_impl.aggregate_param_vars
  let aggregate_callable_vars = Query_impl.aggregate_callable_vars
  let split_aggregate_terms = Query_impl.split_aggregate_terms
  let aggregate_input_values = Query_impl.aggregate_input_values
  let resolve_callable_name = Query_impl.resolve_callable_name
  let callable_predicate = Query_impl.callable_predicate
  let callable_function = Query_impl.callable_function
  let callable_aggregate = Query_impl.callable_aggregate
  let has_callable = Query_impl.has_callable
  let alias_callable = Query_impl.alias_callable
  let resolve_callable_aggregate = Query_impl.resolve_callable_aggregate
  let result_of_datom_e = Query_impl.result_of_datom_e
  let result_of_datom_a = Query_impl.result_of_datom_a
  let result_of_datom_v = Query_impl.result_of_datom_v
  let result_of_datom_tx = Query_impl.result_of_datom_tx
  let result_of_datom_op = Query_impl.result_of_datom_op
  let result_of_ref = Query_impl.result_of_ref
  let entity_id_of_resolved_query_result = Query_impl.entity_id_of_resolved_query_result
  let resolved_query_result = Query_impl.resolved_query_result
  let lookup_ref_entity_id_of_value = Query_impl.lookup_ref_entity_id_of_value
  let query_result_entity_id = Query_impl.query_result_entity_id
  let query_results_equivalent = Query_impl.query_results_equivalent
  let bind_var = Query_impl.bind_var
  let result_matches_entity = Query_impl.result_matches_entity
  let match_query_term = Query_impl.match_query_term
  let match_value_term_for_datom_attr = Query_impl.match_value_term_for_datom_attr
  let match_pattern_clause = Query_impl.match_pattern_clause
  let match_pattern_tx_clause = Query_impl.match_pattern_tx_clause
  let eval_query_term = Query_impl.eval_query_term
  let collect_query_terms = Query_impl.collect_query_terms
  let collect_query_terms_exn = Query_impl.collect_query_terms_exn
  let query_term_entity_id = Query_impl.query_term_entity_id
  let source = Query_impl.source
  let sources_with_root_default = Query_impl.sources_with_root_default
  let source_db = Query_impl.source_db
  let query_source_db = Query_impl.query_source_db
  let match_relation_row = Query_impl.match_relation_row
  let match_query_source_pattern = Query_impl.match_query_source_pattern
  let match_source_pattern = Query_impl.match_source_pattern
  let match_relation_source_pattern = Query_impl.match_relation_source_pattern
  let eval_query_term_with_sources = Query_impl.eval_query_term_with_sources
  let collect_dynamic_query_terms_exn = Query_impl.collect_dynamic_query_terms_exn
  let aggregate_extra_args = Query_impl.aggregate_extra_args
  let aggregate_values = Query_impl.aggregate_values
  let query_callables_of_inputs = Query_impl.query_callables_of_inputs
  let query_rules_of_inputs = Query_impl.query_rules_of_inputs
  let matching_rules = Query_impl.matching_rules
  let matching_rules_exn = Query_impl.matching_rules_exn
  let project_binding = Query_impl.project_binding
  let rule_invocation_callables = Query_impl.rule_invocation_callables
  let vars_of_query_term = Query_impl.vars_of_query_term
  let vars_of_query_terms = Query_impl.vars_of_query_terms
  let vars_of_clause = Query_impl.vars_of_clause
  let named_source = Query_impl.named_source
  let sources_of_query_term = Query_impl.sources_of_query_term
  let sources_of_query_terms = Query_impl.sources_of_query_terms
  let sources_of_optional_query_term = Query_impl.sources_of_optional_query_term
  let sources_of_clause = Query_impl.sources_of_clause
  let sources_of_find_spec = Query_impl.sources_of_find_spec
  let has_rule_clause = Query_impl.has_rule_clause
  let rule_names = Query_impl.rule_names
  let resolve_dynamic_rule_clause = Query_impl.resolve_dynamic_rule_clause
  let resolve_dynamic_rule = Query_impl.resolve_dynamic_rule
  let find_spec_uses_default_source = Query_impl.find_spec_uses_default_source
  let clause_uses_default_source = Query_impl.clause_uses_default_source
  let infer_default_inputs = Query_impl.infer_default_inputs
  let query_term_vars = Query_impl.query_term_vars
  let vars_of_find_spec = Query_impl.vars_of_find_spec
  let vars_of_input_binding = Query_impl.vars_of_input_binding
  let vars_of_input = Query_impl.vars_of_input
  let source_of_input = Query_impl.source_of_input
  let ensure_distinct_input_vars = Query_impl.ensure_distinct_input_vars
  let ensure_distinct_input_sources = Query_impl.ensure_distinct_input_sources
  let format_query_vars = Query_impl.format_query_vars
  let format_source_vars = Query_impl.format_source_vars
  let validate_query = Query_impl.validate_query
  let query_input_var_label = Query_impl.query_input_var_label
  let query_term_string = Query_impl.query_term_string
  let query_output_var_string = Query_impl.query_output_var_string
  let query_output_binding_string = Query_impl.query_output_binding_string
  let query_call_string = Query_impl.query_call_string
  let numeric_predicate_symbol = Query_impl.numeric_predicate_symbol
  let arithmetic_op_symbol = Query_impl.arithmetic_op_symbol
  let query_clause_string = Query_impl.query_clause_string
  let query_not_clause_string = Query_impl.query_not_clause_string
  let query_or_clause_string = Query_impl.query_or_clause_string
  let query_or_join_vars_string = Query_impl.query_or_join_vars_string
  let query_or_join_clause_string = Query_impl.query_or_join_clause_string
  let query_var_set_string = Query_impl.query_var_set_string
  let query_var_sets_string = Query_impl.query_var_sets_string
  let unbound_vars_of_terms = Query_impl.unbound_vars_of_terms
  let ensure_query_terms_bound = Query_impl.ensure_query_terms_bound
  let ensure_not_has_outer_binding = Query_impl.ensure_not_has_outer_binding
  let vars_of_branch = Query_impl.vars_of_branch
  let free_vars_of_branch = Query_impl.free_vars_of_branch
  let ensure_or_branch_vars_match = Query_impl.ensure_or_branch_vars_match
  let ensure_join_vars_bound = Query_impl.ensure_join_vars_bound
  let ensure_join_vars_bound_in_clause = Query_impl.ensure_join_vars_bound_in_clause
  let ensure_or_join_branches_cover_listed_vars = Query_impl.ensure_or_join_branches_cover_listed_vars
  let clause_calls_rule = Query_impl.clause_calls_rule
  let matching_rules_for_call = Query_impl.matching_rules_for_call
  let query_input_binding_string = Query_impl.query_input_binding_string
  let query_input_decl_binding_string = Query_impl.query_input_decl_binding_string
  let query_input_binding_label = Query_impl.query_input_binding_label
  let query_input_consumes_argument = Query_impl.query_input_consumes_argument
  let values_of_collection_result = Query_impl.values_of_collection_result
  let row_of_collection_result = Query_impl.row_of_collection_result
  let row_of_scalar_sequence = Query_impl.row_of_scalar_sequence
  let rows_of_map_entries = Query_impl.rows_of_map_entries
  let bind_relation_row = Query_impl.bind_relation_row
  let resolve_query_input_row = Query_impl.resolve_query_input_row
  let collection_values_of_input = Query_impl.collection_values_of_input
  let row_values_of_input = Query_impl.row_values_of_input
  let eval_ground_term_tuple = Query_impl.eval_ground_term_tuple
  let eval_ground_term_relation = Query_impl.eval_ground_term_relation
  let bind_input_binding = Query_impl.bind_input_binding
  let bind_nested_input_tuple = Query_impl.bind_nested_input_tuple
  let apply_query_input = Query_impl.apply_query_input
  let bind_query_inputs = Query_impl.bind_query_inputs
end

let q = Query.q
let q_string = Query.q_string
let q_with = Query.q_with
let q_with_string = Query.q_with_string
let q_sources = Query.q_sources
let q_sources_string = Query.q_sources_string
let q_return = Query.q_return
let q_return_string = Query.q_return_string
let q_return_map = Query.q_return_map
let q_return_map_string = Query.q_return_map_string

let db_datoms = datoms
let db_fold_datoms = fold_datoms
let db_datoms_ref = datoms_ref
let db_find_datom = find_datom
let db_find_datom_ref = find_datom_ref
let db_seek_datoms = seek_datoms
let db_seek_datoms_ref = seek_datoms_ref
let db_rseek_datoms = rseek_datoms
let db_rseek_datoms_ref = rseek_datoms_ref
let db_index_range = index_range

module Db = struct
  include Db_impl

  let datoms = db_datoms
  let fold_datoms = db_fold_datoms
  let datoms_ref = db_datoms_ref
  let find_datom = db_find_datom
  let find_datom_ref = db_find_datom_ref
  let seek_datoms = db_seek_datoms
  let seek_datoms_ref = db_seek_datoms_ref
  let rseek_datoms = db_rseek_datoms
  let rseek_datoms_ref = db_rseek_datoms_ref
  let index_range = db_index_range
end
