open Datascript_types

let validate_schema schema =
  let is_tuple_attr attr =
    match List.assoc_opt attr schema with
    | Some { tuple_attrs = Some _; _ } -> true
    | _ -> false
  in
  let is_many_attr attr =
    match List.assoc_opt attr schema with
    | Some { cardinality = Many; _ } -> true
    | _ -> false
  in
  List.iter
    (fun (attr, spec) ->
      if spec.is_component && spec.value_type <> Some RefType then
        invalid_arg ("component attribute requires ref value type: " ^ attr);
      if spec.value_type = Some TupleType && spec.tuple_attrs = None && spec.tuple_types = None then
        invalid_arg ("tuple value type requires tuple attrs or tuple types: " ^ attr);
      (match spec.tuple_types with
       | Some [] -> invalid_arg ("tuple types cannot be empty: " ^ attr)
       | _ -> ());
      match spec.tuple_attrs with
      | None -> ()
      | Some [] -> invalid_arg ("tuple attrs cannot be empty: " ^ attr)
      | Some source_attrs ->
        if spec.cardinality = Many then
          invalid_arg ("tuple attrs must be cardinality one: " ^ attr);
        List.iter
          (fun source_attr ->
            if is_tuple_attr source_attr then
              invalid_arg ("tuple attrs cannot depend on another tuple attr: " ^ attr);
            if is_many_attr source_attr then
              invalid_arg ("tuple attrs cannot depend on cardinality many attr: " ^ attr))
          source_attrs)
    schema;
  schema

let schema_attr_by_name schema attr = List.assoc_opt attr schema

let schema_attr_is_ref schema attr =
  match schema_attr_by_name schema attr with
  | Some { value_type = Some RefType; _ } -> true
  | _ -> false

let schema_attr_is_tuple = function
  | Some { tuple_attrs = Some _; _ } -> true
  | _ -> false

(* Schema assoc lists are immutable, so physical equality on the list is a
   valid staleness check: any schema update produces a new list (same trick
   as Schema_access.schema_attr).  This runs once per index datom insert, so
   the per-schema result is precomputed for every attr instead of scanned. *)
let avet_tbl_schema : schema ref = ref []
let avet_tbl : (attr, bool) Hashtbl.t ref = ref (Hashtbl.create 0)

let schema_attr_is_avet_accessible schema attr =
  if attr = "db/ident" then true
  else begin
    if not (schema == !avet_tbl_schema) then begin
      let tbl = Hashtbl.create (List.length schema) in
      List.iter
        (fun (attr, spec) ->
          if not (Hashtbl.mem tbl attr) then
            Hashtbl.add tbl attr
              (schema_attr_is_tuple (Some spec)
               ||
               match spec with
               | { value_type = Some RefType; _ }
               | { unique = Some _; _ }
               | { indexed = true; _ } -> true
               | _ -> false))
        schema;
      avet_tbl := tbl;
      avet_tbl_schema := schema
    end;
    Option.value (Hashtbl.find_opt !avet_tbl attr) ~default:false
  end

let schema_has_no_history schema attr =
  match List.assoc_opt attr schema with
  | Some { no_history = true; _ } -> true
  | _ -> false

let default_schema_attr =
  { cardinality = One
  ; unique = None
  ; indexed = false
  ; is_component = false
  ; no_history = false
  ; doc = None
  ; value_type = None
  ; tuple_attrs = None
  ; tuple_types = None
  }

let schema_keyword_values datoms e attr =
  datoms
  |> List.filter_map (fun d ->
    match d.e = e, d.a = attr, d.v with
    | true, true, Keyword value -> Some value
    | _ -> None)
  |> List.rev

let schema_bool_value datoms e attr =
  datoms
  |> List.find_map (fun d ->
    match d.e = e, d.a = attr, d.v with
    | true, true, Bool value -> Some value
    | _ -> None)

let schema_string_value datoms e attr =
  datoms
  |> List.find_map (fun d ->
    match d.e = e, d.a = attr, d.v with
    | true, true, String value -> Some value
    | _ -> None)

let schema_keyword_value datoms e attr =
  match schema_keyword_values datoms e attr with
  | value :: _ -> Some value
  | [] -> None

let is_db_namespace_ident ident =
  String.length ident >= 3 && String.sub ident 0 3 = "db/"

let schema_fields =
  [ "db/cardinality"
  ; "db/valueType"
  ; "db/type"
  ; "db/unique"
  ; "db/index"
  ; "db/isComponent"
  ; "db/noHistory"
  ; "db/doc"
  ; "db/tupleAttrs"
  ; "db/tupleTypes"
  ]

let schema_field_removed removed_fields attr field =
  List.mem (attr, field) removed_fields

let schema_value_type_removed removed_fields attr =
  schema_field_removed removed_fields attr "db/valueType"
  || schema_field_removed removed_fields attr "db/type"

let value_type_of_schema_keyword = function
  | "db.type/ref" -> RefType
  | "db.type/tuple" -> TupleType
  | "db.type/string" -> StringType
  | "db.type/keyword" -> KeywordType
  | "db.type/number" -> NumberType
  | "db.type/uuid" -> UuidType
  | "db.type/instant" -> InstantType
  | value -> invalid_arg ("unknown schema value type: " ^ value)

let schema_attr_from_datoms
      ?(strict = true)
      ?(ignored_schema_entities = [])
      ?(removed_fields = [])
      current
      datoms
      e
  =
  let ident = schema_keyword_value datoms e "db/ident" in
  let has_schema_fields =
    List.exists
      (fun d ->
        d.e = e && List.mem d.a schema_fields)
      datoms
  in
  if has_schema_fields then begin
    (match ident with
     | Some ident when is_db_namespace_ident ident ->
       if strict then invalid_arg "schema transaction cannot install db namespace attrs"
     | _ -> ());
    let has_attr attr = List.exists (fun d -> d.e = e && d.a = attr) datoms in
    if has_attr "db/cardinality" || has_attr "db/valueType" || has_attr "db/type" then
      match ident, schema_keyword_value datoms e "db/cardinality" with
      | Some _, Some _ -> ()
      | None, _ when List.mem e ignored_schema_entities -> ()
      | _ ->
        if strict then invalid_arg "incomplete schema transaction attributes"
  end;
  match ident, has_schema_fields with
  | Some attr, true ->
    let base =
      match List.assoc_opt attr current with
      | Some spec -> spec
      | None -> default_schema_attr
    in
    let unique_removed = schema_field_removed removed_fields attr "db/unique" in
    let base =
      { cardinality =
          (if schema_field_removed removed_fields attr "db/cardinality" then
             default_schema_attr.cardinality
           else
             base.cardinality)
      ; value_type =
          (if schema_value_type_removed removed_fields attr then
             default_schema_attr.value_type
           else
             base.value_type)
      ; unique =
          (if unique_removed then
             default_schema_attr.unique
           else
             base.unique)
      ; indexed =
          (if
             schema_field_removed removed_fields attr "db/index"
             || (unique_removed && schema_bool_value datoms e "db/index" = None)
           then
             default_schema_attr.indexed
           else
             base.indexed)
      ; is_component =
          (if schema_field_removed removed_fields attr "db/isComponent" then
             default_schema_attr.is_component
           else
             base.is_component)
      ; no_history =
          (if schema_field_removed removed_fields attr "db/noHistory" then
             default_schema_attr.no_history
           else
             base.no_history)
      ; doc =
          (if schema_field_removed removed_fields attr "db/doc" then
             default_schema_attr.doc
           else
             base.doc)
      ; tuple_attrs =
          (if schema_field_removed removed_fields attr "db/tupleAttrs" then
             default_schema_attr.tuple_attrs
           else
             base.tuple_attrs)
      ; tuple_types =
          (if schema_field_removed removed_fields attr "db/tupleTypes" then
             default_schema_attr.tuple_types
           else
             base.tuple_types)
      }
    in
    let unique =
      match schema_keyword_value datoms e "db/unique" with
      | Some "db.unique/identity" -> Some Identity
      | Some "db.unique/value" -> Some Value
      | _ -> base.unique
    in
    let spec =
      { cardinality =
          (match schema_keyword_value datoms e "db/cardinality" with
           | Some "db.cardinality/many" -> Many
           | Some "db.cardinality/one" -> One
           | _ -> base.cardinality)
      ; value_type =
          (match
             match schema_keyword_value datoms e "db/valueType" with
             | Some _ as value_type -> value_type
             | None -> schema_keyword_value datoms e "db/type"
           with
           | Some value -> Some (value_type_of_schema_keyword value)
           | _ -> base.value_type)
      ; unique
      ; indexed =
          (match schema_bool_value datoms e "db/index" with
           | Some value -> value
           | None -> base.indexed || Option.is_some unique)
      ; is_component =
          (match schema_bool_value datoms e "db/isComponent" with
           | Some value -> value
           | None -> base.is_component)
      ; no_history =
          (match schema_bool_value datoms e "db/noHistory" with
           | Some value -> value
           | None -> base.no_history)
      ; doc =
          (match schema_string_value datoms e "db/doc" with
           | Some value -> Some value
           | None -> base.doc)
      ; tuple_attrs =
          (match schema_keyword_values datoms e "db/tupleAttrs" with
           | [] -> base.tuple_attrs
           | attrs -> Some attrs)
      ; tuple_types =
          (match schema_keyword_values datoms e "db/tupleTypes" with
           | [] -> base.tuple_types
           | types -> Some (List.map value_type_of_schema_keyword types))
      }
    in
    Some (attr, spec)
  | _ -> None

let schema_idents_from_datoms datoms =
  datoms
  |> List.filter_map (fun d ->
    match d.a, d.v with
    | "db/ident", Keyword ident -> Some ident
    | _ -> None)
  |> List.sort_uniq compare

let replace_schema_attr schema (attr, spec) =
  let schema = List.remove_assoc attr schema in
  schema @ [ attr, spec ]

(* counts datoms folded by schema_from_transaction_datoms; tests use it to
   prove mid-tx refreshes stay linear in the number of schema datoms *)
let folded_datoms = ref 0

let schema_from_transaction_datoms
      ?(strict = true)
      ?(validate = true)
      ?(removed_attrs = [])
      ?(removed_fields = [])
      ?(ignored_schema_entities = [])
      ?removed_field_attrs
      current
      datoms
  =
  folded_datoms := !folded_datoms + List.length datoms;
  let no_schema_inputs =
    datoms = [] && removed_attrs = [] && removed_fields = []
    && (match removed_field_attrs with None | Some [] -> true | Some _ -> false)
  in
  if no_schema_inputs then
    (* Ordinary transactions carry no schema datoms. Returning the immutable
       assoc list unchanged preserves physical schema identity, so the
       memoized attr lookup does not rebuild its table once per transaction. *)
    (if validate then validate_schema current else current)
  else
  let schema =
    (* Re-derive only attrs whose entities carry schema-field datoms in
       this tx (or had fields retracted); upstream update-schema merges
       per-datom, so an entity that only asserts its :db/ident keeps any
       existing schema entry. *)
    let entities_with_schema_fields =
      datoms
      |> List.filter_map (fun d -> if List.mem d.a schema_fields then Some d.e else None)
      |> List.sort_uniq compare
    in
    (* removed_field_attrs defaults to the fields retracted in this call;
       incremental refreshes pass only the fields retracted since the last
       refresh so cumulative retractions cannot strip attrs re-added by
       earlier batches *)
    let removed_field_attrs =
      match removed_field_attrs with
      | Some attrs -> attrs
      | None -> List.map fst removed_fields
    in
    let described_attrs =
      List.sort_uniq compare
        (removed_attrs
         @ removed_field_attrs
         @ schema_idents_from_datoms
             (List.filter (fun d -> List.mem d.e entities_with_schema_fields) datoms))
    in
    List.filter (fun (attr, _) -> not (List.mem attr described_attrs)) current
  in
  (* schema_attr_from_datoms only reads datoms of the entity it is
     asked about, so group once and compute each entity's entry once —
     the fold over every datom was O(n^2). Entities are visited in
     last-occurrence order so replace_schema_attr lands each entry at
     the same position the per-datom fold produced. *)
  let by_entity = Hashtbl.create 64 in
  List.iteri
    (fun i d ->
      match Hashtbl.find_opt by_entity d.e with
      | Some (ds, _) -> Hashtbl.replace by_entity d.e (d :: ds, i)
      | None -> Hashtbl.replace by_entity d.e ([ d ], i))
    datoms;
  let entities =
    Hashtbl.fold (fun e (_, last) acc -> (e, last) :: acc) by_entity []
    |> List.sort (fun (_, a) (_, b) -> compare a b)
  in
  List.fold_left
    (fun schema (e, _) ->
      let entity_datoms = List.rev (fst (Hashtbl.find by_entity e)) in
      match
        schema_attr_from_datoms
          ~strict
          ~ignored_schema_entities
          ~removed_fields
          current
          entity_datoms
          e
      with
      | Some entry -> replace_schema_attr schema entry
      | None -> schema)
    schema
    entities
  |> fun schema -> if validate then validate_schema schema else schema


let split_namespaced_attr attr =
  match String.index_opt attr '/' with
  | None -> None, attr
  | Some index ->
    let namespace = String.sub attr 0 index in
    let name = String.sub attr (index + 1) (String.length attr - index - 1) in
    Some namespace, name

let join_namespaced_attr namespace name =
  match namespace with
  | None -> name
  | Some namespace -> namespace ^ "/" ^ name

let rec reverse_ref_name_start attr len i =
  if i >= len then 0
  else if attr.[i] = '/' then i + 1
  else reverse_ref_name_start attr len (i + 1)

let is_reverse_ref attr =
  let len = String.length attr in
  let start = reverse_ref_name_start attr len 0 in
  len > start && attr.[start] = '_'

let reverse_ref attr =
  let namespace, name = split_namespaced_attr attr in
  if is_reverse_ref attr then
    join_namespaced_attr namespace (String.sub name 1 (String.length name - 1))
  else
    join_namespaced_attr namespace ("_" ^ name)
