open Datascript_types

(* Schema assoc lists are immutable, so physical equality on the list is a
   valid staleness check: any schema update produces a new list. *)
let last_schema : schema ref = ref []
let last_tbl = ref (Hashtbl.create 0)

let schema_tbl db =
  if not (db.schema == !last_schema) then (
    let tbl = Hashtbl.create (List.length db.schema) in
    List.iter
      (fun (attr, schema_attr) ->
        if not (Hashtbl.mem tbl attr) then Hashtbl.add tbl attr schema_attr)
      db.schema;
    last_tbl := tbl;
    last_schema := db.schema);
  !last_tbl

let schema_attr db attr = Hashtbl.find_opt (schema_tbl db) attr
  
  let ident_attr = "db/ident"
  
  let cardinality db attr =
    if attr = "db/tupleAttrs" || attr = "db/tupleTypes" then Many
    else
      try (Hashtbl.find (schema_tbl db) attr).cardinality
      with Not_found -> One
  
  let is_unique_identity db attr =
    attr = ident_attr
    ||
    try
      match (Hashtbl.find (schema_tbl db) attr).unique with
      | Some Identity -> true
      | _ -> false
    with Not_found -> false
  
  let is_unique db attr =
    attr = ident_attr
    ||
    try
      match (Hashtbl.find (schema_tbl db) attr).unique with
      | Some _ -> true
      | _ -> false
    with Not_found -> false
  
  let tuple_attrs db attr =
    try (Hashtbl.find (schema_tbl db) attr).tuple_attrs
    with Not_found -> None
  
  let is_tuple_attr db attr = Option.is_some (tuple_attrs db attr)
  
  let is_indexed db attr =
    attr = ident_attr
    ||
    is_tuple_attr db attr
    ||
    try (Hashtbl.find (schema_tbl db) attr).indexed
    with Not_found -> false
  
  let is_component db attr =
    try (Hashtbl.find (schema_tbl db) attr).is_component
    with Not_found -> false
  
  let is_ref_attr db attr =
    try
      match (Hashtbl.find (schema_tbl db) attr).value_type with
      | Some RefType -> true
      | _ -> false
    with Not_found -> false
  
  let tuple_attrs_for_source db source_attr =
    db.schema
    |> List.filter_map (fun (attr, schema_attr) ->
      match schema_attr.tuple_attrs with
      | Some source_attrs when List.mem source_attr source_attrs -> Some (attr, source_attrs)
      | _ -> None)
  
