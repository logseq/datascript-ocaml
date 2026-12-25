module Ds = Datascript
module Transit = Transit_native.Transit.Json

open Ds

let schema_attr_default : Ds.schema_attr =
  {
    cardinality = One;
    unique = None;
    indexed = false;
    is_component = false;
    no_history = false;
    doc = None;
    value_type = None;
    tuple_attrs = None;
    tuple_types = None;
  }

let string_of_transit_key = function
  | Transit.Keyword value | Transit.String value -> Some value
  | _ -> None

let keyword_of_transit = function
  | Transit.Keyword value -> Some value
  | _ -> None

let bool_of_transit = function Transit.Bool value -> Some value | _ -> None

let string_of_transit = function
  | Transit.String value -> Some value
  | _ -> None

let int_of_transit_value = function
  | Transit.Int value -> Some value
  | Transit.Int64 value ->
      if
        Int64.compare value (Int64.of_int min_int) >= 0
        && Int64.compare value (Int64.of_int max_int) <= 0
      then Some (Int64.to_int value)
      else None
  | _ -> None

let lookup_transit_key key entries =
  List.find_map
    (fun (entry_key, value) ->
      match string_of_transit_key entry_key with
      | Some entry_key when String.equal entry_key key -> Some value
      | _ -> None)
    entries

let transit_of_cardinality = function
  | One -> Transit.Keyword "db.cardinality/one"
  | Many -> Transit.Keyword "db.cardinality/many"

let cardinality_of_transit = function
  | Transit.Keyword "db.cardinality/many" -> Many
  | Transit.Keyword "db.cardinality/one" -> One
  | _ -> One

let transit_of_unique = function
  | Value -> Transit.Keyword "db.unique/value"
  | Identity -> Transit.Keyword "db.unique/identity"

let unique_of_transit = function
  | Transit.Keyword "db.unique/value" -> Some Value
  | Transit.Keyword "db.unique/identity" -> Some Identity
  | _ -> None

let transit_of_value_type = function
  | RefType -> Transit.Keyword "db.type/ref"
  | StringType -> Transit.Keyword "db.type/string"
  | KeywordType -> Transit.Keyword "db.type/keyword"
  | NumberType -> Transit.Keyword "db.type/number"
  | UuidType -> Transit.Keyword "db.type/uuid"
  | InstantType -> Transit.Keyword "db.type/instant"
  | TupleType -> Transit.Keyword "db.type/tuple"

let value_type_of_transit = function
  | Transit.Keyword "db.type/ref" -> Some RefType
  | Transit.Keyword "db.type/string" -> Some StringType
  | Transit.Keyword "db.type/keyword" -> Some KeywordType
  | Transit.Keyword "db.type/number" -> Some NumberType
  | Transit.Keyword "db.type/uuid" -> Some UuidType
  | Transit.Keyword "db.type/instant" -> Some InstantType
  | Transit.Keyword "db.type/tuple" -> Some TupleType
  | _ -> None

let address_to_transit address = Transit.String address

let address_of_transit label = function
  | Transit.String address -> address
  | Transit.Int address -> string_of_int address
  | Transit.Int64 address -> Int64.to_string address
  | _ -> invalid_arg (label ^ " must be a storage address")

let transit_of_tuple_attrs attrs =
  Transit.Array (List.map (fun attr -> Transit.Keyword attr) attrs)

let transit_of_tuple_types types =
  Transit.Array (List.map transit_of_value_type types)

let schema_attr_to_transit ~ident_backed attr ident =
  let entries = ref [] in
  let add key value = entries := (Transit.Keyword key, value) :: !entries in
  (match attr.cardinality with
  | One -> ()
  | Many -> add "db/cardinality" (transit_of_cardinality attr.cardinality));
  Option.iter (fun unique -> add "db/unique" (transit_of_unique unique)) attr.unique;
  if attr.indexed then add "db/index" (Transit.Bool true);
  if attr.is_component then add "db/isComponent" (Transit.Bool true);
  if attr.no_history then add "db/noHistory" (Transit.Bool true);
  Option.iter (fun doc -> add "db/doc" (Transit.String doc)) attr.doc;
  Option.iter
    (fun value_type -> add "db/valueType" (transit_of_value_type value_type))
    attr.value_type;
  Option.iter (fun attrs -> add "db/tupleAttrs" (transit_of_tuple_attrs attrs)) attr.tuple_attrs;
  Option.iter (fun types -> add "db/tupleTypes" (transit_of_tuple_types types)) attr.tuple_types;
  (* cljs update-schema merges {:db/ident ident} into the attr's spec map *)
  if ident_backed then add "db/ident" (Transit.Keyword ident);
  Transit.Map (List.rev !entries)

let schema_to_transit ?(eids = []) schema =
  Transit.Map
    (List.map
       (fun (attr, schema_attr) ->
         ( Transit.Keyword attr
         , schema_attr_to_transit
             ~ident_backed:(List.exists (fun (_, ident) -> String.equal ident attr) eids)
             schema_attr
             attr ))
       schema
     @ List.map (fun (eid, ident) -> (Transit.Int eid, Transit.Keyword ident)) eids)

let tuple_attrs_of_transit = function
  | Transit.Array values | Transit.List values -> Some (List.filter_map keyword_of_transit values)
  | _ -> None

let tuple_types_of_transit = function
  | Transit.Array values | Transit.List values ->
      let types = List.filter_map value_type_of_transit values in
      if List.length types = List.length values then Some types else None
  | _ -> None

let schema_attr_of_transit = function
  | Transit.Map props ->
      List.fold_left
        (fun schema (key, value) ->
          match keyword_of_transit key with
          | Some "db/cardinality" -> { schema with cardinality = cardinality_of_transit value }
          | Some "db/unique" -> { schema with unique = unique_of_transit value }
          | Some "db/index" ->
              { schema with indexed = Option.value (bool_of_transit value) ~default:false }
          | Some "db/isComponent" ->
              { schema with is_component = Option.value (bool_of_transit value) ~default:false }
          | Some "db/noHistory" ->
              { schema with no_history = Option.value (bool_of_transit value) ~default:false }
          | Some "db/doc" -> { schema with doc = string_of_transit value }
          | Some "db/valueType" -> { schema with value_type = value_type_of_transit value }
          | Some "db/tupleAttrs" -> { schema with tuple_attrs = tuple_attrs_of_transit value }
          | Some "db/tupleTypes" -> { schema with tuple_types = tuple_types_of_transit value }
          | Some _ | None -> schema)
        schema_attr_default props
  | _ -> schema_attr_default

let schema_of_transit = function
  | Transit.Map entries ->
      List.filter_map
        (fun (attr, schema_attr) ->
          match keyword_of_transit attr with
          | Some attr -> Some (attr, schema_attr_of_transit schema_attr)
          | None -> None)
        entries
  | _ -> []

let schema_eids_of_transit = function
  | Transit.Map entries ->
      List.filter_map
        (fun (key, value) ->
          match int_of_transit_value key, keyword_of_transit value with
          | Some eid, Some ident -> Some (eid, ident)
          | _ -> None)
        entries
  | _ -> []

let rec value_to_transit = function
  | Ds.Nil -> Transit.Null
  | Int64 value -> Transit.Int64 value
  | Float value -> Transit.Float value
  | String value -> Transit.String value
  | Symbol value -> Transit.Symbol value
  | Bool value -> Transit.Bool value
  | Keyword value -> Transit.Keyword value
  | Uuid value -> Transit.Uuid value
  | Instant value -> Transit.Date value
  | Regex value -> Transit.Tagged ("regex", Transit.String value)
  | Ref entity_id -> Transit.Int entity_id
  | List values -> Transit.List (List.map value_to_transit values)
  | Vector values -> Transit.Array (List.map value_to_transit values)
  | Map entries ->
      Transit.Map (List.map (fun (key, value) -> (value_to_transit key, value_to_transit value)) entries)
  | Set values -> Transit.Set (List.map value_to_transit values)
  | Tuple values ->
      Transit.Array
        (List.map
           (function
             | None -> Transit.Null
             | Some value -> value_to_transit value)
           values)
  | TxRef -> Transit.Keyword "db/current-tx"
  | Ref_to _ -> invalid_arg "storage payload cannot contain unresolved refs"

let rec value_of_transit = function
  | Transit.Null -> Ds.Nil
  | Bool value -> Bool value
  | String value -> String value
  | Int value -> Int64 (Int64.of_int value)
  | Int64 value -> Int64 value
  | Float value -> Float value
  | Binary value -> String value
  | Big_decimal value -> Float (float_of_string value)
  | Big_int value -> Int64 (Int64.of_string value)
  | Date value -> Instant value
  | Uuid value -> Uuid value
  | Uri value -> String value
  | Keyword value -> Keyword value
  | Symbol value -> Symbol value
  | Array values -> Vector (List.map value_of_transit values)
  | Map entries -> Map (List.map (fun (key, value) -> (value_of_transit key, value_of_transit value)) entries)
  | Set values -> Set (List.map value_of_transit values)
  | List values -> List (List.map value_of_transit values)
  | Tagged ("datascript/uuid", Transit.String value) -> Uuid value
  | Tagged ("u", Transit.String value) -> Uuid value
  | Tagged ("m", Transit.Int value) -> Instant (Int64.of_int value)
  | Tagged ("m", Transit.Int64 value) -> Instant value
  | Tagged ("regex", Transit.String value) -> Regex value
  | Tagged (tag, value) -> Vector [ String tag; value_of_transit value ]

let datom_to_transit datom =
  let tx = if datom.Ds.added then datom.tx else -datom.tx in
  Transit.Array [ Transit.Int datom.e; Transit.Keyword datom.a; value_to_transit datom.v; Transit.Int tx ]

let int_of_transit label value =
  match int_of_transit_value value with
  | Some value -> value
  | None -> invalid_arg (label ^ " must be a Transit integer")

let datom_of_transit = function
  | Transit.Array [ entity; attr; value; tx ] ->
      let e = int_of_transit "datom entity" entity in
      let a =
        match keyword_of_transit attr with
        | Some attr -> attr
        | None -> invalid_arg "datom attr must be a Transit keyword"
      in
      let tx = int_of_transit "datom tx" tx in
      { Ds.e; a; v = value_of_transit value; tx = abs tx; added = tx >= 0 }
  | _ -> invalid_arg "storage datom must be [e a v tx]"

let datoms_to_transit datoms = Transit.Array (List.map datom_to_transit datoms)

let datoms_of_transit = function
  | Transit.Array datoms | Transit.List datoms -> List.map datom_of_transit datoms
  | _ -> invalid_arg "storage datoms must be a Transit array"

let int_array_to_transit values =
  Transit.Array (List.map (fun value -> Transit.Int value) (Array.to_list values))

let tx_array_to_transit values = int_array_to_transit values

let value_array_to_transit values =
  Transit.Array (List.map value_to_transit (Array.to_list values))

let bool_array_to_transit values =
  Transit.Array (List.map (fun value -> Transit.Bool value) (Array.to_list values))

let address_array_to_transit values =
  Transit.Array (List.map address_to_transit (Array.to_list values))

let columnar_ev_block_to_transit block =
  Transit.Map
    [ Transit.Keyword "kind", Transit.Keyword "columnar-ev"
    ; Transit.Keyword "entities", int_array_to_transit block.cev_entities
    ; Transit.Keyword "values", value_array_to_transit block.cev_values
    ; Transit.Keyword "txs", tx_array_to_transit block.cev_txs
    ; Transit.Keyword "added", bool_array_to_transit block.cev_added
    ]

let columnar_av_block_to_transit block =
  Transit.Map
    [ Transit.Keyword "kind", Transit.Keyword "columnar-av"
    ; Transit.Keyword "entities", int_array_to_transit block.cav_entities
    ; Transit.Keyword "values", value_array_to_transit block.cav_values
    ; Transit.Keyword "txs", tx_array_to_transit block.cav_txs
    ; Transit.Keyword "added", bool_array_to_transit block.cav_added
    ]

let columnar_table_to_transit table =
  Transit.Map
    [ Transit.Keyword "attr", Transit.Keyword table.storage_table_attr
    ; Transit.Keyword "rows", Transit.Int table.storage_table_rows
    ; Transit.Keyword "ev-blocks", address_array_to_transit table.storage_table_ev_blocks
    ; Transit.Keyword "ev-rows", int_array_to_transit table.storage_table_ev_rows
    ; Transit.Keyword "av-blocks",
      (match table.storage_table_av_blocks with
       | Some addresses -> address_array_to_transit addresses
       | None -> Transit.Null)
    ; Transit.Keyword "av-rows",
      (match table.storage_table_av_rows with
       | Some rows -> int_array_to_transit rows
       | None -> Transit.Null)
    ]

let storage_root_to_transit root =
  Transit.Map
    [ Transit.Keyword "schema", schema_to_transit ~eids:root.storage_schema_idents root.storage_schema
    ; Transit.Keyword "max-eid", Transit.Int root.storage_max_eid
    ; Transit.Keyword "max-tx", Transit.Int root.storage_max_tx
    ; Transit.Keyword "duplicate-datoms", datoms_to_transit root.storage_duplicate_datoms
    ; Transit.Keyword "max-addr", Transit.Int root.storage_max_addr
    ; Transit.Keyword "block-size", Transit.Int root.storage_block_size
    ; Transit.Keyword "tables", Transit.Array (List.map columnar_table_to_transit root.storage_columnar_tables)
    ]

let storage_tail_to_transit groups =
  Transit.Array (List.map (fun group -> datoms_to_transit group) groups)

let payload_to_transit = function
  | Ds.Storage_root root -> storage_root_to_transit root
  | Storage_ev_block block -> columnar_ev_block_to_transit block
  | Storage_av_block block -> columnar_av_block_to_transit block
  | Storage_tail groups -> storage_tail_to_transit groups

let require_key key entries =
  match lookup_transit_key key entries with
  | Some value -> value
  | None -> invalid_arg ("storage payload is missing :" ^ key)

let optional_datoms key entries =
  match lookup_transit_key key entries with
  | None -> []
  | Some value -> datoms_of_transit value

let int_array_of_transit label = function
  | Transit.Array values | Transit.List values ->
      Array.of_list (List.map (int_of_transit label) values)
  | _ -> invalid_arg (label ^ " must be a Transit array")

let value_array_of_transit label = function
  | Transit.Array values | Transit.List values ->
      Array.of_list (List.map value_of_transit values)
  | _ -> invalid_arg (label ^ " must be a Transit array")

let bool_array_of_transit label = function
  | Transit.Array values | Transit.List values ->
      Array.of_list
        (List.map
           (function
             | Transit.Bool value -> value
             | _ -> invalid_arg (label ^ " entries must be Transit booleans"))
           values)
  | _ -> invalid_arg (label ^ " must be a Transit array")

let added_array_of_transit entries rows =
  match lookup_transit_key "added" entries with
  | Some value -> bool_array_of_transit "columnar added flags" value
  | None -> Array.make rows true

let address_array_of_transit label = function
  | Transit.Array values | Transit.List values ->
      Array.of_list (List.map (address_of_transit label) values)
  | _ -> invalid_arg (label ^ " must be a Transit array")

let columnar_ev_block_of_transit entries =
  (let entities = int_array_of_transit "columnar EV entities" (require_key "entities" entries) in
   { Ds.cev_entities = entities
   ; cev_values = value_array_of_transit "columnar EV values" (require_key "values" entries)
   ; cev_txs = int_array_of_transit "columnar EV txs" (require_key "txs" entries)
   ; cev_added = added_array_of_transit entries (Array.length entities)
   ; cev_rows = Array.length entities
   ; cev_load = None
   ; cev_storage_address = None
   })

let columnar_av_block_of_transit entries =
  (let entities = int_array_of_transit "columnar AV entities" (require_key "entities" entries) in
   { Ds.cav_entities = entities
   ; cav_values = value_array_of_transit "columnar AV values" (require_key "values" entries)
   ; cav_txs = int_array_of_transit "columnar AV txs" (require_key "txs" entries)
   ; cav_added = added_array_of_transit entries (Array.length entities)
   ; cav_rows = Array.length entities
   ; cav_load = None
   ; cav_storage_address = None
   })

let columnar_table_of_transit = function
  | Transit.Map entries ->
      { Ds.storage_table_attr =
          (match keyword_of_transit (require_key "attr" entries) with
           | Some attr -> attr
           | None -> invalid_arg "columnar table attr must be a keyword")
      ; storage_table_rows = int_of_transit "columnar table rows" (require_key "rows" entries)
      ; storage_table_ev_blocks = address_array_of_transit "columnar EV blocks" (require_key "ev-blocks" entries)
      ; storage_table_ev_rows = int_array_of_transit "columnar EV rows" (require_key "ev-rows" entries)
      ; storage_table_av_blocks =
          (match lookup_transit_key "av-blocks" entries with
           | Some Transit.Null | None -> None
           | Some value -> Some (address_array_of_transit "columnar AV blocks" value))
      ; storage_table_av_rows =
          (match lookup_transit_key "av-rows" entries with
           | Some Transit.Null | None -> None
           | Some value -> Some (int_array_of_transit "columnar AV rows" value))
      }
  | _ -> invalid_arg "columnar table metadata must be a Transit map"

let columnar_tables_of_transit = function
  | Transit.Array values | Transit.List values -> List.map columnar_table_of_transit values
  | _ -> invalid_arg "storage root :tables must be a Transit array"

let storage_root_of_transit entries =
  { Ds.storage_schema = schema_of_transit (require_key "schema" entries)
  ; storage_schema_idents = schema_eids_of_transit (require_key "schema" entries)
  ; storage_max_eid = int_of_transit "storage root :max-eid" (require_key "max-eid" entries)
  ; storage_max_tx = int_of_transit "storage root :max-tx" (require_key "max-tx" entries)
  ; storage_duplicate_datoms = optional_datoms "duplicate-datoms" entries
  ; storage_max_addr = int_of_transit "storage root :max-addr" (require_key "max-addr" entries)
  ; storage_block_size = int_of_transit "storage root :block-size" (require_key "block-size" entries)
  ; storage_columnar_tables = columnar_tables_of_transit (require_key "tables" entries)
  }

let storage_tail_of_transit = function
  | Transit.Array groups | Transit.List groups -> List.map datoms_of_transit groups
  | _ -> invalid_arg "storage tail must be a Transit array"

let payload_of_transit = function
  | Transit.Map entries ->
      if Option.is_some (lookup_transit_key "schema" entries) then Storage_root (storage_root_of_transit entries)
      else
        (match lookup_transit_key "kind" entries with
         | Some (Transit.Keyword "columnar-ev") -> Storage_ev_block (columnar_ev_block_of_transit entries)
         | Some (Transit.Keyword "columnar-av") -> Storage_av_block (columnar_av_block_of_transit entries)
         | _ -> invalid_arg "unknown storage payload map")
  | (Transit.Array _ | Transit.List _) as tail -> Storage_tail (storage_tail_of_transit tail)
  | _ -> invalid_arg "unknown storage payload"

(* cljs datascript writes storage payloads in transit's non-verbose JSON
   mode: maps as ["^ ",k,v] arrays with the write cache's ^N refs *)
let encode payload = payload |> payload_to_transit |> Transit.to_string ~mode:Transit.Normal
let decode content = content |> Transit.of_string |> payload_of_transit
