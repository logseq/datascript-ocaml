module Ds = Datascript
module PSet = Persistent_sorted_set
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

let transit_of_ref_type = function
  | PSet.Strong -> Transit.Keyword "strong"
  | PSet.Weak -> Transit.Keyword "weak"

let ref_type_of_transit = function
  | Transit.Keyword "soft" -> PSet.Weak
  | Transit.Keyword "weak" -> PSet.Weak
  | Transit.Keyword "strong" | _ -> PSet.Strong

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

let schema_declarations eids schema =
  List.map
    (fun (attr, spec) ->
      let ident_backed = List.exists (fun (_, ident) -> String.equal ident attr) eids in
      Transit.Keyword attr, schema_attr_to_transit ~ident_backed spec attr)
    schema
  @ List.map (fun (eid, ident) -> (Transit.Int eid, Transit.Keyword ident)) eids

(* A schema is an ordered association list. Lookup takes the first
   declaration, while Transit maps keep the last value of a duplicate key. *)
let first_bindings entries =
  let seen = Hashtbl.create 16 in
  List.filter (fun (key, _) ->
    if Hashtbl.mem seen key then false
    else (Hashtbl.add seen key (); true)) entries

let schema_to_transit ?(eids = []) schema =
  Transit.Map (first_bindings (schema_declarations eids schema))

let schema_fields root =
  let all = schema_declarations root.storage_schema_idents root.storage_schema in
  let visible = first_bindings all in
  let schema = Transit.Keyword "schema", Transit.Map visible in
  if List.length visible = List.length all then [schema]
  else
    let pairs = List.map (fun (k, v) -> Transit.Array [k; v]) all in
    [schema; Transit.Keyword "schema-order", Transit.Array pairs]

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
  | Ref entity_id ->
      (* Changing an attribute to RefType can turn a stored Int64 into a
         full-width OCaml int. Keep small refs unchanged and let Transit
         tag IDs outside the safe JSON integer range on the next write. *)
      let id = Int64.of_int entity_id in
      if Int64.abs id <= 9_007_199_254_740_991L then Transit.Int entity_id
      else Transit.Int64 id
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

(* Transit.Int64 uses the ordinary numeric encoding for safe integers and
   a tagged representation when a JSON double would lose precision. *)
let tx_to_transit tx = Transit.Int64 (Int64.of_int tx)

let datom_to_transit (datom : Ds.datom) =
  let e = Transit.Int datom.e in
  let a = Transit.Keyword datom.a in
  let v = value_to_transit datom.v in
  if datom.tx < 0 || (datom.tx = 0 && not datom.added) then
    (* A signed tx cannot represent these datoms. Use the explicit added
       flag from #datascript/Datom. Older readers reject these cases
       instead of silently interpreting an assertion as a retraction. *)
    Transit.Array [ e; a; v; tx_to_transit datom.tx; Transit.Bool datom.added ]
  else
    Transit.Array [ e; a; v; tx_to_transit (if datom.added then datom.tx else -datom.tx) ]

let int_of_transit label value =
  match int_of_transit_value value with
  | Some value -> value
  | None -> invalid_arg (label ^ " must be a Transit integer")

let datom_of_transit form =
  let entity, attr, value, tx, added =
    match form with
    | Transit.Array [ entity; attr; value; tx ] ->
        let tx = int_of_transit "datom tx" tx in
        (* Preserve legacy retractions at min_int, where both negation
           and abs return min_int. New writes use the explicit flag. *)
        entity, attr, value, abs tx, tx >= 0
    | Transit.Array [ entity; attr; value; tx; Transit.Bool added ] ->
        entity, attr, value, int_of_transit "datom tx" tx, added
    | _ -> invalid_arg "storage datom must be [e a v tx] or [e a v tx added]"
  in
  let e = int_of_transit "datom entity" entity in
  let a =
    match keyword_of_transit attr with
    | Some attr -> attr
    | None -> invalid_arg "datom attr must be a Transit keyword"
  in
  { Ds.e; a; v = value_of_transit value; tx; added }

let datoms_to_transit datoms = Transit.Array (List.map datom_to_transit datoms)

let datoms_of_transit = function
  | Transit.Array datoms | Transit.List datoms -> List.map datom_of_transit datoms
  | _ -> invalid_arg "storage datoms must be a Transit array"

let index_metadata_to_transit metadata =
  Transit.Map
    [
      (Transit.Keyword "count", Transit.Int metadata.storage_index_count);
      (Transit.Keyword "shift", Transit.Int metadata.storage_index_shift);
    ]

let optional_metadata_entry key = function
  | Some metadata -> [ (Transit.Keyword key, index_metadata_to_transit metadata) ]
  | None -> []

let storage_root_to_transit root =
  Transit.Map
    (schema_fields root @ [
       (Transit.Keyword "max-eid", Transit.Int root.storage_max_eid);
       (Transit.Keyword "max-tx", tx_to_transit root.storage_max_tx);
       (Transit.Keyword "eavt", address_to_transit root.storage_eavt);
       (Transit.Keyword "aevt", address_to_transit root.storage_aevt);
       (Transit.Keyword "avet", address_to_transit root.storage_avet);
       (Transit.Keyword "duplicate-datoms", datoms_to_transit root.storage_duplicate_datoms);
       (Transit.Keyword "max-addr", Transit.Int root.storage_max_addr);
       (Transit.Keyword "branching-factor", Transit.Int root.storage_branching_factor);
       (Transit.Keyword "ref-type", transit_of_ref_type root.storage_ref_type);
     ]
    @ optional_metadata_entry "eavt-metadata" root.storage_eavt_metadata
    @ optional_metadata_entry "aevt-metadata" root.storage_aevt_metadata
    @ optional_metadata_entry "avet-metadata" root.storage_avet_metadata)

let storage_node_to_transit = function
  | PSet.Leaf datoms ->
      Transit.Map [ (Transit.Keyword "keys", datoms_to_transit (Array.to_list datoms)) ]
  | PSet.Branch (keys, child_addresses) ->
      Transit.Map
        [
          (Transit.Keyword "keys", datoms_to_transit (Array.to_list keys));
          (Transit.Keyword "children", Transit.Array (List.map address_to_transit (Array.to_list child_addresses)));
        ]

let storage_tail_to_transit groups =
  Transit.Array (List.map (fun group -> datoms_to_transit group) groups)

let payload_to_transit = function
  | Ds.Storage_root root -> storage_root_to_transit root
  | Storage_node node -> storage_node_to_transit node
  | Storage_tail groups -> storage_tail_to_transit groups

let require_key key entries =
  match lookup_transit_key key entries with
  | Some value -> value
  | None -> invalid_arg ("storage payload is missing :" ^ key)

let optional_datoms key entries =
  match lookup_transit_key key entries with
  | None -> []
  | Some value -> datoms_of_transit value

let index_metadata_of_transit entries =
  match lookup_transit_key "count" entries, lookup_transit_key "shift" entries with
  | Some count, Some shift ->
      Some
        {
          Ds.storage_index_count = int_of_transit "index metadata :count" count;
          storage_index_shift = int_of_transit "index metadata :shift" shift;
        }
  | _ -> None

let optional_metadata key entries =
  match lookup_transit_key key entries with
  | Some (Transit.Map metadata) -> index_metadata_of_transit metadata
  | _ -> None

let storage_schema entries =
  let decode value = schema_of_transit value, schema_eids_of_transit value in
  let visible = decode (require_key "schema" entries) in
  match lookup_transit_key "schema-order" entries with
  | None -> visible
  | Some (Transit.Array pairs) ->
    let binding = function
      | Transit.Array [(Transit.Keyword _ as key); (Transit.Map _ as spec)] -> key, spec
      | Transit.Array [key; (Transit.Keyword _ as ident)] ->
        Transit.Int (int_of_transit "schema ident" key), ident
      | _ -> invalid_arg "invalid :schema-order entry"
    in
    let all = List.map binding pairs in
    (* Transit maps do not promise iteration order. Compare their decoded
       bindings before using the complete ordered declarations. *)
    let canonical (schema, eids) = List.sort compare schema, List.sort compare eids in
    if canonical (decode (Transit.Map (first_bindings all))) <> canonical visible then
      invalid_arg "inconsistent :schema-order";
    decode (Transit.Map all)
  | Some _ -> invalid_arg "invalid :schema-order"

let storage_root_of_transit entries =
  let storage_schema, storage_schema_idents = storage_schema entries in
  {
    Ds.storage_schema;
    storage_schema_idents;
    storage_max_eid = int_of_transit "storage root :max-eid" (require_key "max-eid" entries);
    storage_max_tx = int_of_transit "storage root :max-tx" (require_key "max-tx" entries);
    storage_eavt = address_of_transit "storage root :eavt" (require_key "eavt" entries);
    storage_aevt = address_of_transit "storage root :aevt" (require_key "aevt" entries);
    storage_avet = address_of_transit "storage root :avet" (require_key "avet" entries);
    storage_eavt_metadata = optional_metadata "eavt-metadata" entries;
    storage_aevt_metadata = optional_metadata "aevt-metadata" entries;
    storage_avet_metadata = optional_metadata "avet-metadata" entries;
    storage_duplicate_datoms = optional_datoms "duplicate-datoms" entries;
    storage_max_addr = int_of_transit "storage root :max-addr" (require_key "max-addr" entries);
    storage_branching_factor =
      int_of_transit "storage root :branching-factor" (require_key "branching-factor" entries);
    storage_ref_type = ref_type_of_transit (require_key "ref-type" entries);
  }

let child_addresses_of_transit = function
  | Transit.Array values | Transit.List values ->
      List.map (address_of_transit "storage node :children") values
  | _ -> invalid_arg "storage node :children must be a Transit array"

let storage_node_of_transit entries =
  let keys = Array.of_list (datoms_of_transit (require_key "keys" entries)) in
  match lookup_transit_key "children" entries with
  | None -> PSet.Leaf keys
  | Some children ->
      PSet.Branch (keys, Array.of_list (child_addresses_of_transit children))

let storage_tail_of_transit = function
  | Transit.Array groups | Transit.List groups -> List.map datoms_of_transit groups
  | _ -> invalid_arg "storage tail must be a Transit array"

let payload_of_transit = function
  | Transit.Map entries ->
      if Option.is_some (lookup_transit_key "schema" entries) then Storage_root (storage_root_of_transit entries)
      else if Option.is_some (lookup_transit_key "keys" entries) then Storage_node (storage_node_of_transit entries)
      else invalid_arg "unknown storage payload map"
  | (Transit.Array _ | Transit.List _) as tail -> Storage_tail (storage_tail_of_transit tail)
  | _ -> invalid_arg "unknown storage payload"

(* cljs datascript writes storage payloads in transit's non-verbose JSON
   mode: maps as ["^ ",k,v] arrays with the write cache's ^N refs *)
let encode payload = payload |> payload_to_transit |> Transit.to_string ~mode:Transit.Normal

(* Transit converts JSON numbers through float. Beyond the safe integer
   range that can round an integer or turn a double into a different
   integer. On arm64, for example, 2^63 becomes Int64.max_int. *)
let wide_integer i = i < -9007199254740991L || i > 9007199254740991L

let rec has_wide_integer = function
  | Transit.Int64 i -> wide_integer i
  | Array xs | List xs | Set xs -> List.exists has_wide_integer xs
  | Map xs -> List.exists (fun (k, v) -> has_wide_integer k || has_wide_integer v) xs
  | Tagged (_, v) -> has_wide_integer v
  | _ -> false

(* Quote the tagged number so a numeric map key stays a non-string key.
   Otherwise the reader would allocate a cache slot and shift later refs. *)
let quoted_number tag text =
  `List [ `Stringlit {|"~#'"|}; `Stringlit ("\"~" ^ tag ^ text ^ "\"") ]

let rec protect_numbers (json : Yojson.Raw.t) : Yojson.Raw.t =
  match json with
  | `Intlit text ->
      (match Int64.of_string_opt text with
       | Some i when wide_integer i -> quoted_number "i" text
       | _ -> json)
  | `Floatlit text ->
      let f = float_of_string text in
      if Float.is_finite f && Float.abs f >= 0x1p53 then quoted_number "d" text else json
  | `List xs -> `List (List.map protect_numbers xs)
  | `Assoc xs -> `Assoc (List.map (fun (k, v) -> k, protect_numbers v) xs)
  | _ -> json

let decode content =
  let payload = Transit.of_string content in
  if has_wide_integer payload then
    content |> Yojson.Raw.from_string |> protect_numbers |> Yojson.Raw.to_string
    |> Transit.of_string |> payload_of_transit
  else payload_of_transit payload
