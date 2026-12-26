open Datascript

module Sqlite_storage = Logseq_sqlite_storage
module Transit = Transit_native.Transit.Json

let failf fmt = Printf.ksprintf failwith fmt

let datoms_seq = datoms

let datoms ?e ?a ?v ?tx db index =
  datoms_seq ?e ?a ?v ?tx db index |> List.of_seq

let seek_datoms_seq = seek_datoms
let seek_datoms ?e ?a ?v ?tx db index =
  seek_datoms_seq ?e ?a ?v ?tx db index |> List.of_seq

let rseek_datoms_seq = rseek_datoms
let rseek_datoms ?e ?a ?v ?tx db index =
  rseek_datoms_seq ?e ?a ?v ?tx db index |> List.of_seq

let sqlite_storage db_path =
  Internal_convert.externalize_storage (Sqlite_storage.storage db_path)

let logseq_datoms ?read_only ?limit db_path =
  Sqlite_storage.datoms_of_logseq_graph ?read_only ?limit db_path
  |> List.map Internal_convert.externalize_datom

let logseq_schema ?read_only db_path =
  Sqlite_storage.schema_of_logseq_graph ?read_only db_path
  |> List.map (fun (a, spec) -> a, Internal_convert.externalize_schema_attr spec)

let logseq_query ?read_only ?inputs db_path query_string =
  Sqlite_storage.query_logseq_graph ?read_only ?inputs db_path query_string
  |> Internal_convert.externalize_query_output

let index_range_seq = index_range
let index_range ?start ?stop db attr =
  index_range_seq ?start ?stop db attr |> List.of_seq

let assert_upstream_storage_addresses label addresses =
  if List.mem "datascript/root" addresses || List.mem "datascript/tail" addresses then
    failf "%s: storage should not use OCaml snapshot address names" label;
  if not (List.mem "0" addresses) then failf "%s: storage should include upstream root address 0" label;
  if not (List.mem "1" addresses) then failf "%s: storage should include upstream tail address 1" label;
  if List.length addresses < 5 then
    failf
      "%s: storage should include root, tail, and separate index nodes, got [%s]"
      label
      (String.concat "," addresses)

let sqlite3_available () = true

let with_sqlite db_path f =
  let db = Sqlite3.db_open db_path in
  Fun.protect
    ~finally:(fun () ->
      if not (Sqlite3.db_close db) then failf "failed to close SQLite database: %s" db_path)
    (fun () -> f db)

let check_sql db sql rc =
  if not (Sqlite3.Rc.is_success rc) then
    failf "SQLite statement failed with %s for %S: %s" (Sqlite3.Rc.to_string rc) sql (Sqlite3.errmsg db)

let run_sql db_path sql =
  with_sqlite db_path (fun db -> check_sql db sql (Sqlite3.exec db sql))

let select_single_string db_path sql =
  with_sqlite db_path (fun db ->
    let stmt = Sqlite3.prepare db sql in
    Fun.protect
      ~finally:(fun () -> check_sql db sql (Sqlite3.finalize stmt))
      (fun () ->
        match Sqlite3.step stmt with
        | Sqlite3.Rc.ROW -> Some (Sqlite3.column_text stmt 0)
        | Sqlite3.Rc.DONE -> None
        | rc ->
          check_sql db sql rc;
          None))

let select_single_int db_path sql =
  with_sqlite db_path (fun db ->
    let stmt = Sqlite3.prepare db sql in
    Fun.protect
      ~finally:(fun () -> check_sql db sql (Sqlite3.finalize stmt))
      (fun () ->
        match Sqlite3.step stmt with
        | Sqlite3.Rc.ROW -> Sqlite3.column_int stmt 0
        | Sqlite3.Rc.DONE -> 0
        | rc ->
          check_sql db sql rc;
          0))

let sql_quote text =
  "'" ^ String.concat "''" (String.split_on_char '\'' text) ^ "'"

let ocaml_payload_prefix = "ocaml-marshal-hex:"

let starts_with prefix text =
  let prefix_len = String.length prefix in
  String.length text >= prefix_len && String.sub text 0 prefix_len = prefix

let assert_not_ocaml_marshal label content =
  if starts_with ocaml_payload_prefix content then
    failf "%s: SQLite content must be Transit, not OCaml marshal" label

let transit_of_sqlite_content label content =
  assert_not_ocaml_marshal label content;
  match Transit.of_string content with
  | value -> value
  | exception Transit.Decode_error message ->
    failf "%s: SQLite content is not decodable Transit: %s" label message
  | exception Yojson.Json_error message ->
    failf "%s: SQLite content is not JSON Transit: %s" label message

let transit_key = function
  | Transit.Keyword value | Transit.String value -> Some value
  | _ -> None

let transit_int = function
  | Transit.Int value -> Some value
  | Transit.Int64 value ->
    if value >= Int64.of_int min_int && value <= Int64.of_int max_int then
      Some (Int64.to_int value)
    else
      None
  | _ -> None

let transit_lookup key = function
  | Transit.Map entries ->
    List.find_map
      (fun (entry_key, value) ->
        match transit_key entry_key with
        | Some entry_key when entry_key = key -> Some value
        | _ -> None)
      entries
  | _ -> None

let expect_transit_map label = function
  | Transit.Map entries -> entries
  | _ -> failf "%s: expected a Transit map" label

let expect_transit_array label = function
  | Transit.Array values -> values
  | _ -> failf "%s: expected a Transit array" label

let expect_transit_int label value =
  match transit_int value with
  | Some value -> value
  | None -> failf "%s: expected a Transit integer" label

let assert_transit_has_key label key value =
  match transit_lookup key value with
  | Some _ -> ()
  | None -> failf "%s: missing Transit key :%s" label key

let json_quote text =
  let buffer = Buffer.create (String.length text + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (function
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | ch -> Buffer.add_char buffer ch)
    text;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

let with_temp_db f =
  let dir =
    Filename.concat
      (Filename.get_temp_dir_name ())
      ("datascript_ocaml_sqlite_" ^ string_of_int (Random.bits ()))
  in
  Unix.mkdir dir 0o755;
  let db_path = Filename.concat dir "db.sqlite" in
  Fun.protect
    ~finally:(fun () ->
      if Sys.file_exists db_path then Sys.remove db_path;
      if Sys.file_exists dir then Unix.rmdir dir)
    (fun () -> f db_path)

let without_path f =
  let old_path = Sys.getenv_opt "PATH" in
  Fun.protect
    ~finally:(fun () ->
      match old_path with
      | Some path -> Unix.putenv "PATH" path
      | None -> Unix.putenv "PATH" "")
    (fun () ->
      Unix.putenv "PATH" "";
      f ())

let assert_equal label expected actual =
  if expected <> actual then failf "%s: expected %S, got %S" label expected actual

let assert_equal_int label expected actual =
  if expected <> actual then failf "%s: expected %d, got %d" label expected actual

let assert_raises_invalid_arg label f =
  match f () with
  | exception Invalid_argument _ -> ()
  | exception exn -> failf "%s: expected Invalid_argument, got %s" label (Printexc.to_string exn)
  | _ -> failf "%s: expected Invalid_argument" label

let assert_equal_query label expected actual =
  if List.sort compare expected <> List.sort compare actual then
    failf "%s: unexpected query result" label

let rec string_of_value = function
  | Nil -> "nil"
  | Int64 value -> Int64.to_string value
  | Float value -> string_of_float value
  | String value -> Printf.sprintf "%S" value
  | Symbol value -> value
  | Bool value -> string_of_bool value
  | Keyword value -> ":" ^ value
  | Uuid value -> "#uuid " ^ Printf.sprintf "%S" value
  | Instant value -> Int64.to_string value
  | Regex value -> "#\"" ^ String.escaped value ^ "\""
  | Ref entity_id -> Int64.to_string (Entity_id.to_int64 entity_id)
  | List values -> "[" ^ String.concat " " (List.map string_of_value values) ^ "]"
  | Vector values -> "#vector[" ^ String.concat " " (List.map string_of_value values) ^ "]"
  | Map entries ->
    "{"
    ^ (entries
       |> List.map (fun (key, value) -> string_of_value key ^ " " ^ string_of_value value)
       |> String.concat " ")
    ^ "}"
  | Set values -> "#{" ^ String.concat " " (List.map string_of_value values) ^ "}"
  | Tuple values ->
    "["
    ^ (values
       |> List.map (function None -> "nil" | Some value -> string_of_value value)
       |> String.concat " ")
    ^ "]"
  | TxRef -> ":db/current-tx"
  | Ref_to _ -> "#ref"

let string_of_triples triples =
  triples
  |> List.map (fun (e, a, v) -> Printf.sprintf "(%Ld :%s %s)" (Entity_id.to_int64 e) a (string_of_value v))
  |> String.concat "; "

let assert_equal_triples label expected actual =
  let triples = List.map (fun datom -> datom.e, datom.a, datom.v) actual in
  if expected <> triples then
    failf
      "%s: expected [%s], got [%s]"
      label
      (string_of_triples expected)
      (string_of_triples triples)

let many =
  Schema.spec ~cardinality:(Many) ?unique:(None) ~indexed:(false) ~is_component:(false) ~no_history:(false) ?doc:(None) ?value_type:(None) ?tuple:(match (None, None) with Some a, _ -> Some (Tuple_attrs a) | None, Some t -> Some (Tuple_types t) | None, None -> None) ()

let indexed =
  Schema.spec ~cardinality:(One) ?unique:(None) ~indexed:(true) ~is_component:(false) ~no_history:(false) ?doc:(None) ?value_type:(None) ?tuple:(match (None, None) with Some a, _ -> Some (Tuple_attrs a) | None, Some t -> Some (Tuple_types t) | None, None -> None) ()

let unique_identity =
  Schema.spec ~cardinality:((Schema.cardinality indexed)) ?unique:(Some Identity) ~indexed:((Schema.indexed indexed)) ~is_component:((Schema.is_component indexed)) ~no_history:((Schema.no_history indexed)) ?doc:((Schema.doc indexed)) ?value_type:((Schema.value_type indexed)) ?tuple:(match ((Schema.tuple_attrs indexed), (Schema.tuple_types indexed)) with Some a, _ -> Some (Tuple_attrs a) | None, Some t -> Some (Tuple_types t) | None, None -> None) ()

let ref_attr =
  Schema.spec ~cardinality:((Schema.cardinality indexed)) ?unique:((Schema.unique indexed)) ~indexed:(false) ~is_component:((Schema.is_component indexed)) ~no_history:((Schema.no_history indexed)) ?doc:((Schema.doc indexed)) ?value_type:(Some RefType) ?tuple:(match ((Schema.tuple_attrs indexed), (Schema.tuple_types indexed)) with Some a, _ -> Some (Tuple_attrs a) | None, Some t -> Some (Tuple_types t) | None, None -> None) ()

let ref_many =
  Schema.spec ~cardinality:(Many) ?unique:((Schema.unique ref_attr)) ~indexed:((Schema.indexed ref_attr)) ~is_component:((Schema.is_component ref_attr)) ~no_history:((Schema.no_history ref_attr)) ?doc:((Schema.doc ref_attr)) ?value_type:((Schema.value_type ref_attr)) ?tuple:(match ((Schema.tuple_attrs ref_attr), (Schema.tuple_types ref_attr)) with Some a, _ -> Some (Tuple_attrs a) | None, Some t -> Some (Tuple_types t) | None, None -> None) ()

let component =
  Schema.spec ~cardinality:((Schema.cardinality ref_attr)) ?unique:((Schema.unique ref_attr)) ~indexed:((Schema.indexed ref_attr)) ~is_component:(true) ~no_history:((Schema.no_history ref_attr)) ?doc:((Schema.doc ref_attr)) ?value_type:((Schema.value_type ref_attr)) ?tuple:(match ((Schema.tuple_attrs ref_attr), (Schema.tuple_types ref_attr)) with Some a, _ -> Some (Tuple_attrs a) | None, Some t -> Some (Tuple_types t) | None, None -> None) ()

let no_history =
  Schema.spec ~cardinality:((Schema.cardinality indexed)) ?unique:((Schema.unique indexed)) ~indexed:((Schema.indexed indexed)) ~is_component:((Schema.is_component indexed)) ~no_history:(true) ?doc:((Schema.doc indexed)) ?value_type:((Schema.value_type indexed)) ?tuple:(match ((Schema.tuple_attrs indexed), (Schema.tuple_types indexed)) with Some a, _ -> Some (Tuple_attrs a) | None, Some t -> Some (Tuple_types t) | None, None -> None) ()

let tuple_unique_identity attrs =
  Schema.spec ~cardinality:((Schema.cardinality indexed)) ?unique:(Some Identity) ~indexed:((Schema.indexed indexed)) ~is_component:((Schema.is_component indexed)) ~no_history:((Schema.no_history indexed)) ?doc:((Schema.doc indexed)) ?value_type:(Some TupleType) ?tuple:(match (Some attrs, (Schema.tuple_types indexed)) with Some a, _ -> Some (Tuple_attrs a) | None, Some t -> Some (Tuple_types t) | None, None -> None) ()

let assert_equal_tx_flags label expected actual =
  let values = List.map (fun datom -> datom.e, datom.a, datom.v, datom.added) actual in
  if expected <> values then failf "%s: unexpected tx flags" label

type sqlite_size =
  { sqlite_rows : int
  ; sqlite_content_bytes : int
  ; sqlite_addresses_bytes : int
  ; sqlite_file_bytes : int
  }

let sqlite_size db_path =
  { sqlite_rows = select_single_int db_path "select count(*) from kvs;"
  ; sqlite_content_bytes = select_single_int db_path "select coalesce(sum(length(content)), 0) from kvs;"
  ; sqlite_addresses_bytes =
      select_single_int db_path "select coalesce(sum(length(addresses)), 0) from kvs;"
  ; sqlite_file_bytes = (Unix.stat db_path).st_size
  }

let assert_equal_sqlite_size label expected actual =
  if expected <> actual then
    failf
      "%s: expected sqlite size rows=%d content=%d addresses=%d file=%d, got rows=%d content=%d addresses=%d file=%d"
      label
      expected.sqlite_rows
      expected.sqlite_content_bytes
      expected.sqlite_addresses_bytes
      expected.sqlite_file_bytes
      actual.sqlite_rows
      actual.sqlite_content_bytes
      actual.sqlite_addresses_bytes
      actual.sqlite_file_bytes

let comparable_datoms db =
  datoms db Eavt
  |> List.map (fun datom -> datom.e, datom.a, datom.v, datom.tx, datom.added)

let assert_equal_final_datoms label expected actual =
  if expected <> actual then failf "%s: final datoms differ" label

let random_choice state values =
  values.(Random.State.int state (Array.length values))

let random_graph_schema =
  [ "block/uuid", unique_identity
  ; "block/name", indexed
  ; "block/title", indexed
  ; "block/page", ref_attr
  ; "block/parent", ref_attr
  ; "block/refs", ref_many
  ; "block/tags", ref_many
  ; "db/ident", unique_identity
  ; "property/type", indexed
  ; "property/public?", indexed
  ; "property/default-value", indexed
  ; "property/status", indexed
  ; "property/priority", indexed
  ; "property/estimate", indexed
  ; "property/reviewer", ref_attr
  ; "property/labels", many
  ]

let page_id state =
  1 + Random.State.int state 20

let property_id state =
  100 + Random.State.int state 16

let block_id state =
  1_000 + Random.State.int state 500

let label_value state =
  String ("label-" ^ string_of_int (Random.State.int state 24))

let block_title prefix id revision =
  Printf.sprintf "%s block %d rev %d" prefix id revision

let block_name title =
  String.lowercase_ascii title
  |> String.map (function ' ' -> '-' | ch -> ch)

let create_page_tx page =
  let title = "Page " ^ string_of_int page in
  [ Entity
      { db_id = Some (Entity_id (eid (Int64.of_int page)))
      ; attrs =
          [ "block/uuid", One_value (String ("page-" ^ string_of_int page))
          ; "block/name", One_value (String (block_name title))
          ; "block/title", One_value (String title)
          ]
      }
  ]

let create_property_tx property =
  [ Entity
      { db_id = Some (Entity_id (eid (Int64.of_int property)))
      ; attrs =
          [ "db/ident", One_value (Keyword ("property/generated-" ^ string_of_int property))
          ; "property/type", One_value (Keyword "default")
          ; "property/public?", One_value (Bool true)
          ; "property/default-value", One_value (String "")
          ; "block/title", One_value (String ("Generated property " ^ string_of_int property))
          ]
      }
  ]

let create_block_tx state revision =
  let block = block_id state in
  let title = block_title "Created" block revision in
  let page = page_id state in
  let parent = if Random.State.bool state then page else block_id state in
  [ Entity
      { db_id = Some (Entity_id (eid (Int64.of_int block)))
      ; attrs =
          [ "block/uuid", One_value (String ("block-" ^ string_of_int block))
          ; "block/name", One_value (String (block_name title))
          ; "block/title", One_value (String title)
          ; "block/page", One_value (Ref (eid (Int64.of_int page)))
          ; "block/parent", One_value (Ref (eid (Int64.of_int parent)))
          ; ( "block/refs"
            , Many_values
                [ Ref (eid (Int64.of_int (page_id state)))
                ; Ref (eid (Int64.of_int (property_id state)))
                ] )
          ; "block/tags", Many_values [ Ref (eid (Int64.of_int (property_id state))) ]
          ; "property/status", One_value (Keyword (random_choice state [| "todo"; "doing"; "done" |]))
          ; "property/priority", One_value (Int64 (Int64.of_int (1 + Random.State.int state 5)))
          ; "property/labels", Many_values [ label_value state ]
          ]
      }
  ]

let update_block_tx state revision =
  let block = block_id state in
  let title = block_title "Updated" block revision in
  match Random.State.int state 7 with
  | 0 ->
    [ Add (Entity_id (eid (Int64.of_int block)), "block/title", String title)
    ; Add (Entity_id (eid (Int64.of_int block)), "block/name", String (block_name title))
    ]
  | 1 ->
    [ Add (Entity_id (eid (Int64.of_int block)), "block/page", Ref (eid (Int64.of_int (page_id state))))
    ; Add (Entity_id (eid (Int64.of_int block)), "block/parent", Ref (eid (Int64.of_int (block_id state))))
    ]
  | 2 ->
    [ Add (Entity_id (eid (Int64.of_int block)), "block/refs", Ref (eid (Int64.of_int (page_id state))))
    ; Add (Entity_id (eid (Int64.of_int block)), "block/tags", Ref (eid (Int64.of_int (property_id state))))
    ]
  | 3 ->
    [ Retract (Entity_id (eid (Int64.of_int block)), "block/refs", Some (Ref (eid (Int64.of_int (page_id state)))))
    ; Retract (Entity_id (eid (Int64.of_int block)), "block/tags", Some (Ref (eid (Int64.of_int (property_id state)))))
    ]
  | 4 ->
    [ Add (Entity_id (eid (Int64.of_int block)), "property/status", Keyword (random_choice state [| "todo"; "doing"; "done"; "blocked" |]))
    ; Add (Entity_id (eid (Int64.of_int block)), "property/priority", Int64 (Int64.of_int (1 + Random.State.int state 5)))
    ; Add (Entity_id (eid (Int64.of_int block)), "property/estimate", Int64 (Int64.of_int (Random.State.int state 21)))
    ]
  | 5 ->
    [ Add (Entity_id (eid (Int64.of_int block)), "property/reviewer", Ref (eid (Int64.of_int (block_id state))))
    ; Add (Entity_id (eid (Int64.of_int block)), "property/labels", label_value state)
    ]
  | _ ->
    [ RetractAttr (Entity_id (eid (Int64.of_int block)), "property/status")
    ; Retract (Entity_id (eid (Int64.of_int block)), "property/labels", Some (label_value state))
    ]

let update_property_tx state =
  let property = property_id state in
  match Random.State.int state 4 with
  | 0 -> create_property_tx property
  | 1 ->
    [ Add (Entity_id (eid (Int64.of_int property)), "property/type", Keyword (random_choice state [| "default"; "number"; "date"; "checkbox" |]))
    ; Add (Entity_id (eid (Int64.of_int property)), "property/public?", Bool (Random.State.bool state))
    ]
  | 2 ->
    [ Add (Entity_id (eid (Int64.of_int property)), "property/default-value", String ("default-" ^ string_of_int (Random.State.int state 128))) ]
  | _ -> [ RetractEntity (Entity_id (eid (Int64.of_int property))) ]

let delete_block_tx state =
  match Random.State.int state 3 with
  | 0 -> [ RetractEntity (Entity_id (eid (Int64.of_int (block_id state)))) ]
  | 1 ->
    let block = block_id state in
    [ RetractAttr (Entity_id (eid (Int64.of_int block)), "block/parent")
    ; RetractAttr (Entity_id (eid (Int64.of_int block)), "block/page")
    ]
  | _ ->
    let block = block_id state in
    [ RetractAttr (Entity_id (eid (Int64.of_int block)), "property/priority")
    ; RetractAttr (Entity_id (eid (Int64.of_int block)), "property/estimate")
    ; RetractAttr (Entity_id (eid (Int64.of_int block)), "property/reviewer")
    ]

let random_graph_tx state index =
  match Random.State.int state 10 with
  | 0 -> create_page_tx (page_id state)
  | 1 -> update_property_tx state
  | 2 | 3 -> create_block_tx state index
  | 4 -> delete_block_tx state
  | _ -> update_block_tx state index

let bootstrap_graph_txs =
  List.init 20 (fun index -> create_page_tx (index + 1))
  @ List.init 16 (fun index -> create_property_tx (100 + index))

let random_graph_tx_batch_size = 20

let rec take count values =
  match count, values with
  | 0, _ | _, [] -> []
  | count, value :: rest -> value :: take (count - 1) rest

let rec drop count values =
  match count, values with
  | 0, values | _, ([] as values) -> values
  | count, _ :: rest -> drop (count - 1) rest

let chunk size values =
  let rec loop chunks values =
    match values with
    | [] -> List.rev chunks
    | _ ->
      let chunk = take size values in
      loop (chunk :: chunks) (drop (List.length chunk) values)
  in
  loop [] values

let random_graph_txs seed op_count =
  let state = Random.State.make [| seed; op_count |] in
  let rec collect index count ops =
    if count >= op_count then
      take op_count (List.rev ops)
    else
      let next_ops = random_graph_tx state index in
      collect (index + 1) (count + List.length next_ops) (List.rev_append next_ops ops)
  in
  collect 0 0 [] |> chunk random_graph_tx_batch_size

let apply_txs conn txs =
  List.iter (fun tx -> ignore (transact_conn conn tx)) txs

let sqlite_property_db db_path txs =
  let storage = sqlite_storage db_path in
  let conn = create_conn ~schema:random_graph_schema ~storage () in
  apply_txs conn txs;
  match restore storage with
  | Some db -> db
  | None -> failwith "SQLite property test should restore final db"

let memory_property_db txs =
  let conn = create_conn ~schema:random_graph_schema () in
  apply_txs conn txs;
  conn_db conn

let test_sqlite_storage_random_property_txs () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite random property transaction test: sqlite3 is not available"
  else
    List.iter
      (fun tx_count ->
        let txs = bootstrap_graph_txs @ random_graph_txs 0x5eed tx_count in
        with_temp_db (fun left_path ->
          with_temp_db (fun right_path ->
            let expected = comparable_datoms (memory_property_db txs) in
            let left = sqlite_property_db left_path txs in
            let right = sqlite_property_db right_path txs in
            let left_size = sqlite_size left_path in
            assert_equal_final_datoms
              (Printf.sprintf "SQLite property final datoms for %d txs" tx_count)
              expected
              (comparable_datoms left);
            assert_equal_final_datoms
              (Printf.sprintf "SQLite repeated property final datoms for %d txs" tx_count)
              expected
              (comparable_datoms right);
            assert_equal_sqlite_size
              (Printf.sprintf "SQLite property storage size for %d txs" tx_count)
              left_size
              (sqlite_size right_path))))
      [ 1_000 ]

let test_sqlite_storage_validates_db_attribute_transactions () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite db attribute validation test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let conn = create_conn ~storage:(sqlite_storage db_path) () in
      assert_raises_invalid_arg
        "SQLite schema transaction with valueType requires db/ident"
        (fun () ->
          ignore
            (transact_conn
               conn
               [ Entity
                   { db_id = Some (Entity_id (eid 1L))
                   ; attrs =
                       [ "db/valueType", One_value (Keyword "db.type/ref")
                       ; "db/cardinality", One_value (Keyword "db.cardinality/one")
                       ]
                   }
               ]));
      assert_raises_invalid_arg
        "SQLite schema transaction with valueType requires db/cardinality"
        (fun () ->
          ignore
            (transact_conn
               conn
               [ Entity
                   { db_id = Some (Entity_id (eid 2L))
                   ; attrs =
                       [ "db/ident", One_value (Keyword "friend")
                       ; "db/valueType", One_value (Keyword "db.type/ref")
                       ]
                   }
               ]));
      assert_raises_invalid_arg
        "SQLite schema transaction cannot install db namespace attrs"
        (fun () ->
          ignore
            (transact_conn
               conn
               [ Entity
                   { db_id = Some (Entity_id (eid 3L))
                   ; attrs =
                       [ "db/ident", One_value (Keyword "db/user")
                       ; "db/cardinality", One_value (Keyword "db.cardinality/one")
                       ]
                   }
               ])))

let test_sqlite_storage_round_trips_ocaml_payloads () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage round trip: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let db =
        init_db
          ~schema:[ "name", indexed ]
          [ datom (eid 1L) "name" (String "Ada") ]
      in
      ignore (store ~storage db);
      assert_equal
        "kvs schema"
        "CREATE TABLE kvs (addr INTEGER primary key, content TEXT, addresses JSON)"
        (Option.value
           ~default:""
           (select_single_string
              db_path
              "select sql from sqlite_master where type = 'table' and name = 'kvs';"));
      assert_equal_int "row count" 5 (Sqlite_storage.inspect db_path).row_count;
      assert_upstream_storage_addresses "storage addresses" (storage_addresses storage);
      match restore (sqlite_storage db_path) with
      | None -> failwith "SQLite storage should restore the stored db"
      | Some restored ->
        let names = datoms ~a:"name" restored Avet in
        if List.map (fun datom -> datom.e, datom.a, datom.v) names <> [ (eid 1L), "name", String "Ada" ] then
          failwith "SQLite storage should preserve stored datoms")

(* Instant and Uuid must serialize through Transit's cljs-compatible date/uuid
   reps (~t verbose / ~m normal, ~u) rather than ~#m/~#u tagged maps, and
   epoch-millisecond timestamps must not truncate to int32. *)
let test_sqlite_codec_instant_uuid_transit_reps () =
  let expect label expected actual = if expected <> actual then failf "%s" label in
  let millis = 1_758_000_000_000L in
  let uuid = "550e8400-e29b-41d4-a716-446655440000" in
  let instant_rep = Datascript_sqlite_codec.value_to_transit (Instant millis) in
  expect
    "Instant encodes as a Transit date rep"
    (Transit.Date millis)
    instant_rep;
  let uuid_rep = Datascript_sqlite_codec.value_to_transit (Uuid uuid) in
  expect "Uuid encodes as a Transit uuid rep" (Transit.Uuid uuid) uuid_rep;
  expect
    "Instant round-trips without int32 truncation"
    (Instant millis)
    (Datascript_sqlite_codec.value_of_transit instant_rep);
  expect
    "Uuid round-trips"
    (Uuid uuid)
    (Datascript_sqlite_codec.value_of_transit uuid_rep);
  (* blobs written by older builds with ~#m/~#u tagged maps still decode *)
  expect
    "legacy ~#m tagged Instant still decodes"
    (Instant millis)
    (Datascript_sqlite_codec.value_of_transit (Transit.Tagged ("m", Transit.Int64 millis)));
  expect
    "legacy ~#u tagged Uuid still decodes"
    (Uuid uuid)
    (Datascript_sqlite_codec.value_of_transit (Transit.Tagged ("u", Transit.String uuid)));
  let contains text needle =
    let rec search index =
      index + String.length needle <= String.length text
      && (String.sub text index (String.length needle) = needle || search (index + 1))
    in
    search 0
  in
  (* scalar roots are wrapped in a {"~#'": ...} verbose quoting *)
  let verbose = Transit.to_string ~mode:Transit.Verbose instant_rep in
  if not (contains verbose "\"~t") then
    failf "verbose Instant should encode as ~t<iso>, got %s" verbose;
  let verbose_uuid = Transit.to_string ~mode:Transit.Verbose uuid_rep in
  if not (contains verbose_uuid "\"~u") then
    failf "verbose Uuid should encode as ~u<uuid>, got %s" verbose_uuid

let test_sqlite_storage_raw_layout_after_transact () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite raw storage layout test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let schema =
        [ "name", unique_identity
        ; "age", indexed
        ; "aka", many
        ; "friend", ref_attr
        ; "tag", many
        ]
      in
      let conn = create_conn ~schema ~storage () in
      ignore
        (transact_conn
           conn
           ([ Add (Entity_id (eid 1L), "name", String "Ivan")
            ; Add (Entity_id (eid 1L), "age", Int64 15L)
            ; Add (Entity_id (eid 1L), "aka", String "Devil")
            ; Add (Entity_id (eid 1L), "aka", String "Tupen")
            ; Add (Entity_id (eid 1L), "friend", Ref (eid 2L))
            ; Add (Entity_id (eid 2L), "name", String "Petr")
            ; Add (Entity_id (eid 2L), "age", Int64 37L)
            ]
            @ List.init 40 (fun index ->
              Add (Entity_id (eid 1L), "tag", String ("tag-" ^ string_of_int index)))));
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 2L), "aka", String "Czar")
           ; Add (Entity_id (eid 3L), "name", String "Nikolai")
           ; Add (Entity_id (eid 1L), "tag", String "tail-tag")
           ]);
      assert_equal_int
        "SQLite kvs should contain root and tail rows"
        1
        (select_single_int db_path "select count(*) from kvs where addr = 0;");
      assert_equal_int
        "SQLite kvs should contain transaction tail row"
        1
        (select_single_int db_path "select count(*) from kvs where addr = 1;");
      if select_single_int db_path "select count(*) from kvs where addresses is not null;" <= 0 then
        failwith "SQLite storage nodes should expose branch addresses in the Logseq addresses JSON column";
      assert_equal_int
        "SQLite storage should not write OCaml marshal payloads"
        0
        (select_single_int
           db_path
           ("select count(*) from kvs where content like " ^ sql_quote (ocaml_payload_prefix ^ "%") ^ ";"));
      let root_content =
        Option.value
          ~default:""
          (select_single_string db_path "select content from kvs where addr = 0;")
      in
      let tail_content =
        Option.value
          ~default:""
          (select_single_string db_path "select content from kvs where addr = 1;")
      in
      let root = transit_of_sqlite_content "root row" root_content in
      List.iter
        (fun key -> assert_transit_has_key "SQLite root Transit metadata" key root)
        [ "schema"
        ; "max-eid"
        ; "max-tx"
        ; "eavt"
        ; "aevt"
        ; "avet"
        ; "max-addr"
        ; "branching-factor"
        ; "ref-type"
        ];
      ignore (expect_transit_map "SQLite root row" root);
      let schema_value =
        match transit_lookup "schema" root with
        | Some schema -> schema
        | None -> failwith "SQLite root Transit metadata should include :schema"
      in
      List.iter
        (fun attr -> assert_transit_has_key "SQLite root Transit schema" attr schema_value)
        [ "name"; "age"; "aka"; "friend"; "tag" ];
      let eavt_address =
        expect_transit_int
          "SQLite root :eavt"
          (Option.value ~default:Transit.Null (transit_lookup "eavt" root))
      in
      let aevt_address =
        expect_transit_int
          "SQLite root :aevt"
          (Option.value ~default:Transit.Null (transit_lookup "aevt" root))
      in
      let avet_address =
        expect_transit_int
          "SQLite root :avet"
          (Option.value ~default:Transit.Null (transit_lookup "avet" root))
      in
      if eavt_address = aevt_address || eavt_address = avet_address || aevt_address = avet_address then
        failwith "SQLite root row should point at three distinct index roots";
      List.iter
        (fun (label, address) ->
          match
            select_single_string
              db_path
              ("select content from kvs where addr = " ^ string_of_int address ^ ";")
          with
          | Some content ->
            let node = transit_of_sqlite_content (label ^ " index root row") content in
            assert_transit_has_key (label ^ " index root row") "keys" node
          | None -> failf "%s index root address is missing from SQLite: %d" label address)
        [ "EAVT", eavt_address; "AEVT", aevt_address; "AVET", avet_address ];
      let tail = transit_of_sqlite_content "tail row" tail_content in
      let tail_groups = expect_transit_array "SQLite tail row" tail in
      let has_fact e a v =
        List.exists
          (List.exists
             (function
               | Transit.Array [ entity; attr; value; _tx ] ->
                 Some e = transit_int entity && transit_key attr = Some a && value = v
               | _ -> false))
          (List.map (expect_transit_array "SQLite tail transaction group") tail_groups)
      in
      assert_equal_int "SQLite tail should contain one transaction group" 1 (List.length tail_groups);
      if not (has_fact 2 "aka" (Transit.String "Czar")) then
        failwith "SQLite tail should contain Petr aka datom";
      if not (has_fact 3 "name" (Transit.String "Nikolai")) then
        failwith "SQLite tail should contain Nikolai name datom";
      if not (has_fact 1 "tag" (Transit.String "tail-tag")) then
        failwith "SQLite tail should contain the latest tag datom";
      match restore_conn (sqlite_storage db_path) with
      | None -> failwith "SQLite storage should restore raw-layout test db"
      | Some restored ->
        assert_equal_query
          "SQLite restored db should replay raw tail data"
          [ [ Result_value (String "Petr") ] ]
          (q_string
             (conn_db restored)
             "[:find ?friend-name
               :where [?e :name \"Ivan\"]
                      [?e :friend ?friend]
                      [?friend :name ?friend-name]]"))

let test_sqlite_storage_does_not_require_sqlite3_binary () =
  with_temp_db (fun db_path ->
    without_path (fun () ->
      let storage = Sqlite_storage.storage db_path in
      storage.storage_store [ "2", Storage_tail [] ];
      match storage.storage_restore "2" with
      | Some (Storage_tail []) -> ()
      | Some _ -> failwith "SQLite storage should keep payloads without sqlite3 binary"
      | None -> failwith "SQLite storage should not require sqlite3 binary"))

let test_sqlite_storage_store_and_delete_are_separate () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage explicit delete test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = Sqlite_storage.storage db_path in
      storage.storage_store [ "2", Storage_tail [] ];
      storage.storage_store [ "3", Storage_tail [] ];
      (match storage.storage_restore "2" with
       | Some (Storage_tail []) -> ()
       | Some _ -> failwith "SQLite storage should keep the original payload"
       | None -> failwith "SQLite storage store should not delete addresses");
      assert_equal
        "storage addresses before explicit delete"
        "2,3"
        (String.concat "," (Internal.storage_addresses storage));
      storage.storage_delete [ "2" ];
      assert_equal
        "storage addresses after explicit delete"
        "3"
        (String.concat "," (Internal.storage_addresses storage)))

let test_sqlite_storage_backed_connections_query_and_transact_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed query/transact test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let schema =
        [ "name", unique_identity
        ; "age", indexed
        ; "aka", many
        ; "friend", ref_attr
        ]
      in
      let conn = create_conn ~schema ~storage () in
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 1L), "name", String "Ivan")
           ; Add (Entity_id (eid 1L), "age", Int64 15L)
           ; Add (Entity_id (eid 1L), "aka", String "Devil")
           ; Add (Entity_id (eid 1L), "aka", String "Tupen")
           ; Add (Entity_id (eid 1L), "friend", Ref (eid 2L))
           ; Add (Entity_id (eid 2L), "name", String "Petr")
           ; Add (Entity_id (eid 2L), "age", Int64 37L)
           ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore a connection after persisted transactions"
      in
      assert_equal_query
        "restored SQLite conn queries joins"
        [ [ Result_value (String "Petr") ] ]
        (q_string
           (conn_db restored)
           "[:find ?friend-name
             :where [?e :name \"Ivan\"]
                    [?e :friend ?friend]
                    [?friend :name ?friend-name]]");
      assert_equal_query
        "restored SQLite conn queries cardinality-many attrs"
        [ [ Result_value (String "Devil") ]; [ Result_value (String "Tupen") ] ]
        (q_string
           (conn_db restored)
           "[:find ?aka :where [1 :aka ?aka]]");
      assert_equal_query
        "restored SQLite conn queries transaction ids"
        [ [ Result_value (String "Ivan"); Result_entity (eid (Int64.add (Tx_id.to_int64 tx0) 1L)) ] ]
        (q_string
           (conn_db restored)
           "[:find ?name ?tx :where [1 :name ?name ?tx]]");
      ignore
        (transact_conn
           restored
           [ Add (Lookup_ref ("name", String "Ivan"), "age", Int64 16L)
           ; Retract (Entity_id (eid 1L), "aka", Some (String "Devil"))
           ]);
      let restored_again =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore db after transact on restored conn"
      in
      assert_equal_query
        "SQLite storage persists lookup-ref transact after restore"
        [ [ Result_entity (eid 1L); Result_value (Int64 16L) ] ]
        (q_string
           restored_again
           "[:find ?e ?age
             :where [?e :name \"Ivan\"]
                    [?e :age ?age]]");
      assert_equal_query
        "SQLite storage persists retracts after restore"
        [ [ Result_value (String "Tupen") ] ]
        (q_string restored_again "[:find ?aka :where [1 :aka ?aka]]"))

(* Restore must rebuild the full avet index, including ref-attr values: a
   reverse-attr (_attr) pattern resolves through avet (attr, value) -> e *)
let test_sqlite_storage_restored_reverse_ref_lookup () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite restored reverse-ref lookup test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let schema = [ "name", unique_identity; "friend", ref_attr; "parent", ref_attr ] in
      let conn = create_conn ~schema ~storage () in
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 1L), "name", String "Ivan")
           ; Add (Entity_id (eid 2L), "name", String "Petr")
           ; Add (Entity_id (eid 2L), "friend", Ref (eid 1L))
           ; Add (Entity_id (eid 3L), "name", String "Anna")
           ; Add (Entity_id (eid 3L), "parent", Ref (eid 1L))
           ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore a connection for reverse-ref lookup"
      in
      let restored_db = conn_db restored in
      (* avet lookup by ref value: datoms whose v is (Ref (eid 1L)) *)
      let friend_refs =
        datoms ~a:"friend" restored_db Avet
        |> List.filter (fun d -> d.v = Ref (eid 1L))
      in
      if List.map (fun d -> d.e, d.a, d.v) friend_refs <> [ (eid 2L), "friend", Ref (eid 1L) ] then
        failwith "SQLite restored avet should index ref-attr values";
      (* _attr pattern: who references entity 1 via :friend *)
      assert_equal_query
        "restored SQLite conn answers reverse-ref patterns"
        [ [ Result_value (String "Petr") ] ]
        (q_string
           restored_db
           "[:find ?name
             :where [1 :_friend ?child]
                    [?child :name ?name]]");
      assert_equal_query
        "restored SQLite conn answers reverse-ref patterns for parent"
        [ [ Result_value (String "Anna") ] ]
        (q_string
           restored_db
           "[:find ?name
             :where [1 :_parent ?child]
                    [?child :name ?name]]"))

let test_sqlite_storage_backed_connections_filter_entity_rules_and_repeated_transacts () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed filter/entity/rules test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let schema =
        [ "name", unique_identity
        ; "age", indexed
        ; "aka", many
        ; "tag", many
        ; "password", indexed
        ; "friend", ref_attr
        ]
      in
      let conn = create_conn ~schema ~storage () in
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 1L), "name", String "Ivan")
           ; Add (Entity_id (eid 1L), "age", Int64 25L)
           ; Add (Entity_id (eid 1L), "aka", String "Terrible")
           ; Add (Entity_id (eid 1L), "aka", String "IV")
           ; Add (Entity_id (eid 1L), "password", String "<PROTECTED>")
           ; Add (Entity_id (eid 1L), "friend", Ref (eid 2L))
           ; Add (Entity_id (eid 2L), "name", String "Petr")
           ; Add (Entity_id (eid 2L), "age", Int64 37L)
           ; Add (Entity_id (eid 2L), "password", String "<SECRET>")
           ; Add (Entity_id (eid 3L), "name", String "Nikolai")
           ; Add (Entity_id (eid 3L), "age", Int64 7L)
           ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn for filter/entity/rules test"
      in
      let visible =
        filter (conn_db restored) (fun _ datom -> datom.a <> "password" && datom.e <> eid 3L)
      in
      assert_equal_query
        "SQLite restored filtered db hides password attrs in queries"
        []
        (q_string visible "[:find ?password :where [_ :password ?password]]");
      assert_equal_query
        "SQLite restored filtered db hides filtered entities in joins"
        [ [ Result_value (String "Ivan") ]; [ Result_value (String "Petr") ] ]
        (q_string visible "[:find ?name :where [?e :name ?name]]");
      (match entity visible (Lookup_ref ("name", String "Ivan")) with
       | None -> failwith "SQLite restored filtered db should resolve visible lookup refs"
       | Some entity ->
         (match entity_attr entity "password" with
          | None -> ()
          | Some _ -> failwith "SQLite restored filtered entity should hide password attr");
         (match entity_attr entity "friend" with
          | Some (One_entity friend) when friend.db_id = Some (Entity_id (eid 2L)) -> ()
          | _ -> failwith "SQLite restored filtered entity should navigate visible refs"));
      assert_equal_query
        "SQLite restored db supports structured rule queries"
        [ [ Result_value (String "Petr") ] ]
        (q
           (conn_db restored)
           (Query.v
              ~rules:
                [ { rule_name = "friend-name"
                  ; rule_params = [ "e"; "friend_name" ]
                  ; rule_body =
                      [ Clause.pattern (QVar "e") (QAttr "friend") (QVar "friend")
                      ; Clause.pattern (QVar "friend") (QAttr "name") (QVar "friend_name")
                      ]
                  }
                ]
              [ Find_var "friend_name" ]
              [ Clause.pattern (QVar "e") (QAttr "name") (QValue (String "Ivan"))
              ; Clause.rule_call "friend-name" [ (QVar "e"); (QVar "friend_name") ]
              ]));
      let friend_name_rules =
        [ { rule_name = "friend-name"
          ; rule_params = [ "e"; "friend_name" ]
          ; rule_body =
              [ Clause.pattern (QVar "e") (QAttr "friend") (QVar "friend") ; (Clause.pattern) (QVar "friend") (QAttr "name") (QVar "friend_name")
              ]
          }
        ]
      in
      assert_equal_query
        "SQLite restored db supports parsed rule inputs supplied through %"
        [ [ Result_value (String "Petr") ] ]
        (q_string
           ~inputs:[ Arg_rules friend_name_rules ]
           (conn_db restored)
           "[:find ?friend-name
             :in $ %
             :where [?e :name \"Ivan\"]
                    (friend-name ?e ?friend-name)]");
      ignore
        (transact_conn
           restored
           [ Add (Lookup_ref ("name", String "Ivan"), "tag", String "restored")
           ; Add (Entity_id (eid 4L), "name", String "Nina")
           ; Add (Entity_id (eid 4L), "age", Int64 42L)
           ; Add (Lookup_ref ("name", String "Ivan"), "friend", Ref (eid 4L))
           ]);
      let restored_again =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn after repeated transacts"
      in
      assert_equal_query
        "SQLite storage persists repeated lookup-ref transacts"
        [ [ Result_value (String "restored") ] ]
        (q_string
           (conn_db restored_again)
           "[:find ?tag :where [?e :name \"Ivan\"] [?e :tag ?tag]]");
      assert_equal_query
        "SQLite storage persists cardinality-one ref replacement"
        [ [ Result_value (String "Nina") ] ]
        (q_string
           (conn_db restored_again)
           "[:find ?friend-name
             :where [?e :name \"Ivan\"]
                    [?e :friend ?friend]
                    [?friend :name ?friend-name]]"))

let test_sqlite_storage_backed_connections_index_query_and_transact_parity () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed index/query/transact test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn = create_conn ~schema:[ "name", indexed; "age", indexed; "path", indexed ] ~storage () in
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 1L), "name", String "Petr")
           ; Add (Entity_id (eid 1L), "age", Int64 44L)
           ; Add (Entity_id (eid 1L), "path", List [ Int64 1L; Int64 2L ])
           ; Add (Entity_id (eid 2L), "name", String "Ivan")
           ; Add (Entity_id (eid 2L), "age", Int64 25L)
           ; Add (Entity_id (eid 2L), "path", List [ Int64 1L; Int64 2L; Int64 3L ])
           ; Add (Entity_id (eid 3L), "name", String "Sergey")
           ; Add (Entity_id (eid 3L), "age", Int64 11L)
           ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn for index/query/transact parity"
      in
      let restored_db = conn_db restored in
      assert_equal_triples
        "SQLite restored db preserves AEVT order"
        [ (eid 1L), "age", Int64 44L
        ; (eid 2L), "age", Int64 25L
        ; (eid 3L), "age", Int64 11L
        ; (eid 1L), "name", String "Petr"
        ; (eid 2L), "name", String "Ivan"
        ; (eid 3L), "name", String "Sergey"
        ; (eid 1L), "path", List [ Int64 1L; Int64 2L ]
        ; (eid 2L), "path", List [ Int64 1L; Int64 2L; Int64 3L ]
        ]
        (datoms restored_db Aevt);
      assert_equal_triples
        "SQLite restored db supports AVET seek across attrs"
        [ (eid 3L), "age", Int64 11L
        ; (eid 2L), "age", Int64 25L
        ; (eid 1L), "age", Int64 44L
        ; (eid 2L), "name", String "Ivan"
        ; (eid 1L), "name", String "Petr"
        ; (eid 3L), "name", String "Sergey"
        ; (eid 1L), "path", List [ Int64 1L; Int64 2L ]
        ; (eid 2L), "path", List [ Int64 1L; Int64 2L; Int64 3L ]
        ]
        (seek_datoms ~a:"age" ~v:(Int64 10L) restored_db Avet);
      assert_equal_triples
        "SQLite restored db supports AVET reverse seek"
        [ (eid 1L), "name", String "Petr"
        ; (eid 2L), "name", String "Ivan"
        ; (eid 1L), "age", Int64 44L
        ; (eid 2L), "age", Int64 25L
        ; (eid 3L), "age", Int64 11L
        ]
        (rseek_datoms ~a:"name" ~v:(String "Petr") restored_db Avet);
      assert_equal_triples
        "SQLite restored db supports index ranges"
        [ (eid 2L), "name", String "Ivan"; (eid 1L), "name", String "Petr" ]
        (index_range ~start:(String "I") ~stop:(String "Q") restored_db "name");
      assert_equal_query
        "SQLite restored db query sees indexed list values exactly"
        [ [ Result_entity (eid 1L) ] ]
        (q_string restored_db "[:find ?e :where [?e :path (1 2)]]");
      ignore
        (transact_conn
           restored
           [ Add (Entity_id (eid 4L), "name", String "Nina")
           ; Add (Entity_id (eid 4L), "age", Int64 42L)
           ; Add (Entity_id (eid 4L), "path", List [ Int64 2L ])
           ]);
      let restored_again =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore db after index parity transact"
      in
      assert_equal_query
        "SQLite storage persists later indexed transacts for queries"
        [ [ Result_value (String "Nina") ] ]
        (q_string restored_again "[:find ?name :where [?e :age 42] [?e :name ?name]]");
      assert_equal_triples
        "SQLite storage persists later indexed transacts for AVET"
        [ (eid 4L), "age", Int64 42L; (eid 1L), "age", Int64 44L ]
        (index_range ~start:(Int64 42L) ~stop:(Int64 44L) restored_again "age"))

let test_sqlite_storage_backed_composite_values_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed composite value test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let profile =
        Map
          [ Keyword "tags", Vector [ String "alpha"; String "beta" ]
          ; Keyword "prefs", Map [ Keyword "theme", String "dark"; Keyword "pins", Vector [ Int64 1L; Int64 2L ] ]
          ]
      in
      let conn = create_conn ~schema:[ "profile", indexed ] ~storage () in
      ignore (transact_conn conn [ Add (Entity_id (eid 1L), "profile", profile) ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn for composite value test"
      in
      let restored_db = conn_db restored in
      assert_equal_query
        "SQLite restored db queries map-of-vector datom values by structural equality"
        [ [ Result_entity (eid 1L) ] ]
        (q_string
           restored_db
           "[:find ?e :where [?e :profile {:tags [\"alpha\" \"beta\"] :prefs {:pins [1 2] :theme \"dark\"}}]]");
      assert_equal_query
        "SQLite restored db reads nested vector values out of map datom values"
        [ [ Result_value (Vector [ Int64 1L; Int64 2L ]) ] ]
        (q_string
           restored_db
           "[:find ?pins :where [?e :profile ?profile] [(get ?profile :prefs) ?prefs] [(get ?prefs :pins) ?pins]]");
      assert_equal_query
        "SQLite restored db uses map datom values in AVET lookups"
        [ [ Result_entity (eid 1L) ] ]
        (q_string
           restored_db
           "[:find ?e :where [?e :profile {:prefs {:theme \"dark\" :pins [1 2]} :tags [\"alpha\" \"beta\"]}]]"))

let test_sqlite_storage_backed_query_result_shapes_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed query result-shape test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn = create_conn ~schema:[ "name", indexed; "age", indexed ] ~storage () in
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 1L), "name", String "Petr")
           ; Add (Entity_id (eid 1L), "age", Int64 44L)
           ; Add (Entity_id (eid 2L), "name", String "Ivan")
           ; Add (Entity_id (eid 2L), "age", Int64 25L)
           ; Add (Entity_id (eid 3L), "name", String "Sergey")
           ; Add (Entity_id (eid 3L), "age", Int64 11L)
           ]);
      let db =
        match restore_conn storage with
        | Some conn -> conn_db conn
        | None -> failwith "SQLite storage should restore conn for query result-shape test"
      in
      let collection_names =
        match q_return_string db "[:find [?name ...] :where [_ :name ?name]]" with
        | Query_collection rows -> List.sort compare rows
        | _ -> []
      in
      if
        collection_names
        <> [ Result_value (String "Ivan")
           ; Result_value (String "Petr")
           ; Result_value (String "Sergey")
           ]
      then failwith "SQLite restored db should support collection find specs";
      if
        q_return_string db "[:find (count ?name) . :where [_ :name ?name]]"
        <> Query_scalar (Some (Result_value (Int64 3L)))
      then failwith "SQLite restored db should support scalar aggregate find specs";
      let relation_maps =
        match
          q_return_map_string
            db
            "[:find ?name ?age
              :keys n a
              :where [?e :name ?name]
                     [?e :age ?age]]"
        with
        | Query_relation_maps rows -> List.sort compare rows
        | _ -> []
      in
      if
        relation_maps
        <> List.sort
             compare
             [ [ Keyword "a", Result_value (Int64 25L); Keyword "n", Result_value (String "Ivan") ]
             ; [ Keyword "a", Result_value (Int64 44L); Keyword "n", Result_value (String "Petr") ]
             ; [ Keyword "a", Result_value (Int64 11L); Keyword "n", Result_value (String "Sergey") ]
             ]
      then failwith "SQLite restored db should support relation return maps";
      if
        q_return_map_string
          db
          "[:find [?name ?age]
            :strs n a
            :where [?e :name ?name]
                   [(= ?name \"Ivan\")]
                   [?e :age ?age]]"
        <> Query_tuple_map (Some [ String "a", Result_value (Int64 25L); String "n", Result_value (String "Ivan") ])
      then failwith "SQLite restored db should support tuple return maps")

let test_sqlite_storage_backed_lookup_ref_transacts_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed lookup-ref transact test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn =
        create_conn
          ~schema:[ "name", unique_identity; "email", unique_identity; "friend", ref_attr; "friends", ref_many; "age", indexed ]
          ~storage
          ()
      in
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 1L), "name", String "Ivan")
           ; Add (Entity_id (eid 1L), "email", String "ivan@example.com")
           ; Add (Entity_id (eid 2L), "name", String "Petr")
           ; Add (Entity_id (eid 2L), "email", String "petr@example.com")
           ; Add (Entity_id (eid 3L), "name", String "Oleg")
           ; Add (Entity_id (eid 3L), "email", String "oleg@example.com")
           ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn for lookup-ref transact test"
      in
      ignore
        (transact_conn
           restored
           [ Add (Lookup_ref ("name", String "Ivan"), "age", Int64 35L)
           ; Add (Lookup_ref ("email", String "ivan@example.com"), "friend", Ref_to (Lookup_ref ("name", String "Petr")))
           ; Add (Lookup_ref ("name", String "Ivan"), "friends", Ref_to (Lookup_ref ("name", String "Petr")))
           ; Add (Lookup_ref ("name", String "Ivan"), "friends", Ref_to (Lookup_ref ("name", String "Oleg")))
           ]);
      let restored_again =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn after lookup-ref transacts"
      in
      assert_equal_query
        "SQLite storage persists lookup-ref add entity ids"
        [ [ Result_value (Int64 35L) ] ]
        (q_string
           (conn_db restored_again)
           "[:find ?age :where [[:name \"Ivan\"] :age ?age]]");
      assert_equal_query
        "SQLite storage persists lookup-ref ref values"
        [ [ Result_value (String "Petr") ] ]
        (q_string
           (conn_db restored_again)
           "[:find ?name
             :where [[:name \"Ivan\"] :friend ?friend]
                    [?friend :name ?name]]");
      assert_equal_query
        "SQLite storage persists lookup-ref cardinality-many ref values"
        [ [ Result_value (String "Oleg") ]; [ Result_value (String "Petr") ] ]
        (q_string
           (conn_db restored_again)
           "[:find ?name
             :where [[:name \"Ivan\"] :friends ?friend]
                    [?friend :name ?name]]");
      ignore
        (transact_conn
           restored_again
           [ CompareAndSet
               ( Lookup_ref ("name", String "Ivan")
               , "friend"
               , Some (Ref_to (Lookup_ref ("name", String "Petr")))
               , Ref_to (Lookup_ref ("name", String "Oleg")) )
           ; Retract (Lookup_ref ("name", String "Ivan"), "age", Some (Int64 35L))
           ]);
      let final_db =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore final lookup-ref db"
      in
      assert_equal_query
        "SQLite storage persists lookup-ref CAS ref updates"
        [ [ Result_value (String "Oleg") ] ]
        (q_string
           final_db
           "[:find ?name
             :where [[:name \"Ivan\"] :friend ?friend]
                    [?friend :name ?name]]");
      assert_equal_query
        "SQLite storage persists lookup-ref retracts"
        []
        (q_string final_db "[:find ?age :where [[:name \"Ivan\"] :age ?age]]"))

let test_sqlite_storage_backed_not_or_queries_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed not/or query test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn = create_conn ~schema:[ "name", indexed; "age", indexed ] ~storage () in
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 1L), "name", String "Ivan")
           ; Add (Entity_id (eid 1L), "age", Int64 10L)
           ; Add (Entity_id (eid 2L), "name", String "Ivan")
           ; Add (Entity_id (eid 2L), "age", Int64 20L)
           ; Add (Entity_id (eid 3L), "name", String "Oleg")
           ; Add (Entity_id (eid 3L), "age", Int64 10L)
           ; Add (Entity_id (eid 4L), "name", String "Oleg")
           ; Add (Entity_id (eid 4L), "age", Int64 20L)
           ]);
      let db =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore db for not/or queries"
      in
      assert_equal_query
        "SQLite restored db supports not query clauses"
        [ [ Result_entity (eid 3L) ]; [ Result_entity (eid 4L) ] ]
        (q_string db "[:find ?e :where [?e :name] (not [?e :name \"Ivan\"])]");
      assert_equal_query
        "SQLite restored db supports not-join query clauses"
        [ [ Result_entity (eid 1L); Result_value (Int64 10L) ]
        ; [ Result_entity (eid 2L); Result_value (Int64 20L) ]
        ]
        (q_string
           db
           "[:find ?e ?a
             :where [?e :name]
                    [?e :age ?a]
                    (not-join [?e]
                      [?e :name \"Oleg\"]
                      [?e :age ?a])]");
      assert_equal_query
        "SQLite restored db supports or query clauses"
        [ [ Result_entity (eid 1L) ]; [ Result_entity (eid 3L) ]; [ Result_entity (eid 4L) ] ]
        (q_string db "[:find ?e :where (or [?e :name \"Oleg\"] [?e :age 10])]");
      assert_equal_query
        "SQLite restored db supports or-join query clauses"
        [ [ Result_entity (eid 1L) ]; [ Result_entity (eid 3L) ]; [ Result_entity (eid 4L) ] ]
        (q_string
           db
           "[:find ?e
             :in $ ?a
             :where (or-join [?e ?a]
                      [?e :age ?a]
                      [?e :name \"Oleg\"])]"
           ~inputs:[ Arg_scalar (Result_value (Int64 10L)) ]))

let test_sqlite_storage_backed_transact_history_and_current_tx_parity () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed transact/history/current-tx test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn =
        create_conn
          ~schema:
            [ "name", unique_identity
            ; "created-at", ref_attr
            ; "source", indexed
            ; "secret", no_history
            ]
          ~storage
          ()
      in
      let report =
        transact_conn
          ~tx_meta:[ "source", String "sqlite-parity" ]
          conn
          [ Entity
              { db_id = Some (Temp_id "ivan")
              ; attrs =
                  [ "name", One_value (String "Ivan")
                  ; "created-at", One_value TxRef
                  ; "secret", One_value (String "alpha")
                  ]
              }
          ; Add (CurrentTx, "source", String "initial")
          ]
      in
      if report.tx_meta <> [ "source", String "sqlite-parity" ] then
        failwith "SQLite storage-backed transact should preserve tx metadata in reports";
      if resolve_tempid report.tempids "ivan" <> Some (eid 1L) then
        failwith "SQLite storage-backed transact should expose resolved entity tempids";
      if resolve_tempid report.tempids "db/current-tx" <> Some (eid (Int64.add (Tx_id.to_int64 tx0) 1L)) then
        failwith "SQLite storage-backed transact should expose current tx tempid";
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn for transact/history/current-tx test"
      in
      assert_equal_query
        "SQLite restored db queries current-tx ref facts"
        [ [ Result_value (String "initial") ] ]
        (q_string
           (conn_db restored)
           "[:find ?source
             :where [?e :name \"Ivan\"]
                    [?e :created-at ?tx]
                    [?tx :source ?source]]");
      ignore
        (transact_conn
           restored
           [ Add (Lookup_ref ("name", String "Ivan"), "name", String "Petr")
           ; Add (Lookup_ref ("name", String "Petr"), "secret", String "beta")
           ]);
      let db =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore db after history transact"
      in
      assert_equal_query
        "SQLite storage persists cardinality-one replacement after restore"
        [ [ Result_value (String "Petr") ] ]
        (q_string db "[:find ?name :where [?e :name ?name]]");
      assert_equal_tx_flags
        "SQLite restored db exposes current name facts"
        [ (eid 1L), "name", String "Petr", true ]
        (datoms ~a:"name" db Eavt);
      assert_equal_triples
        "SQLite restored db exposes current no-history facts"
        [ (eid 1L), "secret", String "beta" ]
        (datoms ~a:"secret" db Eavt);
      assert_equal_query
        "SQLite restored active db keeps latest no-history value"
        [ [ Result_value (String "beta") ] ]
        (q_string db "[:find ?secret :where [?e :name \"Petr\"] [?e :secret ?secret]]"))

let test_sqlite_storage_backed_transact_cljc_batch_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed transact.cljc batch: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn =
        create_conn
          ~schema:
            [ "name", unique_identity
            ; "age", indexed
            ; "aka", many
            ; "friend", ref_attr
            ; "created-at", ref_attr
            ; "tx/source", indexed
            ; "label", many
            ]
          ~storage
          ()
      in
      ignore
        (transact_conn
           conn
           [ Entity
               { db_id = Some (Entity_id (eid 1L))
               ; attrs =
                   [ "name", One_value (String "Ivan")
                   ; "age", One_value (Int64 15L)
                   ; "aka", Many_values [ String "Devil"; String "Tupen" ]
                   ; "friend", One_value (Ref (eid 2L))
                   ; "created-at", One_value TxRef
                   ]
               }
           ; Entity
               { db_id = Some (Entity_id (eid 2L))
               ; attrs = [ "name", One_value (String "Petr"); "age", One_value (Int64 37L) ]
               }
           ; Add (CurrentTx, "tx/source", String "initial")
           ; Call (fun _ -> [ Entity { db_id = None; attrs = [ "name", One_value (String "Generated") ] } ])
           ]);
      ignore
        (transact_conn
           conn
           [ CompareAndSet (Entity_id (eid 1L), "age", Some (Int64 15L), Int64 16L)
           ; CompareAndSet (Entity_id (eid 1L), "label", None, String "fresh")
           ; Retract (Entity_id (eid 1L), "aka", Some (String "Devil"))
           ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore transact.cljc batch connection"
      in
      assert_equal_query
        "SQLite restored db keeps cardinality-one replacement and CAS results"
        [ [ Result_value (String "Ivan"); Result_value (Int64 16L); Result_value (String "fresh") ] ]
        (q_string
           (conn_db restored)
           "[:find ?name ?age ?label
             :where [1 :name ?name]
                    [1 :age ?age]
                    [1 :label ?label]]");
      assert_equal_query
        "SQLite restored db keeps cardinality-many retraction results"
        [ [ Result_value (String "Tupen") ] ]
        (q_string (conn_db restored) "[:find ?aka :where [1 :aka ?aka]]");
      assert_equal_query
        "SQLite restored db can query current tx facts from transacted refs"
        [ [ Result_value (String "initial") ] ]
        (q_string
           (conn_db restored)
           "[:find ?source
             :where [1 :created-at ?tx]
                    [?tx :tx/source ?source]]");
      assert_equal_query
        "SQLite restored db persists transaction function entity output"
        [ [ Result_entity (eid 3L) ] ]
        (q_string (conn_db restored) "[:find ?e :where [?e :name \"Generated\"]]");
      let second_report =
        transact_conn
          restored
          [ RetractAttr (Entity_id (eid 1L), "aka")
          ; RetractEntity (Entity_id (eid 2L))
          ; Entity
              { db_id = Some (Temp_id "oleg")
              ; attrs =
                  [ "name", One_value (String "Oleg")
                  ; "created-at", One_value TxRef
                  ]
              }
          ; Add (CurrentTx, "tx/source", String "second")
          ]
      in
      let oleg_id =
        match resolve_tempid second_report.tempids "oleg" with
        | Some entity_id -> entity_id
        | None -> failwith "SQLite storage-backed transact should expose tempids after restore"
      in
      let db =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore transact.cljc batch db"
      in
      assert_equal_query
        "SQLite second restore persists retractAttribute and retractEntity effects"
        [ [ Result_entity (eid 1L) ]; [ Result_entity (eid 3L) ]; [ Result_entity oleg_id ] ]
        (q_string db "[:find ?e :where [?e :name]]");
      assert_equal_triples
        "SQLite second restore removes incoming refs to retracted entities"
        []
        (datoms ~e:(eid 1L) ~a:"friend" db Eavt);
      assert_equal_query
        "SQLite second restore queries tempid entity current-tx facts"
        [ [ Result_value (String "second") ] ]
        (q_string
           db
           "[:find ?source
             :where [?e :name \"Oleg\"]
                    [?e :created-at ?tx]
                    [?tx :tx/source ?source]]"))

let test_sqlite_storage_backed_pull_sources_and_relation_inputs_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed pull/source/relation query test: sqlite3 is not available"
  else
    with_temp_db (fun people_path ->
      with_temp_db (fun score_path ->
        let people_storage = sqlite_storage people_path in
        let score_storage = sqlite_storage score_path in
        let people_conn =
          create_conn
            ~schema:[ "email", unique_identity; "name", indexed; "friend", ref_attr ]
            ~storage:people_storage
            ()
        in
        let score_conn =
          create_conn
            ~schema:[ "email", unique_identity; "score", indexed ]
            ~storage:score_storage
            ()
        in
        ignore
          (transact_conn
             people_conn
             [ Add (Entity_id (eid 1L), "email", String "ivan@example.com")
             ; Add (Entity_id (eid 1L), "name", String "Ivan")
             ; Add (Entity_id (eid 1L), "friend", Ref (eid 2L))
             ; Add (Entity_id (eid 2L), "email", String "petr@example.com")
             ; Add (Entity_id (eid 2L), "name", String "Petr")
             ]);
        ignore
          (transact_conn
             score_conn
             [ Add (Entity_id (eid 10L), "email", String "ivan@example.com")
             ; Add (Entity_id (eid 10L), "score", Int64 20L)
             ; Add (Entity_id (eid 11L), "email", String "petr@example.com")
             ; Add (Entity_id (eid 11L), "score", Int64 40L)
             ]);
        let people =
          match restore people_storage with
          | Some db -> db
          | None -> failwith "SQLite storage should restore people db"
        in
        let scores =
          match restore score_storage with
          | Some db -> db
          | None -> failwith "SQLite storage should restore score db"
        in
        assert_equal_query
          "SQLite restored named sources join across persisted dbs"
          [ [ Result_value (String "Ivan"); Result_value (Int64 20L) ]
          ; [ Result_value (String "Petr"); Result_value (Int64 40L) ]
          ]
          (q_sources_string
             people
             [ "scores", Db_source scores ]
             "[:find ?name ?score
               :in $ $scores
               :where [?person :email ?email]
                      [?person :name ?name]
                      [$scores ?row :email ?email]
                      [$scores ?row :score ?score]]");
        assert_equal_query
          "SQLite restored db joins relation inputs after persistence"
          [ [ Result_value (String "Petr"); Result_value (String "friend") ] ]
          (q_sources_string
             people
             [ "labels", Relation_source [ [ Result_value (String "petr@example.com"); Result_value (String "friend") ] ] ]
             "[:find ?name ?label
               :in $ $labels
               :where [?e :email ?email]
                      [?e :name ?name]
                      [$labels ?email ?label]]");
        (match pull_string people "[:name {:friend [:name]}]" (Lookup_ref ("email", String "ivan@example.com")) with
         | Some pulled ->
           if
             pulled.pulled_attrs
             <> [ Keyword "friend",
                  Pulled_entity
                    { pulled_id = eid 2L
                    ; pulled_attrs = [ Keyword "name", Pulled_scalar (String "Petr") ]
                    }
                ; Keyword "name", Pulled_scalar (String "Ivan")
                ]
           then failwith "SQLite restored db should support pull with refs"
         | None -> failwith "SQLite restored db should pull lookup-ref entities");
        if
          q_return_string
            people
            "[:find (pull ?e [:name {:friend [:name]}]) .
              :where [?e :email \"ivan@example.com\"]]"
          <> Query_scalar
               (Some
                  (Result_pull
                     { pulled_id = eid 1L
                     ; pulled_attrs =
                         [ Keyword "friend",
                           Pulled_entity
                             { pulled_id = eid 2L
                             ; pulled_attrs = [ Keyword "name", Pulled_scalar (String "Petr") ]
                             }
                         ; Keyword "name", Pulled_scalar (String "Ivan")
                         ]
                     }))
        then failwith "SQLite restored db should support pull find specs"))

let test_sqlite_storage_backed_reset_schema_and_compaction_parity () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed reset-schema/compaction test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn = create_conn ~schema:[ "name", indexed; "age", indexed ] ~storage () in
      ignore (transact_conn conn [ Add (Entity_id (eid 1L), "name", String "Ivan") ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn for reset-schema test"
      in
      ignore (reset_schema restored [ "name", indexed; "email", unique_identity ]);
      ignore
        (transact_conn
           restored
           [ Add (Entity_id (eid 1L), "email", String "ivan@example.com")
           ; Add (Temp_id "same-email", "email", String "ivan@example.com")
           ; Add (Temp_id "same-email", "name", String "Ivan Upserted")
           ]);
      let db =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore db after reset-schema"
      in
      (match List.assoc_opt "age" (schema db) with
       | None -> ()
       | Some _ -> failwith "SQLite reset_schema should persist removed schema attrs");
      if List.assoc_opt "email" (schema db) <> Some unique_identity then
        failwith "SQLite reset_schema should persist added unique attrs";
      assert_equal_query
        "SQLite reset schema persists unique identity tempid upsert semantics"
        [ [ Result_entity (eid 1L); Result_value (String "ivan@example.com"); Result_value (String "Ivan Upserted") ] ]
        (q_string db "[:find ?e ?email ?name :where [?e :email ?email] [?e :name ?name]]");
      assert_upstream_storage_addresses
        "SQLite reset schema compacts stale tail"
        (storage_addresses storage))

let test_sqlite_storage_backed_aggregates_and_upserts_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed aggregate/upsert test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn =
        create_conn
          ~schema:
            [ "name", unique_identity
            ; "email", unique_identity
            ; "slug", unique_identity
            ; "group", indexed
            ; "score", indexed
            ; "name+email", tuple_unique_identity [ "name"; "email" ]
            ]
          ~storage
          ()
      in
      ignore
        (transact_conn
           conn
           [ Entity
               { db_id = None
               ; attrs =
                   [ "name", One_value (String "Ivan")
                   ; "email", One_value (String "ivan@example.com")
                   ; "slug", One_value (String "ivan")
                   ; "group", One_value (String "red")
                   ; "score", One_value (Int64 10L)
                   ]
               }
           ; Entity
               { db_id = None
               ; attrs =
                   [ "name", One_value (String "Petr")
                   ; "email", One_value (String "petr@example.com")
                   ; "slug", One_value (String "petr")
                   ; "group", One_value (String "red")
                   ; "score", One_value (Int64 20L)
                   ]
               }
           ; Entity
               { db_id = None
               ; attrs =
                   [ "name", One_value (String "Oleg")
                   ; "email", One_value (String "oleg@example.com")
                   ; "slug", One_value (String "oleg")
                   ; "group", One_value (String "blue")
                   ; "score", One_value (Int64 5L)
                   ]
               }
           ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn for aggregate/upsert test"
      in
      assert_equal_query
        "SQLite restored db supports grouped aggregate queries"
        [ [ Result_value (String "blue"); Result_value (Int64 1L); Result_value (Int64 5L) ]
        ; [ Result_value (String "red"); Result_value (Int64 2L); Result_value (Int64 30L) ]
        ]
        (q_string
           (conn_db restored)
           "[:find ?group (count ?e) (sum ?score)
             :where [?e :group ?group]
                    [?e :score ?score]]");
      ignore
        (transact_conn
           restored
           [ Entity
               { db_id = None
               ; attrs =
                   [ "name", One_value (String "Ivan")
                   ; "email", One_value (String "ivan+updated@example.com")
                   ; "score", One_value (Int64 15L)
                   ]
               }
           ; Add (Temp_id "petr", "name", String "Petr")
           ; Add (Temp_id "petr", "score", Int64 25L)
           ; Add (Temp_id "oleg", "name", String "Oleg")
           ; Add (Temp_id "oleg", "email", String "oleg@example.com")
           ; Add (Temp_id "oleg", "group", String "green")
           ]);
      let db =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore aggregate/upsert db after transact"
      in
      assert_equal_query
        "SQLite restored db persists unique identity and tempid upserts"
        [ [ Result_entity (eid 1L)
          ; Result_value (String "Ivan")
          ; Result_value (String "ivan+updated@example.com")
          ; Result_value (String "red")
          ; Result_value (Int64 15L)
          ]
        ; [ Result_entity (eid 2L)
          ; Result_value (String "Petr")
          ; Result_value (String "petr@example.com")
          ; Result_value (String "red")
          ; Result_value (Int64 25L)
          ]
        ; [ Result_entity (eid 3L)
          ; Result_value (String "Oleg")
          ; Result_value (String "oleg@example.com")
          ; Result_value (String "green")
          ; Result_value (Int64 5L)
          ]
        ]
        (q_string
           db
           "[:find ?e ?name ?email ?group ?score
             :where [?e :name ?name]
                    [?e :email ?email]
                    [?e :group ?group]
                    [?e :score ?score]]");
      assert_equal_triples
        "SQLite restored db persists tuple identity datoms after upserts"
        [ (eid 1L), "name+email", Tuple [ Some (String "Ivan"); Some (String "ivan+updated@example.com") ]
        ; (eid 2L), "name+email", Tuple [ Some (String "Petr"); Some (String "petr@example.com") ]
        ; (eid 3L), "name+email", Tuple [ Some (String "Oleg"); Some (String "oleg@example.com") ]
        ]
        (datoms ~a:"name+email" db Eavt))

let test_sqlite_storage_backed_parsed_transact_and_query_pull_parity () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed parsed transact/query-pull test: sqlite3 is not available"
  else
    with_temp_db (fun people_path ->
      with_temp_db (fun score_path ->
        let people_storage = sqlite_storage people_path in
        let score_storage = sqlite_storage score_path in
        let people_conn =
          create_conn
            ~schema:
              [ "name", unique_identity
              ; "email", unique_identity
              ; "age", indexed
              ; "aka", many
              ; "friend", ref_attr
              ; "friends", ref_many
              ; "profile", component
              ; "bio", indexed
              ; "name+email", tuple_unique_identity [ "name"; "email" ]
              ]
            ~storage:people_storage
            ()
        in
        let score_conn =
          create_conn ~schema:[ "email", unique_identity; "score", indexed ] ~storage:score_storage ()
        in
        ignore
          (transact_conn_string
             people_conn
             "[{:db/id -1
                :name \"Ivan\"
                :email \"ivan@example.com\"
                :age 25
                :aka [\"Vanya\" \"IV\"]
                :friend -2
                :profile {:bio \"engineer\"}}
               {:db/id -2
                :name \"Petr\"
                :email \"petr@example.com\"
                :age 44}
               {:db/id -3
                :name \"Oleg\"
                :email \"oleg@example.com\"
                :age 11
                :friends [-1 -2]}
               [:db/add datomic.tx :source \"parsed\"]
               {:db/id datascript.tx :kind \"datascript\"}]");
        ignore
          (transact_conn_string
             score_conn
             "[{:db/id 10 :email \"ivan@example.com\" :score 20}
               {:db/id 11 :email \"petr@example.com\" :score 40}
               {:db/id 12 :email \"oleg@example.com\" :score 5}]");
        assert_equal_triples
          "SQLite live parsed transacts derive tuple attrs before persistence"
          [ (eid 1L), "name+email", Tuple [ Some (String "Ivan"); Some (String "ivan@example.com") ]
          ; (eid 2L), "name+email", Tuple [ Some (String "Petr"); Some (String "petr@example.com") ]
          ; (eid 4L), "name+email", Tuple [ Some (String "Oleg"); Some (String "oleg@example.com") ]
          ]
          (datoms ~a:"name+email" (conn_db people_conn) Eavt);
        let people =
          match restore people_storage with
          | Some db -> db
          | None -> failwith "SQLite storage should restore parsed people transactions"
        in
        let scores =
          match restore score_storage with
          | Some db -> db
          | None -> failwith "SQLite storage should restore parsed score transactions"
        in
        assert_equal_triples
          "SQLite parsed transacts persist derived tuple attrs"
          [ (eid 1L), "name+email", Tuple [ Some (String "Ivan"); Some (String "ivan@example.com") ]
          ; (eid 2L), "name+email", Tuple [ Some (String "Petr"); Some (String "petr@example.com") ]
          ; (eid 4L), "name+email", Tuple [ Some (String "Oleg"); Some (String "oleg@example.com") ]
          ]
          (datoms ~a:"name+email" people Eavt);
        assert_equal_query
          "SQLite restored db queries derived tuple attrs with tuple function output"
          [ [ Result_value (String "Ivan") ] ]
          (q_string
             people
             "[:find ?name
               :where [(tuple \"Ivan\" \"ivan@example.com\") ?lookup]
                      [?e :name+email ?lookup]
                      [?e :name ?name]]");
        assert_equal_query
          "SQLite parsed transacts persist nested component maps"
          [ [ Result_value (String "engineer") ] ]
          (q_string
             people
             "[:find ?bio
               :where [?e :name \"Ivan\"]
                      [?e :profile ?profile]
                      [?profile :bio ?bio]]");
        assert_equal_query
          "SQLite parsed transacts resolve current-tx aliases"
          [ [ Result_value (String "parsed"); Result_value (String "datascript") ] ]
          (q_string
             people
             "[:find ?source ?kind
               :where [?tx :source ?source]
                      [?tx :kind ?kind]]");
        assert_equal_query
          "SQLite restored db supports relation input bindings after parsed transact"
          [ [ Result_value (String "Ivan"); Result_value (Int64 25L) ]
          ; [ Result_value (String "Petr"); Result_value (Int64 44L) ]
          ]
          (q_string
             ~inputs:
               [ Arg_relation
                   [ [ Result_value (String "Ivan"); Result_value (Int64 18L) ]
                   ; [ Result_value (String "Petr"); Result_value (Int64 18L) ]
                   ; [ Result_value (String "Oleg"); Result_value (Int64 18L) ]
                   ]
               ]
             people
             "[:find ?name ?age
               :in $ [[?name ?min-age]]
               :where [?e :name ?name]
                      [?e :age ?age]
                      [(>= ?age ?min-age)]]");
        if
          q_return_string
            ~inputs:[ Arg_scalar (Result_value (List [ Keyword "name" ])) ]
            people
            "[:find (pull ?e ?pattern) .
              :in $ ?pattern
              :where [?e :email \"ivan@example.com\"]]"
          <> Query_scalar
               (Some
                  (Result_pull
                     { pulled_id = eid 1L
                     ; pulled_attrs = [ Keyword "name", Pulled_scalar (String "Ivan") ]
                     }))
        then failwith "SQLite restored db should support pull find specs with pattern inputs";
        if
          q_return_string
            ~inputs:[ Arg_scalar (Result_value (List [ Keyword "name" ])) ]
            people
            "[:find (pull ?e pattern) .
              :in $ pattern
              :where [(ground 1) ?e]]"
          <> Query_scalar
               (Some
                  (Result_pull
                     { pulled_id = eid 1L
                     ; pulled_attrs = [ Keyword "name", Pulled_scalar (String "Ivan") ]
                     }))
        then failwith "SQLite restored db should support symbolic pull pattern inputs";
        assert_equal_query
          "SQLite restored db supports pull with lookup-ref collection inputs"
          [ [ Result_value (Ref_to (Lookup_ref ("name", String "Ivan")))
            ; Result_value (Int64 25L)
            ; Result_pull
                { pulled_id = eid 1L
                ; pulled_attrs =
                    [ Keyword "db/id", Pulled_scalar (Int64 1L)
                    ; Keyword "name", Pulled_scalar (String "Ivan")
                    ]
                }
            ]
          ; [ Result_value (Ref_to (Lookup_ref ("name", String "Petr")))
            ; Result_value (Int64 44L)
            ; Result_pull
                { pulled_id = eid 2L
                ; pulled_attrs =
                    [ Keyword "db/id", Pulled_scalar (Int64 2L)
                    ; Keyword "name", Pulled_scalar (String "Petr")
                    ]
                }
            ]
          ]
          (q_string
             ~inputs:
               [ Arg_collection
                   [ Result_value (Ref_to (Lookup_ref ("name", String "Ivan")))
                   ; Result_value (Ref_to (Lookup_ref ("name", String "Oleg")))
                   ; Result_value (Ref_to (Lookup_ref ("name", String "Petr")))
                   ]
               ]
             people
             "[:find ?ref ?age (pull ?ref [:db/id :name])
               :in $ [?ref ...]
               :where [?ref :age ?age]
                      [(>= ?age 18)]]");
        assert_equal_query
          "SQLite restored named sources use source-specific pull contexts"
          [ [ Result_value (String "Ivan")
            ; Result_pull
                { pulled_id = eid 10L
                ; pulled_attrs = [ Keyword "score", Pulled_scalar (Int64 20L) ]
                }
            ]
          ; [ Result_value (String "Petr")
            ; Result_pull
                { pulled_id = eid 11L
                ; pulled_attrs = [ Keyword "score", Pulled_scalar (Int64 40L) ]
                }
            ]
          ]
          (q_sources_string
             people
             [ "scores", Db_source scores ]
             "[:find ?name (pull $scores ?row [:score])
               :in $ $scores
               :where [?person :email ?email]
                      [?person :name ?name]
                      [$scores ?row :email ?email]
                      [$scores ?row :score ?score]
                      [(>= ?score 20)]]")))

let test_sqlite_storage_backed_query_input_maps_after_restore () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping SQLite storage-backed query input map test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let storage = sqlite_storage db_path in
      let conn =
        create_conn
          ~schema:[ "name", unique_identity; "age", indexed; "score", indexed ]
          ~storage
          ()
      in
      ignore
        (transact_conn
           conn
           [ Add (Entity_id (eid 1L), "name", String "Ivan")
           ; Add (Entity_id (eid 1L), "age", Int64 25L)
           ; Add (Entity_id (eid 1L), "score", Int64 4L)
           ; Add (Entity_id (eid 2L), "name", String "Petr")
           ; Add (Entity_id (eid 2L), "age", Int64 44L)
           ; Add (Entity_id (eid 2L), "score", Int64 7L)
           ; Add (Entity_id (eid 3L), "name", String "Oleg")
           ; Add (Entity_id (eid 3L), "age", Int64 11L)
           ; Add (Entity_id (eid 3L), "score", Int64 2L)
           ]);
      let restored =
        match restore_conn storage with
        | Some conn -> conn
        | None -> failwith "SQLite storage should restore conn for query input map test"
      in
      ignore (transact_conn restored [ Add (Lookup_ref ("name", String "Oleg"), "age", Int64 18L) ]);
      let db =
        match restore storage with
        | Some db -> db
        | None -> failwith "SQLite storage should restore db after query input map transact"
      in
      assert_equal_query
        "SQLite restored db joins plain map relation inputs after transact"
        [ [ Result_value (String "Ivan"); Result_value (Int64 25L) ]
        ; [ Result_value (String "Oleg"); Result_value (Int64 18L) ]
        ; [ Result_value (String "Petr"); Result_value (Int64 44L) ]
        ]
        (q_string
           ~inputs:
             [ Arg_scalar
                 (Result_value
                    (Map
                       [ String "Ivan", Int64 18L
                       ; String "Oleg", Int64 18L
                       ; String "Petr", Int64 18L
                       ]))
             ]
           db
           "[:find ?name ?age
             :in $ [[?name ?min-age] ...]
             :where [?e :name ?name]
                    [?e :age ?age]
                    [(>= ?age ?min-age)]]");
      let minmax = function
        | [ Result_value (List values) ] ->
          (match values with
           | [] -> None
           | first :: rest ->
             let min_value, max_value =
               List.fold_left
                 (fun (min_value, max_value) -> function
                    | Int64 value -> Int64.min min_value value, Int64.max max_value value
                    | _ -> min_value, max_value)
                 (match first with
                  | Int64 value -> value, value
                  | _ -> 0L, 0L)
                 rest
             in
             Some [ Result_value (Int64 min_value); Result_value (Int64 max_value) ])
        | _ -> None
      in
      assert_equal_query
        "SQLite restored db joins map relation rows through dynamic tuple outputs"
        [ [ Result_value (String "Ivan"); Result_value (Int64 1L); Result_value (Int64 4L) ]
        ; [ Result_value (String "Petr"); Result_value (Int64 5L); Result_value (Int64 7L) ]
        ]
        (q_string
           ~inputs:
             [ Arg_scalar
                 (Result_value
                    (Map
                       [ String "Ivan", List [ Int64 1L; Int64 4L ]
                       ; String "Petr", List [ Int64 5L; Int64 7L ]
                       ; String "Oleg", List [ Int64 2L; Int64 2L ]
                       ]))
             ; Arg_function minmax
             ]
           db
           "[:find ?name ?min ?max
             :in $ [[?name ?scores] ...] ?minmax
             :where [?e :name ?name]
                    [?e :score ?score]
                    [(?minmax ?scores) [?min ?max]]
                    [(= ?score ?max)]
                    [(> ?max ?min)]]");
      let range_values = function
        | [ Result_value (Int64 min_value); Result_value (Int64 max_value) ] ->
          let rec collect value acc =
            if value >= max_value then List.rev acc
            else collect (Int64.add value 1L) (Int64 value :: acc)
          in
          Some [ Result_value (List (collect min_value [])) ]
        | _ -> None
      in
      assert_equal_query
        "SQLite restored db joins nested map relation rows through dynamic collection outputs"
        [ [ Result_value (String "Ivan"); Result_value (Int64 2L) ]
        ; [ Result_value (String "Ivan"); Result_value (Int64 4L) ]
        ; [ Result_value (String "Petr"); Result_value (Int64 6L) ]
        ]
        (q_string
           ~inputs:
             [ Arg_scalar
                 (Result_value
                    (Map
                       [ String "Ivan", List [ Int64 1L; Int64 5L ]
                       ; String "Petr", List [ Int64 6L; Int64 8L ]
                       ; String "Oleg", List [ Int64 3L; Int64 4L ]
                       ]))
             ; Arg_function range_values
             ]
           db
           "[:find ?name ?candidate
             :in $ [[?name [?min ?max]] ...] ?range
             :where [?e :name ?name]
                    [?e :age ?age]
                    [(?range ?min ?max) [?candidate ...]]
                    [(even? ?candidate)]
                    [(< ?candidate ?age)]]");
      assert_equal_query
        "SQLite restored db accepts input-only queries with no db source"
        [ [ Result_value (Int64 10L); Result_value (Int64 20L) ] ]
        (q_string
           ~inputs:[ Arg_scalar (Result_value (Int64 10L)); Arg_scalar (Result_value (Int64 20L)) ]
           db
           "[:find ?a ?b :in ?a ?b]"))

let test_logseq_sqlite_import_preserves_clojure_collection_values () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping Logseq SQLite collection value import test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let content =
        {|["^ ","~:keys",[[101,"~:item/vector",[1,2],536870913],[102,"~:item/list",["~#list",[1,2]],536870913],[103,"~:item/profile",["^ ","~:tags",["alpha","beta"],"~:prefs",["^ ","~:pins",[1,2]]],536870913]]]|}
      in
      ignore
        (run_sql
           db_path
           ("create table kvs (addr INTEGER primary key, content TEXT, addresses JSON);\n"
            ^ "insert into kvs (addr, content, addresses) values (2, "
            ^ sql_quote content
            ^ ", '[]');"));
      let datoms = logseq_datoms ~read_only:true db_path in
      assert_equal_triples
        "Logseq SQLite import preserves vector/list/map value shapes"
        [ (eid 101L), "item/vector", Vector [ Int64 1L; Int64 2L ]
        ; (eid 102L), "item/list", List [ Int64 1L; Int64 2L ]
        ; ( eid 103L
          , "item/profile"
          , Map
              [ Keyword "tags", Vector [ String "alpha"; String "beta" ]
              ; Keyword "prefs", Map [ Keyword "pins", Vector [ Int64 1L; Int64 2L ] ]
              ] )
        ]
        datoms;
      let db = init_db ~schema:[ "item/vector", indexed; "item/profile", indexed ] datoms in
      assert_equal_query
        "Logseq SQLite imported vectors query as Clojure vectors"
        [ [ Result_entity (eid 101L) ] ]
        (q_string db "[:find ?e :where [?e :item/vector [1 2]]]");
      assert_equal_query
        "Logseq SQLite imported nested map vectors query structurally"
        [ [ Result_value (Vector [ Int64 1L; Int64 2L ]) ] ]
        (q_string
           db
           "[:find ?pins :where [?e :item/profile ?profile] [(get ?profile :prefs) ?prefs] [(get ?prefs :pins) ?pins]]"))

let test_logseq_sqlite_datom_cache_ignores_uuid_values () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping Logseq SQLite datom cache test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let content =
        {|["^ ","~:keys",[[95,"~:block/updated-at",1778143747441,536870913],[95,"~:block/uuid","~u00000002-2073-3937-9700-000000000000",536870913],[95,"~:db/ident","~:logseq.property.repeat/recur-unit.month",536870913],[95,"~:logseq.property/built-in?",true,536870913],[95,"~:logseq.property/created-from-property",90,536870913],[96,"~:block/closed-value-property",90,536870913],[96,"~:block/created-at",1778143747441,536870913],[96,"~:block/order","b0N",536870913],[96,"~:block/page",90,536870913],[96,"~:block/parent",90,536870913],[96,"~:block/title","Year",536870913],[96,"^1",1778143747441,536870913],[96,"^2","~u00000002-1520-4385-2400-000000000000",536870913],[96,"^3","~:logseq.property.repeat/recur-unit.year",536870913],[96,"^5",true,536870913],[96,"^6",90,536870913],[97,"^8",1778143747442,536870913],[97,"~:block/name","node repeats?",536870913]]]|}
      in
      ignore
        (run_sql
           db_path
           ("create table kvs (addr INTEGER primary key, content TEXT, addresses JSON);\n"
            ^ "insert into kvs (addr, content, addresses) values (2, "
            ^ sql_quote content
            ^ ", '[]');"));
      let datoms = logseq_datoms ~read_only:true db_path in
      assert_equal_triples
        "Logseq datom cache codes should not be shifted by UUID values"
        [ (eid 97L), "block/created-at", Int64 1778143747442L ]
        (List.filter (fun datom -> datom.e = eid 97L && datom.v = Int64 1778143747442L) datoms))

let test_logseq_sqlite_datom_cache_ignores_transit_tag_values () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping Logseq SQLite datom tag cache test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let content =
        {|["^ ","~:keys",[[1,"~:prop/set",["~#set",["~:alpha"]],536870913],[2,"~:block/created-at",1000,536870913],[3,"^3",2000,536870913]]]|}
      in
      ignore
        (run_sql
           db_path
           ("create table kvs (addr INTEGER primary key, content TEXT, addresses JSON);\n"
            ^ "insert into kvs (addr, content, addresses) values (2, "
            ^ sql_quote content
            ^ ", '[]');"));
      assert_equal_triples
        "Logseq datom cache codes should not be shifted by Transit tags"
        [ (eid 2L), "block/created-at", Int64 1000L; (eid 3L), "block/created-at", Int64 2000L ]
        (logseq_datoms ~read_only:true db_path
         |> List.filter (fun datom -> datom.a = "block/created-at")))

let test_logseq_sqlite_datom_cache_spans_ordered_rows () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping Logseq SQLite datom row cache test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let first_row =
        {|["^ ","~:keys",[[1,"~:block/created-at",1000,536870913]]]|}
      in
      let second_row =
        {|["^ ","^0",[[2,"^1",2000,536870913]]]|}
      in
      ignore
        (run_sql
           db_path
           ("create table kvs (addr INTEGER primary key, content TEXT, addresses JSON);\n"
            ^ "insert into kvs (addr, content, addresses) values (2, "
            ^ sql_quote first_row
            ^ ", '[]');\n"
            ^ "insert into kvs (addr, content, addresses) values (3, "
            ^ sql_quote second_row
            ^ ", '[]');"));
      assert_equal_triples
        "Logseq datom cache codes should carry across SQLite rows in addr order"
        [ (eid 1L), "block/created-at", Int64 1000L; (eid 2L), "block/created-at", Int64 2000L ]
        (logseq_datoms ~read_only:true db_path))

let test_logseq_sqlite_query_loads_matching_nodes_without_full_materialization () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping Logseq SQLite direct query test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let root_content =
        {|["^ ","~:schema",["^ ","~:block/name",["^ ","~:db/index",true],"~:block/title",["^ "],"~:block/created-at",["^ ","~:db/index",true]]] |}
      in
      let broken_unrelated_node = {|["^ ","~:keys",|} in
      let page_node =
        {|["^ ","~:keys",[[101,"~:block/name","alpha",536870913],[101,"~:block/title","Alpha",536870913],[101,"~:block/created-at",1000,536870913],[102,"~:block/name","beta",536870913],[102,"~:block/title","Beta",536870913],[102,"~:block/created-at",2000,536870913]]]|}
      in
      run_sql
        db_path
        ("create table kvs (addr INTEGER primary key, content TEXT, addresses JSON);\n"
         ^ "insert into kvs (addr, content, addresses) values (0, "
         ^ sql_quote root_content
         ^ ", '[]');\n"
         ^ "insert into kvs (addr, content, addresses) values (2, "
         ^ sql_quote broken_unrelated_node
         ^ ", '[]');\n"
         ^ "insert into kvs (addr, content, addresses) values (3, "
         ^ sql_quote page_node
         ^ ", '[]');");
      assert_equal_query
        "direct Logseq SQLite query should load only matching graph nodes"
        [ [ Result_value (Int64 1000L); Result_value (String "Alpha") ]
        ; [ Result_value (Int64 2000L); Result_value (String "Beta") ]
        ]
        (match
           logseq_query
             ~read_only:true
             db_path
             "[:find ?created ?title
               :where [?p :block/name ?name]
                      [?p :block/title ?title]
                      [?p :block/created-at ?created]]"
         with
         | Query_relation rows -> rows
         | _ -> failwith "direct Logseq SQLite query should return relation rows"))

let test_logseq_sqlite_schema_decodes_cached_schema_keys () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping Logseq SQLite cached schema test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let root_content =
        {|["^ ","~:schema",["^ ","~:foo",["^ ","~:db/index",true,"~:db/valueType","~:db.type/ref"],"~:block/name",["^ ","^2",true]]]|}
      in
      run_sql
        db_path
        ("create table kvs (addr INTEGER primary key, content TEXT, addresses JSON);\n"
         ^ "insert into kvs (addr, content, addresses) values (0, "
         ^ sql_quote root_content
         ^ ", '[]');");
      let schema = logseq_schema ~read_only:true db_path in
      match List.assoc_opt "block/name" schema with
      | Some block_name_schema when (Schema.indexed block_name_schema) -> ()
      | Some _ -> failwith "cached Logseq schema key should mark :block/name as indexed"
      | None -> failwith "cached Logseq schema should expose :block/name")

let test_logseq_sqlite_query_treats_timestamp_attrs_as_scalars_when_schema_marks_refs () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping Logseq SQLite timestamp schema query test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let root_content =
        {|["^ ","~:schema",["^ ","~:block/name",["^ ","~:db/index",true],"~:block/title",["^ "],"~:block/created-at",["^ ","~:db/index",true,"~:db/valueType","~:db.type/ref"],"~:block/updated-at",["^ ","^2",true,"^5","^6"],"~:logseq.kv/graph-created-at",["^ ","^2",true,"^5","^6"]]] |}
      in
      let page_node =
        {|["^ ","~:keys",[[101,"~:block/name","lambda",536870913],[101,"~:block/title","Lambda",536870913],[101,"~:block/created-at",1743432598614,536870913],[101,"~:block/updated-at",1743432616414,536870913],[101,"~:logseq.kv/graph-created-at",1747740706964,536870913]]]|}
      in
      run_sql
        db_path
        ("create table kvs (addr INTEGER primary key, content TEXT, addresses JSON);\n"
         ^ "insert into kvs (addr, content, addresses) values (0, "
         ^ sql_quote root_content
         ^ ", '[]');\n"
         ^ "insert into kvs (addr, content, addresses) values (2, "
         ^ sql_quote page_node
         ^ ", '[]');");
      assert_equal_query
        "direct Logseq SQLite query should keep timestamp attrs as scalar values"
        [ [ Result_value (String "Lambda")
          ; Result_value (Int64 1743432598614L)
          ; Result_value (Int64 1743432616414L)
          ; Result_value (Int64 1747740706964L)
          ]
        ]
        (match
           logseq_query
             ~read_only:true
             db_path
             "[:find ?title ?created ?updated ?graph-created
               :where [?p :block/name ?name]
                      [?p :block/title ?title]
                      [?p :block/created-at ?created]
                      [?p :block/updated-at ?updated]
                      [?p :logseq.kv/graph-created-at ?graph-created]]"
         with
         | Query_relation rows -> rows
         | _ -> failwith "direct Logseq SQLite query should return relation rows"))

let logseq_schema_attr_json attr schema =
  let props =
    [ Some ("~:db/cardinality", (match (Schema.cardinality schema) with Many -> "~:db.cardinality/many" | One -> "~:db.cardinality/one"))
    ; (match (Schema.unique schema) with
       | Some Identity -> Some ("~:db/unique", "~:db.unique/identity")
       | Some Value -> Some ("~:db/unique", "~:db.unique/value")
       | None -> None)
    ; if (Schema.indexed schema) then Some ("~:db/index", "true") else None
    ; if (Schema.is_component schema) then Some ("~:db/isComponent", "true") else None
    ; if (Schema.no_history schema) then Some ("~:db/noHistory", "true") else None
    ; (match (Schema.value_type schema) with
       | Some RefType -> Some ("~:db/valueType", "~:db.type/ref")
       | Some StringType -> Some ("~:db/valueType", "~:db.type/string")
       | Some KeywordType -> Some ("~:db/valueType", "~:db.type/keyword")
       | Some NumberType -> Some ("~:db/valueType", "~:db.type/number")
       | Some UuidType -> Some ("~:db/valueType", "~:db.type/uuid")
       | Some InstantType -> Some ("~:db/valueType", "~:db.type/instant")
       | Some TupleType -> Some ("~:db/valueType", "~:db.type/tuple")
       | None -> None)
    ]
    |> List.filter_map Fun.id
    |> List.concat_map (fun (key, value) ->
      [ json_quote key; if value = "true" then value else json_quote value ])
  in
  [ json_quote ("~:" ^ attr); "[" ^ String.concat "," (json_quote "^ " :: props) ^ "]" ]

let logseq_root_content schema =
  let schema_entries = List.concat_map (fun (attr, schema) -> logseq_schema_attr_json attr schema) schema in
  "["
  ^ String.concat
      ","
      [ json_quote "^ "
      ; json_quote "~:schema"
      ; "[" ^ String.concat "," (json_quote "^ " :: schema_entries) ^ "]"
      ; json_quote "~:max-eid"
      ; "1000"
      ; json_quote "~:max-tx"
      ; "536870913"
      ; json_quote "~:eavt"
      ; "2"
      ; json_quote "~:aevt"
      ; "3"
      ; json_quote "~:avet"
      ; "4"
      ]
  ^ "]"

let logseq_json_of_value = function
  | String value -> json_quote value
  | Int64 value -> Int64.to_string value
  | Bool value -> if value then "true" else "false"
  | Keyword value -> json_quote ("~:" ^ value)
  | Uuid value -> json_quote ("~u" ^ value)
  | Ref entity_id -> Int64.to_string (Entity_id.to_int64 entity_id)
  | value -> failf "unsupported Logseq test value: %s" (string_of_value value)

let logseq_row_content datoms =
  let datom_json datom =
    "["
    ^ String.concat
        ","
        [ Int64.to_string (Entity_id.to_int64 datom.e)
        ; json_quote ("~:" ^ datom.a)
        ; logseq_json_of_value datom.v
        ; Int64.to_string (Tx_id.to_int64 datom.tx)
        ]
    ^ "]"
  in
  "["
  ^ String.concat
      ","
      [ json_quote "^ "
      ; json_quote "~:keys"
      ; "[" ^ String.concat "," (List.map datom_json datoms) ^ "]"
      ]
  ^ "]"

let insert_logseq_rows db_path rows =
  run_sql
    db_path
    ("create table kvs (addr INTEGER primary key, content TEXT, addresses JSON);\n"
     ^ (rows
        |> List.map (fun (addr, content) ->
          Printf.sprintf
            "insert into kvs (addr, content, addresses) values (%d, %s, '[]');\n"
            addr
            (sql_quote content))
        |> String.concat ""))

let test_logseq_sqlite_generated_graph_queries_transacted_properties_and_blocks () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping generated Logseq SQLite query test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      let schema =
        [ "db/ident", unique_identity
        ; "block/name", unique_identity
        ; "block/title", indexed
        ; "block/tags", ref_many
        ; "block/page", ref_attr
        ; "block/created-at", indexed
        ; "block/updated-at", indexed
        ; "block/order", indexed
        ; "logseq.property/type", indexed
        ; "logseq.property/public?", indexed
        ; "user/priority", indexed
        ]
      in
      let report =
        transact
          (empty_db ~schema ())
          [ Add (Entity_id (eid 100L), "db/ident", Keyword "logseq.class/Property")
          ; Add (Entity_id (eid 100L), "block/title", String "Property")
          ; Add (Entity_id (eid 100L), "block/name", String "property")
          ; Add (Entity_id (eid 101L), "db/ident", Keyword "logseq.class/Page")
          ; Add (Entity_id (eid 101L), "block/title", String "Page")
          ; Add (Entity_id (eid 101L), "block/name", String "page")
          ; Add (Entity_id (eid 200L), "db/ident", Keyword "user/priority")
          ; Add (Entity_id (eid 200L), "block/title", String "Priority")
          ; Add (Entity_id (eid 200L), "block/name", String "priority")
          ; Add (Entity_id (eid 200L), "block/tags", Keyword "logseq.class/Property")
          ; Add (Entity_id (eid 200L), "logseq.property/type", Keyword "default")
          ; Add (Entity_id (eid 200L), "logseq.property/public?", Bool true)
          ; Add (Entity_id (eid 300L), "block/title", String "Project Alpha")
          ; Add (Entity_id (eid 300L), "block/name", String "project alpha")
          ; Add (Entity_id (eid 300L), "block/tags", Keyword "logseq.class/Page")
          ; Add (Entity_id (eid 400L), "block/title", String "Ship generated sqlite")
          ; Add (Entity_id (eid 400L), "block/page", Ref (eid 300L))
          ; Add (Entity_id (eid 400L), "block/order", String "a0")
          ; Add (Entity_id (eid 400L), "block/created-at", Int64 1781829000000L)
          ; Add (Entity_id (eid 400L), "block/updated-at", Int64 1781829297990L)
          ; Add (Entity_id (eid 400L), "user/priority", String "high")
          ]
      in
      insert_logseq_rows
        db_path
        [ 0, logseq_root_content schema
        ; 1, "[]"
        ; 2, logseq_row_content report.tx_data
        ];
      assert_equal_query
        "generated Logseq sqlite should query property pages"
        [ [ Result_value (String "Priority")
          ; Result_value (Keyword "user/priority")
          ; Result_value (Keyword "default")
          ]
        ]
        (match
           logseq_query
             ~read_only:true
             db_path
             "[:find ?title ?ident ?type
               :where [?p :block/tags :logseq.class/Property]
                      [?p :block/title ?title]
                      [?p :db/ident ?ident]
                      [?p :logseq.property/type ?type]]"
         with
         | Query_relation rows -> rows
         | _ -> failwith "generated Logseq property query should return relation rows");
      assert_equal_query
        "generated Logseq sqlite should query transacted blocks with custom properties"
        [ [ Result_value (String "Ship generated sqlite")
          ; Result_value (String "high")
          ; Result_value (Int64 1781829297990L)
          ]
        ]
        (match
           logseq_query
             ~read_only:true
             db_path
             "[:find ?title ?priority ?updated
               :where [?b :block/title ?title]
                      [?b :user/priority ?priority]
                      [?b :block/updated-at ?updated]]"
         with
         | Query_relation rows -> rows
         | _ -> failwith "generated Logseq block query should return relation rows"))

(* cljs orders keyword attrs by (ns, name) — independent comparator used to
   build leaves exactly the way the cljs writer lays them out on disk. *)
let cljs_ns_name_attr_compare left right =
  let split attr =
    match String.rindex_opt attr '/' with
    | Some i -> String.sub attr 0 i, String.sub attr (i + 1) (String.length attr - i - 1)
    | None -> "", attr
  in
  compare (split left) (split right)

let cljs_datom_compare index (left : Datascript.datom) (right : Datascript.datom) =
  let tie a b = if a <> 0 then a else b in
  match index with
  | Eavt ->
      tie
        (compare left.e right.e)
        (tie
           (cljs_ns_name_attr_compare left.a right.a)
           (tie (compare left.v right.v) (compare left.tx right.tx)))
  | Aevt ->
      tie
        (cljs_ns_name_attr_compare left.a right.a)
        (tie (compare left.e right.e) (tie (compare left.v right.v) (compare left.tx right.tx)))
  | Avet ->
      tie
        (cljs_ns_name_attr_compare left.a right.a)
        (tie (compare left.v right.v) (tie (compare left.e right.e) (compare left.tx right.tx)))

let test_logseq_sqlite_cljs_ordered_leaves_resolve_lookup_refs () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping cljs-ordered leaf lookup test: sqlite3 is not available"
  else
    with_temp_db (fun db_path ->
      (* sync download-import copies server kvs rows verbatim: leaf payloads
         arrive in cljs (ns, name) attr order. "block.x" sorts after "block"
         under (ns, name) but before it under fqn order, so a reader using
         fqn order binary-searches past every "block/uuid" datom in this
         leaf — the lookup-ref miss that dropped remote ops and deadlocked
         cli-sync-stress (Tempids used only as value). *)
      let uuid i = Printf.sprintf "0000000%d-000e-0000-0000-000000000000" i in
      let tx = 536870913 in
      let datom e a v : Datascript.datom =
        { e = eid (Int64.of_int e); a; v; tx = txid (Int64.of_int tx); added = true }
      in
      let datoms : Datascript.datom list =
        List.init 5 (fun i -> datom (100 + i) "block/aaa" (Int64 (Int64.of_int i)))
        @ List.init 5 (fun i -> datom (100 + i) "block/uuid" (Uuid (uuid i)))
        @ List.init 40 (fun i -> datom (100 + (i mod 5)) "block.x/zzz" (Int64 (Int64.of_int i)))
      in
      let leaf index = logseq_row_content (List.sort (cljs_datom_compare index) datoms) in
      let schema =
        [ "block/aaa", indexed
        ; "block/uuid", unique_identity
        ; "block.x/zzz", indexed
        ]
      in
      let root_content =
        "["
        ^ String.concat
            ","
            [ json_quote "^ "
            ; json_quote "~:schema"
            ; "["
              ^ String.concat
                  ","
                  (json_quote "^ "
                   :: List.concat_map (fun (attr, schema) -> logseq_schema_attr_json attr schema) schema)
              ^ "]"
            ; json_quote "~:max-eid"; "1000"
            ; json_quote "~:max-tx"; "536870913"
            ; json_quote "~:eavt"; "2"
            ; json_quote "~:aevt"; "3"
            ; json_quote "~:avet"; "4"
            ; json_quote "~:max-addr"; "4"
            ; json_quote "~:branching-factor"; "32"
            ; json_quote "~:ref-type"; json_quote "~:weak"
            ]
        ^ "]"
      in
      insert_logseq_rows
        db_path
        [ 0, root_content
        ; 1, "[]"
        ; 2, leaf Eavt
        ; 3, leaf Aevt
        ; 4, leaf Avet
        ];
      let storage = sqlite_storage db_path in
      (match restore_conn storage with
       | None -> failwith "cljs-ordered sqlite store should restore conn"
       | Some conn ->
           let db = conn_db conn in
           List.iter
             (fun i ->
                match entity db (Lookup_ref ("block/uuid", Uuid (uuid i))) with
                | Some _ -> ()
                | None ->
                    failf
                      "lookup ref [:block/uuid %s] should resolve inside a cljs-ordered avet leaf"
                      (uuid i))
             [ 0; 1; 2; 3; 4 ];
           let avet_datoms = List.of_seq (datoms_seq ~a:"block/uuid" db Avet) in
           if List.length avet_datoms <> 5 then
             failf
               "avet slice on :block/uuid should return 5 datoms, got %d"
               (List.length avet_datoms)))

let rec find_repo_root dir =
  if Sys.file_exists (Filename.concat dir "dune-project") then dir
  else
    let parent = Filename.dirname dir in
    if parent = dir then failf "could not find repo root from %s" (Sys.getcwd ())
    else find_repo_root parent

let repo_root =
  find_repo_root (Sys.getcwd ())

let default_logseq_graph_db =
  match Sys.getenv_opt "LOGSEQ_GRAPH_DB" with
  | Some path when path <> "" -> path
  | _ -> Filename.concat repo_root "db.sqlite"

let logseq_graphs_dir =
  Sys.getenv_opt "LOGSEQ_GRAPHS_DIR"

let logseq_graph_dbs () =
  match logseq_graphs_dir with
  | Some dir when dir <> "" -> Sqlite_storage.graph_db_paths dir
  | _ -> if Sys.file_exists default_logseq_graph_db then [ default_logseq_graph_db ] else []

let test_default_logseq_graph_db_uses_portable_default () =
  match Sys.getenv_opt "LOGSEQ_GRAPH_DB" with
  | Some path when path <> "" -> assert_equal "configured Logseq graph db" path default_logseq_graph_db
  | _ ->
    assert_equal "default Logseq graph db file name" "db.sqlite" (Filename.basename default_logseq_graph_db);
    if not (Sys.file_exists (Filename.concat (Filename.dirname default_logseq_graph_db) "dune-project")) then
      failf "default Logseq graph db should live in the repo root: %s" default_logseq_graph_db

let test_logseq_graph_dbs_uses_portable_default () =
  match logseq_graphs_dir with
  | Some dir when dir <> "" ->
    ignore (Sqlite_storage.graph_db_paths dir : string list)
  | _ ->
    if Sys.file_exists default_logseq_graph_db then
      match logseq_graph_dbs () with
      | [ db_path ] -> assert_equal "Logseq graph db path" default_logseq_graph_db db_path
      | db_paths ->
        failf
          "Logseq graph dbs should contain only repo-root db.sqlite, got %d paths"
          (List.length db_paths)

let test_existing_logseq_graph_is_recognized_read_only () =
  if (not (sqlite3_available ())) || not (Sys.file_exists default_logseq_graph_db) then
    prerr_endline "Skipping Logseq graph inspection: sqlite3 or demo graph is unavailable"
  else
    let before = (Unix.stat default_logseq_graph_db).Unix.st_mtime in
    let summary = Sqlite_storage.inspect ~read_only:true default_logseq_graph_db in
    let after = (Unix.stat default_logseq_graph_db).Unix.st_mtime in
    if not summary.has_kvs_table then failwith "Logseq graph should contain a kvs table";
    if not summary.has_root then failwith "Logseq graph should contain addr 0 root metadata";
    if not summary.has_tail then failwith "Logseq graph should contain addr 1 tail";
    if summary.row_count <= 2 then failwith "Logseq graph should contain persisted index nodes";
    if summary.root_content_format <> Sqlite_storage.Logseq_transit then
      failwith "Logseq graph root should be recognized as Transit JSON";
    if not (List.mem "schema" summary.root_keys) then
      failwith "Logseq graph root should decode Transit metadata keys";
    if not (List.mem "max-eid" summary.root_keys) then
      failwith "Logseq graph root should expose max-eid metadata";
    if List.length summary.root_index_addresses <> 3 then
      failwith "Logseq graph root should expose eavt/aevt/avet addresses";
    if before <> after then failwith "read-only inspection should not modify the graph file"

let test_all_existing_logseq_graphs_are_recognized_read_only () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping all-graph Logseq inspection: sqlite3 is not available"
  else
    match logseq_graph_dbs () with
    | [] -> prerr_endline "Skipping all-graph Logseq inspection: no local graphs found"
    | db_paths ->
      List.iter
        (fun db_path ->
          let before = (Unix.stat db_path).Unix.st_mtime in
          let summary = Sqlite_storage.inspect ~read_only:true db_path in
          let after = (Unix.stat db_path).Unix.st_mtime in
          if not summary.has_kvs_table then failf "%s should contain a kvs table" db_path;
          if not summary.has_root then failf "%s should contain addr 0 root metadata" db_path;
          if summary.root_content_format <> Sqlite_storage.Logseq_transit then
            failf "%s root should be recognized as Transit JSON" db_path;
          if not (List.mem "schema" summary.root_keys) then
            failf "%s root should decode Transit schema metadata" db_path;
          if before <> after then failf "read-only inspection should not modify %s" db_path)
        db_paths

let test_existing_logseq_graph_schema_supports_query_and_transact () =
  if (not (sqlite3_available ())) || not (Sys.file_exists default_logseq_graph_db) then
    prerr_endline "Skipping Logseq graph query/transact smoke: sqlite3 or demo graph is unavailable"
  else
    let before = (Unix.stat default_logseq_graph_db).Unix.st_mtime in
    let schema = logseq_schema ~read_only:true default_logseq_graph_db in
    let after = (Unix.stat default_logseq_graph_db).Unix.st_mtime in
    let block_name_schema =
      match List.assoc_opt "block/name" schema with
      | Some schema -> schema
      | None -> failwith "Logseq graph schema should expose :block/name"
    in
    if not (Schema.indexed block_name_schema) then failwith ":block/name should be indexed in Logseq schema";
    let db = empty_db ~schema () in
    let report = transact db [ Add (Entity_id (eid 1L), "block/name", String "from-logseq-schema") ] in
    assert_equal_int
      "query synthetic datom with Logseq schema"
      1
      (List.length
         (q_string
            report.db_after
            "[:find ?e :where [?e :block/name \"from-logseq-schema\"]]"));
    if before <> after then failwith "read-only schema loading should not modify the graph file"

let assert_logseq_schema_query_and_transact db_path =
  let before = (Unix.stat db_path).Unix.st_mtime in
  let schema = logseq_schema ~read_only:true db_path in
  let after_schema = (Unix.stat db_path).Unix.st_mtime in
  let block_name_schema =
    match List.assoc_opt "block/name" schema with
    | Some schema -> schema
    | None -> failf "%s schema should expose :block/name" db_path
  in
  if not (Schema.indexed block_name_schema) then failf "%s :block/name should be indexed" db_path;
  let db = empty_db ~schema () in
  let report =
    transact db [ Add (Entity_id (eid (Int64.of_int 9_999_998)), "block/name", String "from-logseq-schema") ]
  in
  assert_equal_int
    ("query synthetic datom with Logseq schema in " ^ db_path)
    1
    (List.length
       (q_string
          report.db_after
          "[:find ?e :where [?e :block/name \"from-logseq-schema\"]]"));
  if before <> after_schema then failf "read-only schema loading should not modify %s" db_path

let test_all_existing_logseq_graph_schemas_support_query_and_transact () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping all-graph Logseq schema smoke: sqlite3 is not available"
  else
    match logseq_graph_dbs () with
    | [] -> prerr_endline "Skipping all-graph Logseq schema smoke: no local graphs found"
    | db_paths -> List.iter assert_logseq_schema_query_and_transact db_paths

let test_existing_logseq_graph_datoms_support_query_and_transact () =
  if (not (sqlite3_available ())) || not (Sys.file_exists default_logseq_graph_db) then
    prerr_endline "Skipping Logseq graph datom query/transact smoke: sqlite3 or demo graph is unavailable"
  else
    let before = (Unix.stat default_logseq_graph_db).Unix.st_mtime in
    let schema = logseq_schema ~read_only:true default_logseq_graph_db in
    let datoms = logseq_datoms ~read_only:true ~limit:1 default_logseq_graph_db in
    let after = (Unix.stat default_logseq_graph_db).Unix.st_mtime in
    if not (List.exists (fun datom -> datom.e = eid 1L && datom.a = "block/name" && datom.v = String "root tag") datoms)
    then failwith "Logseq graph datoms should include the root tag page name";
    let db = init_db ~schema datoms in
    assert_equal_int
      "query decoded Logseq graph datom"
      1
      (List.length (q_string db "[:find ?e :where [?e :block/name \"root tag\"]]"));
    let report =
      transact db [ Add (Entity_id (eid (Int64.of_int 9_999_999)), "block/name", String "ocaml local graph smoke") ]
    in
    assert_equal_int
      "transact against decoded Logseq graph schema"
      1
      (List.length
         (q_string
            report.db_after
            "[:find ?e :where [?e :block/name \"ocaml local graph smoke\"]]"));
    if before <> after then failwith "read-only datom loading should not modify the graph file"

let assert_logseq_timestamp_attrs_are_not_refs schema =
  List.iter
    (fun attr ->
      match List.assoc_opt attr schema with
      | Some spec when Schema.value_type spec = Some RefType ->
        failf "%s should not decode as a ref schema attr" attr
      | Some _ -> ()
      | None -> failf "Logseq graph schema should expose :%s" attr)
    [ "block/created-at"; "block/updated-at" ]

let max_supported_entity_id = 2_147_483_647L

let unsupported_entity_id entity_id =
  let id = Entity_id.to_int64 entity_id in
  id < 0L || id > max_supported_entity_id

let datom_has_unsupported_entity_id schema datom =
  unsupported_entity_id datom.e
  ||
  match List.assoc_opt datom.a schema, datom.v with
  | _, Ref entity_id -> unsupported_entity_id entity_id
  | Some spec, Int64 _ when Schema.value_type spec = Some RefType -> false
  | _ -> false

let find_unsupported_entity_id_datoms schema datoms =
  List.find_opt (datom_has_unsupported_entity_id schema) datoms

let test_existing_logseq_graph_full_datoms_support_query () =
  if (not (sqlite3_available ())) || not (Sys.file_exists default_logseq_graph_db) then
    prerr_endline "Skipping full Logseq graph datom query smoke: sqlite3 or demo graph is unavailable"
  else
    let before = (Unix.stat default_logseq_graph_db).Unix.st_mtime in
    let schema = logseq_schema ~read_only:true default_logseq_graph_db in
    assert_logseq_timestamp_attrs_are_not_refs schema;
    let datoms = logseq_datoms ~read_only:true default_logseq_graph_db in
    let after = (Unix.stat default_logseq_graph_db).Unix.st_mtime in
    (match find_unsupported_entity_id_datoms schema datoms with
     | Some datom ->
       Printf.eprintf
         "Skipping full Logseq graph datom query smoke: datom entity id %Ld or ref value exceeds supported max %Ld\n"
         (Entity_id.to_int64 datom.e)
         max_supported_entity_id
     | None ->
       let db = init_db ~schema datoms in
       assert_equal_int
         "query decoded full Logseq graph datoms"
         1
         (List.length (q_string db "[:find ?e :where [?e :block/name \"root tag\"]]")));
    if before <> after then failwith "read-only full datom loading should not modify the graph file"

let query_for_datom datom =
  Printf.sprintf "[:find ?v :where [%Ld :%s ?v]]" (Entity_id.to_int64 datom.e) datom.a

let assert_logseq_datoms_query_and_transact db_path =
  let before = (Unix.stat db_path).Unix.st_mtime in
  let schema = logseq_schema ~read_only:true db_path in
  let datoms = logseq_datoms ~read_only:true ~limit:1 db_path in
  let after = (Unix.stat db_path).Unix.st_mtime in
  let first_datom =
    match datoms with
    | first :: _ -> first
    | [] -> failf "%s should decode at least one datom from existing graph nodes" db_path
  in
  let db = init_db ~schema datoms in
  let query_results = q_string db (query_for_datom first_datom) in
  if
    not
      (List.exists
         (function
           | [ Result_value value ] -> value = first_datom.v
           | _ -> false)
         query_results)
  then
    failf "%s should query the first decoded Logseq datom" db_path;
  let report =
    transact db [ Add (Entity_id (eid (Int64.of_int 9_999_999)), "block/name", String "ocaml local graph smoke") ]
  in
  assert_equal_int
    ("transact against decoded Logseq graph schema in " ^ db_path)
    1
    (List.length
       (q_string
          report.db_after
          "[:find ?e :where [?e :block/name \"ocaml local graph smoke\"]]"));
  if before <> after then failf "read-only datom loading should not modify %s" db_path

let test_all_existing_logseq_graph_datoms_support_query_and_transact () =
  if not (sqlite3_available ()) then
    prerr_endline "Skipping all-graph Logseq datom smoke: sqlite3 is not available"
  else
    match logseq_graph_dbs () with
    | [] -> prerr_endline "Skipping all-graph Logseq datom smoke: no local graphs found"
    | db_paths -> List.iter assert_logseq_datoms_query_and_transact db_paths

let () =
  Random.self_init ();
  test_sqlite_storage_validates_db_attribute_transactions ();
  test_sqlite_storage_random_property_txs ();
  let legacy = ocaml_payload_prefix ^ Sqlite_storage.hex_encode (Marshal.to_string (Internal.Datascript_types.Storage_tail []) []) in
  (match Sqlite_storage.payload_of_content legacy with
   | exception Invalid_argument _ -> ()
   | _ -> failwith "expected unversioned SQLite Marshal row to be rejected");
  test_sqlite_storage_round_trips_ocaml_payloads ();
  test_sqlite_codec_instant_uuid_transit_reps ();
  test_sqlite_storage_raw_layout_after_transact ();
  test_sqlite_storage_does_not_require_sqlite3_binary ();
  test_sqlite_storage_store_and_delete_are_separate ();
  test_sqlite_storage_backed_connections_query_and_transact_after_restore ();
  test_sqlite_storage_restored_reverse_ref_lookup ();
  test_sqlite_storage_backed_connections_filter_entity_rules_and_repeated_transacts ();
  test_sqlite_storage_backed_connections_index_query_and_transact_parity ();
  test_sqlite_storage_backed_composite_values_after_restore ();
  test_sqlite_storage_backed_query_result_shapes_after_restore ();
  test_sqlite_storage_backed_lookup_ref_transacts_after_restore ();
  test_sqlite_storage_backed_not_or_queries_after_restore ();
  test_sqlite_storage_backed_transact_history_and_current_tx_parity ();
  test_sqlite_storage_backed_transact_cljc_batch_after_restore ();
  test_sqlite_storage_backed_pull_sources_and_relation_inputs_after_restore ();
  test_sqlite_storage_backed_reset_schema_and_compaction_parity ();
  test_sqlite_storage_backed_aggregates_and_upserts_after_restore ();
  test_sqlite_storage_backed_parsed_transact_and_query_pull_parity ();
  test_sqlite_storage_backed_query_input_maps_after_restore ();
  test_logseq_sqlite_import_preserves_clojure_collection_values ();
  test_logseq_sqlite_datom_cache_ignores_uuid_values ();
  test_logseq_sqlite_datom_cache_ignores_transit_tag_values ();
  test_logseq_sqlite_datom_cache_spans_ordered_rows ();
  test_logseq_sqlite_query_loads_matching_nodes_without_full_materialization ();
  test_logseq_sqlite_schema_decodes_cached_schema_keys ();
  test_logseq_sqlite_query_treats_timestamp_attrs_as_scalars_when_schema_marks_refs ();
  test_logseq_sqlite_generated_graph_queries_transacted_properties_and_blocks ();
  test_logseq_sqlite_cljs_ordered_leaves_resolve_lookup_refs ();
  test_default_logseq_graph_db_uses_portable_default ();
  test_logseq_graph_dbs_uses_portable_default ();
  test_existing_logseq_graph_is_recognized_read_only ();
  test_all_existing_logseq_graphs_are_recognized_read_only ();
  test_existing_logseq_graph_schema_supports_query_and_transact ();
  test_all_existing_logseq_graph_schemas_support_query_and_transact ();
  test_existing_logseq_graph_datoms_support_query_and_transact ();
  test_existing_logseq_graph_full_datoms_support_query ();
  test_all_existing_logseq_graph_datoms_support_query_and_transact ()
