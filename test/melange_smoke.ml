open Datascript

let fail message = raise (Failure message)

let assert_equal_string label expected actual =
  if expected <> actual then
    fail (label ^ ": expected " ^ expected ^ " but got " ^ actual)

let assert_equal_string_list label expected actual =
  if expected <> actual then fail (label ^ ": string lists did not match")

let () =
  let db =
    empty_db ()
    |> db_with [ Add (Entity_id 1, "name", String "Ivan") ]
  in
  (match q_string db "[:find ?name :where [1 :name ?name]]" with
   | [ [ Result_value (String "Ivan") ] ] -> ()
   | _ -> fail "Melange query returned an unexpected result");
  assert_equal_string
    "Melange regex replace"
    "a-#-b-#"
    (Built_ins.replace_regex "a-12-b-34" "[0-9]+" "#");
  assert_equal_string_list
    "Melange regex seq"
    [ "123"; "456" ]
    (Built_ins.regex_seq "[0-9]+" "a123b456")

let () =
  let schema = schema_of_edn_string "{:tag {:db/cardinality :db.cardinality/many}}" in
  let db =
    empty_db ~schema ()
    |> db_with
         [ Add (Entity_id 1, "tag", String "a")
         ; Add (Entity_id 1, "extra", String "a")
         ; Add (Entity_id 1, "tag", String "b")
         ; Add (Entity_id 1, "extra", String "b") ]
  in
  let values a = datoms db Eavt ~e:1 ~a () |> Seq.map (fun d -> d.v) |> List.of_seq in
  if values "tag" <> [String "a"; String "b"] || values "extra" <> [String "b"] then
    fail "An undeclared attribute must retain cardinality one alongside a many attribute"

let () =
  let base = memory_storage () in
  let reads = ref 0 in
  let storage = { base with storage_restore = (fun address ->
    incr reads; base.storage_restore address) } in
  let schema = schema_of_edn_string "{:name {:db/index true}}" in
  let db = init_db ~schema [datom ~e:1 ~a:"name" ~v:(String "v") ()] in
  ignore (store ~storage db);
  let restored = Option.get (restore storage) in
  reads := 0;
  List.iter (fun set ->
    if Persistent_sorted_set.count set <> 1 || Persistent_sorted_set.count set <> 1 then
      failwith "restored smoke count differs")
    [restored.eavt_index;restored.aevt_index;restored.avet_index];
  if !reads <> 0 then failwith "restored smoke count loaded storage"

let () =
  let storage = memory_storage () in
  let schema = schema_of_edn_string "{:parent {:db/valueType :db.type/ref} :label {:db/index true}}" in
  let row a = datom ~e:1 ~a ~v:(Int64 7L) () in
  ignore (store ~storage (init_db ~schema [row "parent"; row "label"; row "extra"]));
  let db = Option.get (restore storage) in
  let value a = (Option.get (find_datom db Eavt ~e:1 ~a ())).v in
  if value "extra" <> Int64 7L || value "label" <> Int64 7L || value "parent" <> Ref 7 then
    fail "Restoring a partial schema must only coerce the declared reference"

let () =
  let storage = memory_storage () in
  let save name =
    ignore (store ~storage (init_db [ datom ~e:1 ~a:"name" ~v:(String name) () ]))
  in
  save "before";
  let before = Option.get (restore storage) in
  save "after";
  collect_garbage storage;
  if (Option.get (find_datom before Eavt ~e:1 ())).v <> String "before" then
    failwith "GC lost a live snapshot"

let () =
  let backend = memory_storage () in
  let first = create_conn ~storage:backend () in
  let alias = Option.get (storage (db first)) in
  let second = Option.get (restore_conn alias) in
  let write conn id = transact_conn conn [Add (Entity_id id, "x", Bool true)] in
  ignore (write second 2);
  match write first 1 with
  | _ -> failwith "aliased writer overwrote the committed tail"
  | exception Invalid_argument message when message = "stale storage snapshot" -> ()
