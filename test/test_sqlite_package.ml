open Datascript

let require condition message =
  if not condition then failwith message

let temp_db_path name =
  let path = Filename.temp_file name ".sqlite" in
  Sys.remove path;
  path

let indexed =
  { cardinality = One
  ; unique = Some Identity
  ; indexed = true
  ; is_component = false
  ; no_history = false
  ; doc = None
  ; value_type = Some StringType
  ; tuple_attrs = None
  ; tuple_types = None
  }

let test_wide_numbers () =
  let module Codec = Datascript_sqlite_codec in
  let legacy =
    {|[[[1,"~:amount",9.223372036854776e+18,536870912],
        [2,"^0","~i9223372036854775807",536870912],
        [3,"^0",["^ ","~:nested",[9007199254740992.0,-1e18,"~i9007199254740992",
           "~~d9.223372036854776e+18","quoted \"9.223372036854776e+18\""]],536870912]]]|}
  in
  let amount e v = datom ~e ~a:"amount" ~v () in
  let nested =
    Vector [ Float 0x1p53; Float (-1e18); Int64 9007199254740992L
           ; String "~d9.223372036854776e+18"; String {|quoted "9.223372036854776e+18"|} ]
  in
  let expected = Storage_tail
    [[ amount 1 (Float 0x1p63); amount 2 (Int64 Int64.max_int)
     ; amount 3 (Map [Keyword "nested", nested]) ]]
  in
  require (Codec.decode legacy = expected) "legacy Transit numbers lost precision or type";
  require (Codec.decode (Codec.encode expected) = expected) "Transit numbers changed on rewrite";
  let cached_map key expected_key =
    let wire = Printf.sprintf
      {|[[[1,"~:amount",["^ ",%s,"~i9223372036854775807","~:nested","^1"],536870912]]]|} key
    in
    let entries = [ expected_key, Int64 Int64.max_int; Keyword "nested", Keyword "nested" ] in
    require (Codec.decode wire = Storage_tail [[amount 1 (Map entries)]])
      ("numeric map key changed the Transit cache: " ^ key)
  in
  cached_map "1e18" (Float 1e18);
  cached_map "9007199254740993" (Int64 9007199254740993L);
  cached_map "-9007199254740993" (Int64 (-9007199254740993L));
  let values =
    [ Float (-0x1p63); Float (Float.pred 0x1p63); Float 0x1p63; Float (Float.succ 0x1p63)
    ; Float 1e18; Float 0x1p53; Float (-0x1p53); Int64 Int64.min_int; Int64 Int64.max_int ]
  in
  let path = temp_db_path "datascript-wide-numbers" in
  let session = Datascript_sqlite.open_session path in
  Fun.protect
    ~finally:(fun () -> Datascript_sqlite.close session; Sys.remove path)
    (fun () ->
      let storage = Datascript_sqlite.storage session in
      let facts = List.mapi (fun i value -> amount (i + 1) value) values in
      ignore (store ~storage (init_db facts));
      let restored = Option.get (restore storage) in
      require (List.of_seq (datoms restored Eavt ()) = facts) "SQLite changed wide numbers")

let test_storage_roundtrip () =
  let path = temp_db_path "datascript-sqlite-package" in
  let session = Datascript_sqlite.open_session path in
  let storage = Datascript_sqlite.storage session in
  let db = empty_db ~schema:[ "todo/id", indexed ] ~storage () in
  let report =
    transact
      db
      [ Add (Temp_id "todo-1", "todo/id", String "todo-1")
      ; Add (Temp_id "todo-1", "todo/title", String "Move storage into datascript")
      ]
  in
  ignore (store ~storage report.db_after);
  let restored =
    match restore storage with
    | Some db -> db
    | None -> failwith "expected SQLite storage to restore a database"
  in
  let entity =
    match entity restored (Lookup_ref ("todo/id", String "todo-1")) with
    | Some entity -> entity
    | None -> failwith "expected restored todo entity"
  in
  require
    (entity_attr entity "todo/title" = Some (One_value (String "Move storage into datascript")))
    "expected restored entity title";
  require
    (List.mem Storage.root_address (storage_addresses storage))
    "expected SQLite storage to contain the root address";
  let _packaged_logseq_reader = Logseq_sqlite_storage.inspect in
  Datascript_sqlite.close session

let test_gc_preserves_deferred_sqlite_reads () =
  let path = temp_db_path "datascript-sqlite-gc" in
  let session = Datascript_sqlite.open_session path in
  Fun.protect
    ~finally:(fun () -> Datascript_sqlite.close session; Sys.remove path)
    (fun () ->
      let storage = Datascript_sqlite.storage session in
      let conn = create_conn ~storage () in
      let write prefix =
        List.init 300 (fun i ->
          Add (Entity_id (i + 1), "name", String (prefix ^ string_of_int i)))
        |> transact_conn conn |> ignore
      in
      write "before";
      let before = Option.get (restore storage) in
      write "after";
      collect_garbage (Datascript_sqlite.storage session);
      let check db expected =
        let d = Option.get (find_datom db Eavt ~e:300 ~a:"name" ()) in
        require (d.v = String expected) "unexpected SQLite value after GC"
      in
      check before "before299";
      check (Option.get (restore storage)) "after299")

let test_delete_batch_is_atomic () =
  let path = temp_db_path "datascript-delete-batch" in
  let session = Datascript_sqlite.open_session path in
  let storage = Datascript_sqlite.storage session in
  let execute sql =
    let db = Sqlite3.db_open path in
    Fun.protect
      ~finally:(fun () -> ignore (Sqlite3.db_close db))
      (fun () -> Sqlite3.Rc.check (Sqlite3.exec db sql))
  in
  Fun.protect
    ~finally:(fun () -> Datascript_sqlite.close session; Sys.remove path)
    (fun () ->
      let keys = [ "a"; "b"; "c" ] in
      storage.storage_store (List.map (fun key -> key, Storage_tail []) keys);
      execute "CREATE TRIGGER stop_delete BEFORE DELETE ON kvs WHEN OLD.address = 'b' \
               BEGIN SELECT RAISE(ABORT, 'stop batch'); END";
      storage.storage_delete [];
      (match storage.storage_delete keys with
       | () -> failwith "expected the trigger to abort deletion"
       | exception Failure message ->
         require (String.ends_with ~suffix:"stop batch" message) "unexpected delete error");
      require (storage_addresses storage = keys) "a failed delete batch removed some rows";
      execute "DROP TRIGGER stop_delete";
      storage.storage_delete [ "a"; "a"; "missing"; "b" ];
      require (storage_addresses storage = [ "c" ]) "delete retry should leave only c")

let test_session_close_blocks_use () =
  let path = temp_db_path "datascript-sqlite-session-close" in
  let session = Datascript_sqlite.open_session path in
  let storage = Datascript_sqlite.storage session in
  Datascript_sqlite.close session;
  match storage.storage_list_addresses () with
  | _ -> failwith "expected closed SQLite session to reject storage operations"
  | exception Invalid_argument message ->
      require
        (String.equal message "SQLite session is closed")
        "expected closed session error message"

let () =
  test_wide_numbers ();
  test_storage_roundtrip ();
  test_delete_batch_is_atomic ();
  test_gc_preserves_deferred_sqlite_reads ();
  test_session_close_blocks_use ()
