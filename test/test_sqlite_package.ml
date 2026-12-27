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
      Datascript_sqlite.compact session;
      let check db expected =
        let d = Option.get (find_datom db Eavt ~e:300 ~a:"name" ()) in
        require (d.v = String expected) "unexpected SQLite value after GC"
      in
      check before "before299";
      check (Option.get (restore storage)) "after299")

let execute path sql =
  let db = Sqlite3.db_open path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close db))
    (fun () -> Sqlite3.Rc.check (Sqlite3.exec db sql))

let test_legacy_database () =
  let path = temp_db_path "datascript-legacy" in
  let size () = In_channel.with_open_bin path In_channel.length in
  let with_session f =
    let session = Datascript_sqlite.open_session path in
    Fun.protect ~finally:(fun () -> Datascript_sqlite.close session)
      (fun () -> f session (Datascript_sqlite.storage session))
  in
  let original = String.make 65536 'x' in
  let extra = String.make 65536 'y' ^ "λ" in
  let check db e expected =
    let d = Option.get (find_datom db Eavt ~e ~a:"body" ()) in
    require (d.v = String expected) "unexpected value after SQLite restore"
  in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () ->
    execute path (Printf.sprintf {|
      CREATE TABLE kvs (address TEXT PRIMARY KEY NOT NULL, payload TEXT NOT NULL);
      INSERT INTO kvs VALUES
      ('0','["^ ","~:schema",["^ "],"~:max-eid",1,"~:max-tx",536870913,
             "~:eavt","2","~:aevt","3","~:avet","4","~:max-addr",4,
             "~:branching-factor",32,"~:ref-type","~:strong"]'),
      ('1','[]'),
      ('2','["^ ","~:keys",[[1,"~:body","%s",536870913]]]'),
      ('3','["^ ","~:keys",[[1,"~:body","%s",536870913]]]'),
      ('4','["^ ","~:keys",[]]');
    |} original original);
    let old_size = size () in
    with_session (fun _ storage ->
      let conn = Option.get (restore_conn storage) in
      check (db conn) 1 original;
      ignore (transact_conn conn [ Add (Entity_id 2, "body", String extra) ]));
    require (size () < Int64.add old_size (Int64.of_int (String.length extra)))
      "a compressible transaction grew the file by the full value size";
    let check_both storage =
      let restored = Option.get (restore storage) in
      check restored 1 original;
      check restored 2 extra
    in
    with_session (fun session storage ->
      check_both storage;
      let addresses = storage_addresses storage in
      Datascript_sqlite.compact session;
      require (storage_addresses storage = addresses) "compaction changed storage addresses";
      Datascript_sqlite.compact session);
    require (size () < old_size)
      "compacting repeated legacy values did not shrink the file";
    with_session (fun _ storage -> check_both storage))

let test_compressed_payload_failures () =
  let path = temp_db_path "datascript-corrupt" in
  let session = Datascript_sqlite.open_session path in
  let storage = Datascript_sqlite.storage session in
  Fun.protect
    ~finally:(fun () -> Datascript_sqlite.close session; Sys.remove path)
    (fun () ->
      let payload =
        Storage_tail [ [ datom ~e:1 ~a:"body" ~v:(String (String.make 4096 'x')) ~tx:1 () ] ]
      in
      execute path "CREATE TRIGGER stop_store BEFORE INSERT ON kvs WHEN NEW.address = 'b' \
                    BEGIN SELECT RAISE(ABORT, 'stop batch'); END";
      let entries =
        List.init 2101 (fun i -> (if i = 2100 then "b" else string_of_int i), payload)
      in
      (match storage.storage_store entries with
       | exception Failure message ->
         require (String.ends_with ~suffix:"stop batch" message) "unexpected store error"
       | () -> failwith "expected trigger to abort the compressed batch");
      require (storage_addresses storage = []) "partial batch survived a failed store";
      storage.storage_store [ "a", payload ];
      execute path "UPDATE kvs SET payload = substr(payload, 1, length(payload) - 1)";
      (match storage.storage_restore "a" with
       | exception Failure message ->
         require (String.equal message "Invalid compressed SQLite payload") "unexpected read error"
       | _ -> failwith "truncated SQLite payload should fail to restore");
      storage.storage_store [ "a", payload ];
      require (storage.storage_restore "a" = Some payload) "session unusable after a bad read")

let test_compressed_content () =
  let contents =
    Array.init 2101 (fun i ->
      if i mod 17 = 0 then "[]" else string_of_int i ^ String.make 4190 'x' ^ "中文🌍")
  in
  let packed = Datascript_sqlite.compress_content contents in
  Array.iteri (fun i -> function
    | None -> require (contents.(i) = "[]") "expected a compressed value"
    | Some frame ->
        require (Datascript_sqlite.decompress_content frame = contents.(i))
          "compressed batch returned the wrong row") packed

let test_update_in_place () =
  let path = temp_db_path "datascript-overwrite" in
  let session = Datascript_sqlite.open_session path in
  let storage = Datascript_sqlite.storage session in
  Fun.protect
    ~finally:(fun () -> Datascript_sqlite.close session; Sys.remove path)
    (fun () ->
      storage.storage_store [ "1", Storage_tail []; "other", Storage_tail [] ];
      let payload = Storage_tail [ [ datom ~e:1 ~a:"body" ~v:(String (String.make 512 'x')) () ] ] in
      let entries = [ "1", payload ] in
      storage.storage_store entries;
      let contents () = In_channel.with_open_bin path In_channel.input_all in
      let before = contents () in
      storage.storage_store entries;
      require (contents () = before) "storing an identical tail rewrote SQLite pages";
      let db = Sqlite3.db_open path in
      Fun.protect ~finally:(fun () -> ignore (Sqlite3.db_close db)) (fun () ->
        let sql = "SELECT rowid, hex(substr(payload, 1, 4)) FROM kvs WHERE address = '1'" in
        let row = ref [||] in
        Sqlite3.Rc.check (Sqlite3.exec db ~cb:(fun values _ -> row := values) sql);
        require (!row = [| Some "1"; Some "28B52FFD" |]) "expected a Zstd frame in the original row");
      require (storage.storage_restore "1" = Some payload)
        "expected updated transaction tail")

let test_delete_batch_is_atomic () =
  let path = temp_db_path "datascript-delete-batch" in
  let session = Datascript_sqlite.open_session path in
  let storage = Datascript_sqlite.storage session in
  let execute = execute path in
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

let test_reopen_shared_connection () =
  let first = Datascript_sqlite.open_session ":memory:" in
  let second = Datascript_sqlite.open_session ":memory:" in
  Datascript_sqlite.close first;
  Fun.protect ~finally:(fun () -> Datascript_sqlite.close second) (fun () ->
    let storage = Datascript_sqlite.storage second in
    storage.storage_store [ "a", Storage_tail [] ];
    require (storage_addresses storage = [ "a" ]) "reopened connection has no kvs table")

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
  test_storage_roundtrip ();
  test_legacy_database ();
  test_compressed_payload_failures ();
  test_compressed_content ();
  test_update_in_place ();
  test_reopen_shared_connection ();
  test_delete_batch_is_atomic ();
  test_gc_preserves_deferred_sqlite_reads ();
  test_session_close_blocks_use ()
