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

let with_session path use =
  let session = Datascript_sqlite.open_session path in
  Fun.protect ~finally:(fun () -> Datascript_sqlite.close session) (fun () -> use session)

let with_db_path use =
  let path = temp_db_path "datascript-session" in
  Fun.protect ~finally:(fun () -> if Sys.file_exists path then Sys.remove path) (fun () -> use path)

let check_gc_alias path alias =
  with_session path (fun first ->
    let storage = Datascript_sqlite.storage first in
    let datom = datom ~e:1 ~a:"name" ~v:(String "Ada") () in
    ignore (store ~storage (init_db [datom]));
    let before = Option.get (restore storage) in
    let retained = addresses [before] in
    with_session (alias path) (fun second ->
      let other = Datascript_sqlite.storage second in
      let conn = Option.get (restore_conn other) in
      ignore (reset_conn conn (empty_db ()));
      collect_garbage other;
      let remaining = storage_addresses other in
      require (List.for_all (fun key -> List.mem key remaining) retained)
        "SQLite GC discarded another session's live pages";
      require (List.of_seq (datoms before Eavt ()) = [datom]) "old deferred data disappeared";
      Datascript_sqlite.close first;
      collect_garbage other;
      require (storage_addresses other = addresses [db conn]) "closed readers retained old pages";
      ignore (Sys.opaque_identity before)))

let test_gc_across_sessions () =
  with_db_path (fun path -> check_gc_alias path Fun.id);
  with_db_path (fun path ->
    with_db_path (fun link -> check_gc_alias path (fun path -> Unix.link path link; link)));
  with_db_path (fun path ->
    with_db_path (fun link -> check_gc_alias path (fun path -> Unix.symlink (Unix.realpath path) link; link)))

let test_gc_independent_files () =
  with_db_path (fun first ->
    with_db_path (fun second ->
      with_session first (fun reader ->
        let storage = Datascript_sqlite.storage reader in
        let old = store ~storage (empty_db ()) in
        with_session second (fun writer ->
          let target = Datascript_sqlite.storage writer in
          let fresh = store ~storage:target (empty_db ()) in
          collect_garbage target;
          require (storage_addresses target = addresses [fresh]) "GC confused distinct files";
          require (addresses [old] = storage_addresses storage) "unrelated snapshot changed"))))

let test_replaced_database () =
  with_db_path (fun path ->
    with_db_path (fun renamed ->
      with_session path (fun first ->
        let original = Datascript_sqlite.storage first in
        original.storage_store [ "old", Storage_tail [] ];
        Sys.rename path renamed;
        with_session path (fun second ->
          let replacement = Datascript_sqlite.storage second in
          require (storage_addresses replacement = []) "new session followed the renamed file";
          replacement.storage_store [ "new", Storage_tail [] ]);
        require (storage_addresses original = [ "old" ]) "reader switched to a replacement file")))

let test_private_memory_sessions () =
  with_session ":memory:" (fun first ->
    let storage = Datascript_sqlite.storage first in
    storage.storage_store [ "old", Storage_tail [] ];
    with_session ":memory:" (fun second ->
      require (storage_addresses (Datascript_sqlite.storage second) = [])
        "anonymous SQLite sessions unexpectedly shared data");
    require (storage_addresses storage = [ "old" ]) "peer close discarded a live database")

let test_legacy_path_api () =
  let path = ":memory:" in
  Datascript_sqlite.sqlite_open path;
  Fun.protect ~finally:(fun () -> Datascript_sqlite.sqlite_close path) (fun () ->
    Datascript_sqlite.sqlite_store path [ "key", "value" ];
    require (Datascript_sqlite.sqlite_restore path "key" = Some "value") "raw restore";
    Datascript_sqlite.sqlite_delete path [ "key" ];
    require (Datascript_sqlite.sqlite_list_addresses path = []) "raw delete")

let test_empty_raw_delete () =
  let path = temp_db_path "datascript-empty-delete" in
  Fun.protect
    ~finally:(fun () ->
      Datascript_sqlite.sqlite_close path;
      if Sys.file_exists path then Sys.remove path)
    (fun () ->
      Datascript_sqlite.sqlite_delete path [];
      require (not (Sys.file_exists path)) "an empty delete created a database")

let test_uninitialized_raw_head () =
  let path = temp_db_path "datascript-raw-head" in
  Fun.protect
    ~finally:(fun () ->
      Datascript_sqlite.sqlite_close path;
      if Sys.file_exists path then Sys.remove path)
    (fun () ->
      (match Datascript_sqlite.sqlite_head path with
       | exception Failure message when String.ends_with ~suffix:"no such table: kvs" message -> ()
       | _ -> failwith "reading the raw head initialized the schema");
      Datascript_sqlite.sqlite_open path;
      require (Datascript_sqlite.sqlite_head path = (None, None)) "missing initialized head")

let () =
  test_uninitialized_raw_head ();
  test_empty_raw_delete ();
  test_private_memory_sessions ();
  test_replaced_database ();
  test_legacy_path_api ();
  test_storage_roundtrip ();
  test_delete_batch_is_atomic ();
  test_gc_preserves_deferred_sqlite_reads ();
  test_gc_across_sessions ();
  test_gc_independent_files ();
  test_session_close_blocks_use ()
