open Datascript

let execute path sql =
  let db = Sqlite3.db_open path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close db))
    (fun () -> Sqlite3.Rc.check (Sqlite3.exec db sql))

let () =
  let path = Filename.temp_file "datascript-store-batch" ".sqlite" in
  let session = Datascript_sqlite.open_session path in
  Fun.protect
    ~finally:(fun () -> Datascript_sqlite.close session; Sys.remove path)
    (fun () ->
      let storage = Datascript_sqlite.storage session in
      execute path "CREATE TRIGGER stop_store BEFORE INSERT ON kvs WHEN NEW.address = 'b' \
                    BEGIN SELECT RAISE(ABORT, 'stop batch'); END";
      let entries = ["a", Storage_tail []; "b", Storage_tail []] in
      (match storage.storage_store entries with
       | () -> failwith "expected the trigger to abort storage"
       | exception Failure message ->
         if not (String.ends_with ~suffix:"stop batch" message) then failwith message);
      if storage_addresses storage <> [] then failwith "failed store leaked the first row";
      execute path "DROP TRIGGER stop_store";
      storage.storage_store entries;
      if storage_addresses storage <> ["a"; "b"] then failwith "store retry failed")
