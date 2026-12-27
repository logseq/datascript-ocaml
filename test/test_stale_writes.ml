open Datascript

let add e = Add (Entity_id e, "x", Int64 (Int64.of_int e))

let require_stale write =
  match write () with
  | _ -> failwith "stale writer replaced a committed snapshot"
  | exception Invalid_argument message when message = "stale storage snapshot" -> ()

let check_writes storage other =
  let writer = create_conn ~storage () in
  let stale () = Option.get (restore_conn other) in
  let tail = stale () and full = stale () and resetting = stale () in
  let bound = Option.get (Datascript.storage (db tail)) in
  let alias = Option.get (restore_conn bound) in
  ignore (transact_conn writer [add 1]);
  if Storage.restore_tail_groups bound = [] then failwith "writer hid the latest storage head";
  require_stale (fun () -> transact_conn alias [add 3]);
  require_stale (fun () -> transact_conn tail [add 2]);
  require_stale (fun () -> transact_conn full (List.init 64 (fun i -> add (i + 2))));
  require_stale (fun () -> reset_conn resetting (empty_db ()));
  let restored = stale () in
  let ids () = datoms (Option.get (restore other)) Eavt () |> Seq.map (fun d -> d.e) |> List.of_seq in
  if ids () <> [1] then failwith "stale writer changed the persisted tail";
  let alias = Option.get (restore_conn (Option.get (Datascript.storage (db restored)))) in
  ignore (transact_conn alias [add 2]);
  require_stale (fun () -> transact_conn restored [add 3]);
  let restored = stale () in
  if ids () <> [1; 2] then failwith "fresh writer could not extend the persisted tail";
  ignore (reset_conn restored (empty_db ()));
  let root = stale () in
  ignore (transact_conn restored (List.init 64 (fun i -> add (i + 1))));
  if Storage.restore_tail_groups storage <> [] then failwith "expected compacted root";
  require_stale (fun () -> transact_conn root [add 99]);
  if ids () <> List.init 64 succ then failwith "stale writer changed the compacted snapshot"

(* Whitespace leaves a decoded Transit payload unchanged. External writes
   must still invalidate the exact snapshot used by the SQLite connection. *)
let check_external_write path storage address =
  let conn = Option.get (restore_conn storage) in
  let external_db = Sqlite3.db_open path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close external_db))
    (fun () ->
      let sql = Printf.sprintf "UPDATE kvs SET payload = payload || ' ' WHERE address = '%s'" address in
      Sqlite3.Rc.check (Sqlite3.exec external_db sql));
  require_stale (fun () -> transact_conn conn [add 80]);
  let fresh = Option.get (restore_conn storage) in
  ignore (transact_conn fresh [add 81])

let check_explicit_write storage =
  let writer = create_conn ~storage () in
  let exposed = Option.get (Datascript.storage (db writer)) in
  let tail = [[datom ~tx:(tx0 + 1) ~e:10 ~a:"x" ~v:(Int64 10L) ()]] in
  Storage.store_tail exposed tail;
  require_stale (fun () -> transact_conn writer [add 2]);
  if Storage.restore_tail_groups storage <> tail then failwith "explicit tail was discarded";
  let restored = Option.get (restore_conn storage) in
  let exposed = Option.get (db restored).storage_ref in
  exposed.storage_store [Storage.tail_address, Storage_tail []];
  require_stale (fun () -> transact_conn restored [add 3])

let check_post_write_failure () =
  let disk = memory_storage () in
  let inject_failure = ref false in
  let fail_next_read = ref false in
  let storage =
    { disk with
      storage_store = (fun entries -> disk.storage_store entries; fail_next_read := !inject_failure)
    ; storage_restore = (fun address ->
        if !fail_next_read then begin fail_next_read := false; failwith "unavailable after write" end;
        disk.storage_restore address)
    }
  in
  let writer = create_conn ~storage () in
  inject_failure := true;
  ignore (transact_conn writer [add 1]);
  inject_failure := false;
  fail_next_read := false;
  ignore (transact_conn writer [add 2]);
  if List.length (Storage.restore_tail_groups disk) <> 2 then failwith "writer lost its durable base"

let check_delegated_tail () =
  let disk = memory_storage () in
  let writes = ref 0 in
  let storage_store = function
    | [address, Storage_tail tail] when address = Storage.tail_address ->
      incr writes;
      Storage.store_tail disk tail
    | entries -> disk.storage_store entries
  in
  let backend = { disk with storage_store } in
  let writer = create_conn ~storage:backend () in
  let other = Option.get (restore_conn backend) in
  ignore (transact_conn writer [add 1]);
  require_stale (fun () -> transact_conn other [add 2]);
  ignore (transact_conn writer [add 3]);
  if !writes <> 2 || List.length (Storage.restore_tail_groups disk) <> 2 then
    failwith "delegated writes must publish only the current writer's tail"

let check_reentrant_write ~same =
  let disk = memory_storage () in
  let before_store = ref ignore in
  let storage_store entries =
    let nested = !before_store in
    before_store := ignore;
    nested ();
    disk.storage_store entries
  in
  let backend = { disk with storage_store } in
  let outer = create_conn ~storage:backend () in
  let inner = if same then outer else Option.get (restore_conn backend) in
  let rejected = ref false in
  before_store := (fun () ->
    (* A read-only reopen and an unbacked transaction need no writer. *)
    ignore (Option.get (restore_conn backend));
    ignore (transact_conn (create_conn ()) [add 2]);
    match transact_conn inner [add 2] with
    | _ -> ()
    | exception Invalid_argument message when message = "reentrant storage write" ->
      rejected := true);
  ignore (transact_conn outer [add 1]);
  if not !rejected then failwith "nested transaction committed during a storage write";
  if find_datom (db inner) Eavt ~e:2 () <> None then failwith "nested transaction changed live state";
  ignore (transact_conn outer [add 3]);
  let persisted = Option.get (restore disk) in
  let ids = datoms persisted Eavt () |> Seq.map (fun d -> d.e) |> List.of_seq in
  if ids <> [1; 3] then failwith "nested transaction changed the outer tail"

let () =
  check_reentrant_write ~same:false;
  check_reentrant_write ~same:true;
  check_delegated_tail ();
  check_post_write_failure ();
  check_explicit_write (memory_storage ());
  let memory = memory_storage () in
  check_writes memory memory;
  let dir = Filename.temp_dir "datascript-stale-writer" "" in
  Fun.protect
    ~finally:(fun () ->
      Array.iter (fun name -> Sys.remove (Filename.concat dir name)) (Sys.readdir dir);
      Sys.rmdir dir)
    (fun () -> check_writes (file_storage dir) (file_storage dir));
  let path = Filename.temp_file "datascript-stale-writer" ".sqlite" in
  let session = Datascript_sqlite.open_session path in
  let second = Datascript_sqlite.open_session path in
  Fun.protect
    ~finally:(fun () -> Datascript_sqlite.close second; Datascript_sqlite.close session; Sys.remove path)
    (fun () ->
      let storage = Datascript_sqlite.storage session in
      check_explicit_write storage;
      check_writes storage storage;
      check_writes storage (Datascript_sqlite.storage second);
      check_external_write path storage Storage.root_address;
      check_external_write path storage Storage.tail_address)
