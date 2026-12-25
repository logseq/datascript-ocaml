open Datascript

module Sqlite_storage = Logseq_sqlite_storage

let indexed =
  { cardinality = One
  ; unique = None
  ; indexed = true
  ; is_component = false
  ; no_history = false
  ; doc = None
  ; value_type = None
  ; tuple_attrs = None
  ; tuple_types = None
  }

let unique_identity = { indexed with unique = Some Identity }
let ref_attr = { indexed with indexed = false; value_type = Some RefType }

let schema =
  [ "block/id", unique_identity
  ; "block/journal-day", indexed
  ; "block/content", indexed
  ; "block/order", indexed
  ; "block/collapsed", indexed
  ; "block/parent", ref_attr
  ]

let entity_count = int_of_string (if Array.length Sys.argv > 1 then Sys.argv.(1) else "20000")

let datoms_for size =
  List.concat
    (List.init size (fun index ->
       let e = index + 1 in
       [ datom ~e ~a:"block/id" ~v:(String (Printf.sprintf "block-%07d" e)) ()
       ; datom ~e ~a:"block/journal-day" ~v:(String "2026-06-27") ()
       ; datom ~e ~a:"block/content" ~v:(String (Printf.sprintf "Block content %07d lorem ipsum dolor" e)) ()
       ; datom ~e ~a:"block/order" ~v:(Float (float_of_int e)) ()
       ; datom ~e ~a:"block/collapsed" ~v:(Bool (e mod 2 = 0)) ()
       ]))

let time f =
  Gc.compact ();
  let start = Unix.gettimeofday () in
  let result = f () in
  result, (Unix.gettimeofday () -. start) *. 1000.0

let time_repeat iterations f =
  Gc.compact ();
  let start = Unix.gettimeofday () in
  for _ = 1 to iterations do
    ignore (f ())
  done;
  ((Unix.gettimeofday () -. start) *. 1_000_000.0) /. float_of_int iterations

let seq_length seq = Seq.fold_left (fun count _ -> count + 1) 0 seq

let file_size path =
  if Sys.file_exists path then (Unix.stat path).st_size else 0

let remove_if_exists path =
  if Sys.file_exists path then Sys.remove path

let sqlite_path label =
  Filename.concat
    (Filename.get_temp_dir_name ())
    (Printf.sprintf "datascript-full-impl-%s-%d-%d.sqlite" label (Unix.getpid ()) (Random.bits ()))

let with_sqlite_db label f =
  let path = sqlite_path label in
  Fun.protect
    ~finally:(fun () ->
      remove_if_exists path;
      remove_if_exists (path ^ "-wal");
      remove_if_exists (path ^ "-shm"))
    (fun () -> f path)

let transaction_ops tx_index =
  let e = entity_count + tx_index + 1 in
  [ Add (Entity_id e, "block/id", String (Printf.sprintf "tx-block-%07d" e))
  ; Add (Entity_id e, "block/journal-day", String "2026-06-28")
  ; Add (Entity_id e, "block/content", String (Printf.sprintf "Tx block %07d" e))
  ; Add (Entity_id e, "block/order", Float (float_of_int e))
  ; Add (Entity_id e, "block/collapsed", Bool false)
  ]

let run () =
  Random.self_init ();
  Printf.printf "entities\t%d\n%!" entity_count;
  Printf.printf "facts\t%d\n%!" (entity_count * 5);
  let initial_datoms = datoms_for entity_count in
  let db, build_ms = time (fun () -> init_db ~schema initial_datoms) in
  Printf.printf "memory_build_ms\t%.3f\n%!" build_ms;
  let scan_eavt_first_us = time_repeat 500 (fun () -> Seq.uncons (datoms db Eavt ~e:(entity_count / 2) ())) in
  Printf.printf "scan_eavt_first_us\t%.3f\n%!" scan_eavt_first_us;
  let scan_aevt_first_us = time_repeat 500 (fun () -> Seq.uncons (datoms db Aevt ~a:"block/id" ())) in
  Printf.printf "scan_aevt_first_us\t%.3f\n%!" scan_aevt_first_us;
  let scan_avet_exact_us =
    time_repeat 500 (fun () ->
      seq_length (datoms db Avet ~a:"block/id" ~v:(String "block-0001000") ()))
  in
  Printf.printf "scan_avet_exact_us\t%.3f\n%!" scan_avet_exact_us;
  let query_us =
    time_repeat 1000 (fun () ->
      q_string db "[:find ?e :where [?e :block/id \"block-0001000\"]]")
  in
  Printf.printf "query_exact_us\t%.3f\n%!" query_us;
  let tx_count = 500 in
  let db_after_txs, incremental_tx_ms =
    time (fun () ->
      let db = ref db in
      for tx = 0 to tx_count - 1 do
        db := db_with (transaction_ops tx) !db
      done;
      !db)
  in
  Printf.printf "incremental_tx_ms\t%.3f\n%!" incremental_tx_ms;
  Printf.printf "tx_count\t%d\n%!" tx_count;
  ignore db_after_txs;
  with_sqlite_db "snapshot" (fun path ->
    let storage = Sqlite_storage.storage path in
    let stored, snapshot_write_ms = time (fun () -> store ~storage db) in
    ignore stored;
    let snapshot_bytes = file_size path in
    let restored, restore_ms = time (fun () -> restore (Sqlite_storage.storage path)) in
    let restored_count, restore_scan_ms =
      time (fun () ->
        match restored with
        | Some restored -> seq_length (datoms restored Eavt ())
        | None -> -1)
    in
    if restored_count <> entity_count * 5 then
      failwith "snapshot restore returned unexpected datom count";
    Printf.printf "snapshot_write_ms\t%.3f\n%!" snapshot_write_ms;
    Printf.printf "snapshot_bytes\t%d\n%!" snapshot_bytes;
    Printf.printf "snapshot_restore_ms\t%.3f\n%!" restore_ms;
    Printf.printf "snapshot_restore_scan_ms\t%.3f\n%!" restore_scan_ms);
  with_sqlite_db "conn" (fun path ->
    let storage = Sqlite_storage.storage path in
    let conn = conn_from_db (init_db ~schema ~storage initial_datoms) in
    let _, conn_tx_ms =
      time (fun () ->
        for tx = 0 to 199 do
          ignore (transact_conn conn (transaction_ops tx))
        done)
    in
    Printf.printf "conn_200tx_ms\t%.3f\n%!" conn_tx_ms;
    Printf.printf "conn_file_bytes\t%d\n%!" (file_size path));
  with_sqlite_db "notail" (fun path ->
    let storage = Sqlite_storage.storage path in
    let initial_db = store ~storage (init_db ~schema ~storage initial_datoms) in
    let _, notail_tx_ms =
      time (fun () ->
        let db = ref initial_db in
        for tx = 0 to 199 do
          let report = with_tx !db (transaction_ops tx) in
          db := store ~storage report.db_after
        done)
    in
    Printf.printf "notail_200tx_ms	%.3f
%!" notail_tx_ms;
    Printf.printf "notail_file_bytes	%d
%!" (file_size path))


let () = run ()
