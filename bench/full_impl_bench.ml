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

type process_usage =
  { user_cpu_ms : float
  ; system_cpu_ms : float
  ; rss_bytes : int64
  ; logical_read_bytes : int64
  ; logical_write_bytes : int64
  ; storage_read_bytes : int64
  ; storage_write_bytes : int64
  }

let trim_string value =
  let start = ref 0 in
  let stop = ref (String.length value) in
  while !start < !stop && (value.[!start] = ' ' || value.[!start] = '\t') do
    incr start
  done;
  while !stop > !start && (value.[!stop - 1] = ' ' || value.[!stop - 1] = '\t') do
    decr stop
  done;
  String.sub value !start (!stop - !start)

let proc_io_metric values key =
  match List.assoc_opt key values with
  | Some value -> Int64.of_string value
  | None -> 0L

let read_proc_io () =
  try
    let channel = open_in "/proc/self/io" in
  let rec loop values =
    match input_line channel with
    | line ->
      (match String.index_opt line ':' with
       | Some colon ->
         let key = String.sub line 0 colon in
         let value = trim_string (String.sub line (colon + 1) (String.length line - colon - 1)) in
         loop ((key, value) :: values)
       | None -> loop values)
    | exception End_of_file ->
      close_in channel;
      values
  in
    let values = loop [] in
    ( proc_io_metric values "rchar"
    , proc_io_metric values "wchar"
    , proc_io_metric values "read_bytes"
    , proc_io_metric values "write_bytes" )
  with
  | Sys_error _ -> 0L, 0L, 0L, 0L

let proc_status_bytes key =
  try
    let channel = open_in "/proc/self/status" in
  let rec loop () =
    match input_line channel with
    | line ->
      if String.length line >= String.length key && String.sub line 0 (String.length key) = key then begin
        close_in channel;
        match String.split_on_char ' ' line |> List.filter (fun part -> part <> "") with
        | _ :: kib :: _ -> Int64.mul (Int64.of_string kib) 1024L
        | _ -> 0L
      end else
        loop ()
    | exception End_of_file ->
      close_in channel;
      0L
  in
    loop ()
  with
  | Sys_error _ -> 0L

let process_usage () =
  let times = Unix.times () in
  let logical_read, logical_write, storage_read, storage_write = read_proc_io () in
  { user_cpu_ms = times.Unix.tms_utime *. 1000.0
  ; system_cpu_ms = times.Unix.tms_stime *. 1000.0
  ; rss_bytes = proc_status_bytes "VmRSS:"
  ; logical_read_bytes = logical_read
  ; logical_write_bytes = logical_write
  ; storage_read_bytes = storage_read
  ; storage_write_bytes = storage_write
  }

let print_usage_delta label before after =
  Printf.printf "%s_cpu_user_ms\t%.3f\n%!" label (after.user_cpu_ms -. before.user_cpu_ms);
  Printf.printf "%s_cpu_system_ms\t%.3f\n%!" label (after.system_cpu_ms -. before.system_cpu_ms);
  Printf.printf "%s_cpu_total_ms\t%.3f\n%!" label ((after.user_cpu_ms +. after.system_cpu_ms) -. (before.user_cpu_ms +. before.system_cpu_ms));
  Printf.printf "%s_rss_end_bytes\t%Ld\n%!" label after.rss_bytes;
  Printf.printf "%s_io_logical_read_bytes\t%Ld\n%!" label (Int64.sub after.logical_read_bytes before.logical_read_bytes);
  Printf.printf "%s_io_logical_write_bytes\t%Ld\n%!" label (Int64.sub after.logical_write_bytes before.logical_write_bytes);
  Printf.printf "%s_io_storage_read_bytes\t%Ld\n%!" label (Int64.sub after.storage_read_bytes before.storage_read_bytes);
  Printf.printf "%s_io_storage_write_bytes\t%Ld\n%!" label (Int64.sub after.storage_write_bytes before.storage_write_bytes)

let time_with_usage f =
  Gc.compact ();
  let usage_before = process_usage () in
  let start = Unix.gettimeofday () in
  let result = f () in
  let elapsed = (Unix.gettimeofday () -. start) *. 1000.0 in
  result, elapsed, usage_before, process_usage ()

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
  let total_usage_before = process_usage () in
  Printf.printf "entities\t%d\n%!" entity_count;
  Printf.printf "facts\t%d\n%!" (entity_count * 5);
  let initial_datoms = datoms_for entity_count in
  let db, build_ms, build_usage_before, build_usage_after = time_with_usage (fun () -> init_db ~schema initial_datoms) in
  print_usage_delta "memory_build" build_usage_before build_usage_after;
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
  let db_after_txs, incremental_tx_ms, tx_usage_before, tx_usage_after =
    time_with_usage (fun () ->
      let db = ref db in
      for tx = 0 to tx_count - 1 do
        db := db_with (transaction_ops tx) !db
      done;
      !db)
  in
  print_usage_delta "incremental_tx" tx_usage_before tx_usage_after;
  Printf.printf "incremental_tx_ms\t%.3f\n%!" incremental_tx_ms;
  Printf.printf "tx_count\t%d\n%!" tx_count;
  ignore db_after_txs;
  with_sqlite_db "snapshot" (fun path ->
    let storage = Sqlite_storage.storage path in
    let stored, snapshot_write_ms, snapshot_usage_before, snapshot_usage_after =
      time_with_usage (fun () -> store ~storage db)
    in
    print_usage_delta "snapshot_write" snapshot_usage_before snapshot_usage_after;
    ignore stored;
    let snapshot_bytes = file_size path in
    let restored, restore_ms, restore_usage_before, restore_usage_after =
      time_with_usage (fun () -> restore (Sqlite_storage.storage path))
    in
    print_usage_delta "snapshot_restore" restore_usage_before restore_usage_after;
    let restored_count, restore_scan_ms, restore_scan_usage_before, restore_scan_usage_after =
      time_with_usage (fun () ->
        match restored with
        | Some restored -> seq_length (datoms restored Eavt ())
        | None -> -1)
    in
    print_usage_delta "snapshot_restore_scan" restore_scan_usage_before restore_scan_usage_after;
    if restored_count <> entity_count * 5 then
      failwith "snapshot restore returned unexpected datom count";
    Printf.printf "snapshot_write_ms\t%.3f\n%!" snapshot_write_ms;
    Printf.printf "snapshot_bytes\t%d\n%!" snapshot_bytes;
    Printf.printf "snapshot_restore_ms\t%.3f\n%!" restore_ms;
    Printf.printf "snapshot_restore_scan_ms\t%.3f\n%!" restore_scan_ms);
  with_sqlite_db "conn" (fun path ->
    let storage = Sqlite_storage.storage path in
    let conn = conn_from_db (init_db ~schema ~storage initial_datoms) in
    let _, conn_tx_ms, conn_usage_before, conn_usage_after =
      time_with_usage (fun () ->
        for tx = 0 to 199 do
          ignore (transact_conn conn (transaction_ops tx))
        done)
    in
    print_usage_delta "conn_200tx" conn_usage_before conn_usage_after;
    Printf.printf "conn_200tx_ms\t%.3f\n%!" conn_tx_ms;
    Printf.printf "conn_file_bytes\t%d\n%!" (file_size path));
  with_sqlite_db "notail" (fun path ->
    let storage = Sqlite_storage.storage path in
    let initial_db = store ~storage (init_db ~schema ~storage initial_datoms) in
    let _, notail_tx_ms, notail_usage_before, notail_usage_after =
      time_with_usage (fun () ->
        let db = ref initial_db in
        for tx = 0 to 199 do
          let report = with_tx !db (transaction_ops tx) in
          db := store ~storage report.db_after
        done)
    in
    print_usage_delta "notail_200tx" notail_usage_before notail_usage_after;
    Printf.printf "notail_200tx_ms	%.3f
%!" notail_tx_ms;
    Printf.printf "notail_file_bytes	%d
%!" (file_size path));
  print_usage_delta "total" total_usage_before (process_usage ())


let () = run ()
