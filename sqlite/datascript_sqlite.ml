module Ds = Datascript

type handle

external open_handle : string -> handle = "datascript_sqlite_open"
external initialize : handle -> unit = "datascript_sqlite_initialize"
external file_id : handle -> string -> string option = "datascript_sqlite_file_id"
external close_handle : handle -> unit = "datascript_sqlite_close"
external read_head : handle -> string option * string option = "datascript_sqlite_head"
external store_rows : handle -> (string * string) list -> (string option * string option) option -> unit
  = "datascript_sqlite_store"
external restore_row : handle -> string -> string option = "datascript_sqlite_restore"
external list_rows : handle -> string list = "datascript_sqlite_list_addresses"
external delete_rows : handle -> string list -> unit = "datascript_sqlite_delete"

(* Only callers of the low-level path API share cached connections. *)
let paths = Hashtbl.create 8
let path_lock = Mutex.create ()

let with_path path use =
  Mutex.protect path_lock (fun () ->
    let db =
      match Hashtbl.find_opt paths path with
      | Some db -> db
      | None ->
        let db = open_handle path in
        Hashtbl.add paths path db;
        db
    in
    use db)

let sqlite_open path = with_path path initialize

let sqlite_close path =
  Mutex.protect path_lock (fun () ->
    Option.iter close_handle (Hashtbl.find_opt paths path);
    Hashtbl.remove paths path)

let sqlite_head path = with_path path read_head
let sqlite_store_checked path entries expected =
  with_path path (fun db -> store_rows db entries expected)
let sqlite_store path entries = sqlite_store_checked path entries None
let sqlite_restore path address = with_path path (fun db -> restore_row db address)
let sqlite_list_addresses path = with_path path list_rows
let sqlite_delete path addresses =
  if addresses <> [] then with_path path (fun db -> delete_rows db addresses)

type session =
  { path : string
  ; db : handle
  ; lock : Mutex.t
  ; mutable closed : bool
  ; backend : Ds.storage Lazy.t
  }

let ensure_open session =
  if session.closed then invalid_arg "SQLite session is closed"

let close session =
  Mutex.protect session.lock (fun () ->
    if not session.closed then (
      if Lazy.is_val session.backend then
        Ds.Storage.set_gc_identity (Lazy.force session.backend) None;
      close_handle session.db;
      session.closed <- true))

let with_db session use =
  Mutex.protect session.lock (fun () ->
    ensure_open session;
    use session.db)

let encode_entries entries =
  List.map (fun (address, payload) -> address, Datascript_sqlite_codec.encode payload) entries

let make_storage session : Ds.storage =
  let storage : Ds.storage =
    { storage_store =
        (fun entries ->
          let rows = encode_entries entries in
          with_db session (fun db -> store_rows db rows None))
    ; storage_restore =
        (fun address ->
          with_db session (fun db -> restore_row db address)
          |> Option.map Datascript_sqlite_codec.decode)
    ; storage_list_addresses = (fun () -> with_db session list_rows)
    ; storage_delete = (fun addresses -> with_db session (fun db -> delete_rows db addresses))
    }
  in
  (* Compare raw rows, since re-encoding decoded Transit can lose
     distinctions such as an integral float. *)
  Ds.Storage.register_writer storage
    ~read:(fun () -> with_db session read_head)
    ~decode:Datascript_sqlite_codec.decode
    ~commit:(fun expected entries ->
      let rows = encode_entries entries in
      let next =
        List.fold_left (fun (root, tail) (address, payload) ->
          if address = Ds.Storage.root_address then Some payload, tail
          else if address = Ds.Storage.tail_address then root, Some payload
          else root, tail)
          (Option.value expected ~default:(None, None)) rows
      in
      with_db session (fun db -> store_rows db rows expected);
      next);
  storage

let open_session path =
  let db = open_handle path in
  let identity =
    try
      let id = file_id db path in
      initialize db;
      id
    with exn -> close_handle db; raise exn
  in
  let lock = Mutex.create () in
  let rec session =
    { path; db; lock; closed = false
    ; backend = lazy (
        let storage = make_storage session in
        if not session.closed then Ds.Storage.set_gc_identity storage identity;
        storage)
    }
  in
  session

let storage session = Mutex.protect session.lock (fun () -> Lazy.force session.backend)
