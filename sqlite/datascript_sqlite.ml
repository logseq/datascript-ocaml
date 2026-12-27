module Ds = Datascript

type session =
  { path : string
  ; mutable closed : bool
  ; backend : Ds.storage Lazy.t
  }

external sqlite_open : string -> unit = "datascript_sqlite_open"
external sqlite_close : string -> unit = "datascript_sqlite_close"
external sqlite_head : string -> string option * string option = "datascript_sqlite_head"
external sqlite_store_checked : string -> (string * string) list -> (string option * string option) option -> unit
  = "datascript_sqlite_store"
external sqlite_restore : string -> string -> string option = "datascript_sqlite_restore"
external sqlite_list_addresses : string -> string list = "datascript_sqlite_list_addresses"
external sqlite_delete : string -> string list -> unit = "datascript_sqlite_delete"

let sqlite_store path entries = sqlite_store_checked path entries None

let ensure_open session =
  if session.closed then invalid_arg "SQLite session is closed"

let close session =
  if not session.closed then (
    sqlite_close session.path;
    session.closed <- true)

let encode_entries entries =
  List.map (fun (address, payload) -> address, Datascript_sqlite_codec.encode payload) entries

let make_storage session : Ds.storage =
  let storage : Ds.storage =
    { storage_store =
        (fun entries ->
          ensure_open session;
          sqlite_store session.path (encode_entries entries))
    ; storage_restore =
        (fun address ->
          ensure_open session;
          sqlite_restore session.path address
          |> Option.map Datascript_sqlite_codec.decode)
    ; storage_list_addresses =
        (fun () ->
          ensure_open session;
          sqlite_list_addresses session.path)
    ; storage_delete =
        (fun addresses ->
          ensure_open session;
          sqlite_delete session.path addresses)
    }
  in
  (* Compare raw rows, since re-encoding decoded Transit can lose
     distinctions such as an integral float. *)
  Ds.Storage.register_writer storage
    ~read:(fun () -> ensure_open session; sqlite_head session.path)
    ~decode:Datascript_sqlite_codec.decode
    ~commit:(fun expected entries ->
      ensure_open session;
      let rows = encode_entries entries in
      let next =
        List.fold_left (fun (root, tail) (address, payload) ->
          if address = Ds.Storage.root_address then Some payload, tail
          else if address = Ds.Storage.tail_address then root, Some payload
          else root, tail)
          (Option.value expected ~default:(None, None)) rows
      in
      sqlite_store_checked session.path rows expected;
      next);
  storage

let open_session path =
  sqlite_open path;
  (* Repeated access to one session must share a single GC identity. *)
  let rec session = { path; closed = false; backend = lazy (make_storage session) } in
  session

let storage session = Lazy.force session.backend
