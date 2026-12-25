open Datascript_types

type tail_context =
  { apply_group : db -> datom list -> db
  }

type restore_context =
  { next_db_uid : unit -> int
  ; db_with_tail : db -> datom list list -> db
  }

let root_address = "0"
let tail_address = "1"

let max_storage_addr = ref 1_000_000

let next_storage_address () =
  incr max_storage_addr;
  string_of_int !max_storage_addr

let note_storage_root root =
  max_storage_addr := max !max_storage_addr root.storage_max_addr

let memory_storage () =
  let disk = ref [] in
  let store entries =
    disk :=
      List.fold_left
        (fun disk (address, payload) -> (address, payload) :: List.remove_assoc address disk)
        !disk
        entries
  in
  let restore address = List.assoc_opt address !disk in
  let list_addresses () =
    !disk
    |> List.map fst
    |> List.sort_uniq compare
  in
  let delete addresses =
    disk := List.filter (fun (address, _) -> not (List.mem address addresses)) !disk
  in
  { storage_store = store
  ; storage_restore = restore
  ; storage_list_addresses = list_addresses
  ; storage_delete = delete
  }

let file_storage = Platform.file_storage

let normalize_stored_datom_with attr_by_name datom =
  let schema_attr = attr_by_name datom.a in
  match schema_attr, datom.v with
  | Some { value_type = Some RefType; _ }, Int64 entity_id ->
    (match Util.int64_to_int entity_id with
     | Some entity_id -> { datom with v = Ref entity_id }
     | None -> datom)
  | Some { value_type = Some InstantType; _ }, Int64 millis ->
    (* older databases stored plain ints under instant attrs as Instant *)
    { datom with v = Instant millis }
  | Some { value_type = Some InstantType; _ }, Instant _ -> datom
  | Some { value_type = Some NumberType; _ }, Int64 value ->
    (* transit-json writes integral floats as bare JSON numbers and its
       reader normalizes them back to integers, so the Float tag of an
       integral float is lost on the wire. Upstream cljs has a single
       number type (a double), so the canonical representation of a
       number-typed value is Float; rebuild it when the round trip is
       exact. Genuinely large ints that float64 cannot represent exactly
       keep their Int64 tag - converting them would corrupt the value
       itself, not just the tag. *)
    let float = Int64.to_float value in
    if Float.abs float < 9.223372036854775808e18 && Int64.equal (Int64.of_float float) value then
      { datom with v = Float float }
    else
      datom
  | Some { value_type = Some TupleType; _ }, Vector values ->
    { datom with v = Tuple (List.map (fun value -> Some value) values) }
  | Some { value_type = Some TupleType; _ }, List values ->
    { datom with v = Tuple (List.map (fun value -> Some value) values) }
  | _ -> datom

let normalize_stored_datom schema =
  normalize_stored_datom_with (Schema.schema_attr_by_name schema)

(* datoms in one block share few attrs; memoize the schema lookup per batch *)
let memoized_attr_by_name schema =
  let memo = Hashtbl.create 16 in
  fun attr ->
    match Hashtbl.find_opt memo attr with
    | Some cached -> cached
    | None ->
        let found = Schema.schema_attr_by_name schema attr in
        Hashtbl.add memo attr found;
        found

let normalize_stored_datoms schema =
  List.map (normalize_stored_datom_with (memoized_attr_by_name schema))

let normalize_stored_tail schema =
  List.map (normalize_stored_datoms schema)

let normalize_value_with attr_by_name attr value =
  (normalize_stored_datom_with attr_by_name { e = 0; a = attr; v = value; tx = 0; added = true }).v

let normalize_ev_block attr_by_name attr block =
  let normalize = normalize_value_with attr_by_name attr in
  { block with cev_values = Array.map normalize block.cev_values }

let normalize_av_block attr_by_name attr block =
  let normalize = normalize_value_with attr_by_name attr in
  { block with cav_values = Array.map normalize block.cav_values }

(* cljs store-impl! buffers every node write in *store-buffer* and commits a
   single -store batch per tx. Columnar block writes use the same batching
   discipline: block payloads accumulate until the root/tail batch arrives. *)
let batch_node_writes (storage : storage) : storage =
  let pending = ref [] in
  let is_block = function
    | Storage_ev_block _ | Storage_av_block _ -> true
    | Storage_root _ | Storage_tail _ -> false
  in
  { storage with
      storage_store =
        (fun entries ->
          let blocks, rest = List.partition (fun (_, payload) -> is_block payload) entries in
          pending := List.rev_append blocks !pending;
          match rest with
          | [] -> ()
          | _ ->
              let batch = List.rev !pending @ rest in
              pending := [];
              storage.storage_store batch)
  ; storage_restore =
      (fun address ->
        match
          List.find_map
            (fun (addr, payload) ->
              if String.equal addr address then Some payload else None)
            !pending
        with
        | Some payload -> Some payload
        | None -> storage.storage_restore address)
  ; storage_delete =
      (fun addresses ->
        pending :=
          List.filter
            (fun (addr, _) -> not (List.mem addr addresses))
            !pending;
        storage.storage_delete addresses)
  }

let schema_idents db =
  Columnar_store.scan_prefix ~a:"db/ident" db.aevt_index
  |> Seq.filter_map (fun d -> match d.v with Keyword ident -> Some (d.e, ident) | _ -> None)
  |> List.of_seq

let store_table pending_entries table =
  let store_ev block =
    match block.cev_storage_address with
    | Some address -> address, block
    | None ->
      let address = next_storage_address () in
      let block = { block with cev_storage_address = Some address } in
      pending_entries := (address, Storage_ev_block block) :: !pending_entries;
      address, block
  in
  let store_av block =
    match block.cav_storage_address with
    | Some address -> address, block
    | None ->
      let address = next_storage_address () in
      let block = { block with cav_storage_address = Some address } in
      pending_entries := (address, Storage_av_block block) :: !pending_entries;
      address, block
  in
  let ev_pairs = Array.map store_ev table.ct_ev_blocks in
  let av_pairs = Option.map (Array.map store_av) table.ct_av_blocks in
  let updated =
    { table with
      ct_ev_blocks = Array.map snd ev_pairs
    ; ct_av_blocks = Option.map (Array.map snd) av_pairs
    }
  in
  { storage_table_attr = table.ct_attr
  ; storage_table_rows = table.ct_rows
  ; storage_table_ev_blocks = Array.map fst ev_pairs
  ; storage_table_ev_rows = Array.map (fun block -> block.cev_rows) table.ct_ev_blocks
  ; storage_table_av_blocks = Option.map (Array.map fst) av_pairs
  ; storage_table_av_rows = Option.map (Array.map (fun block -> block.cav_rows)) table.ct_av_blocks
  }, updated

let root_of_columnar_store db table_storage =
  { storage_schema = db.schema
  ; storage_schema_idents = schema_idents db
  ; storage_max_eid = db.max_eid
  ; storage_max_tx = db.max_tx
  ; storage_duplicate_datoms = db.duplicate_datoms
  ; storage_max_addr = !max_storage_addr
  ; storage_block_size = db.eavt_index.ci_store.cs_block_size
  ; storage_columnar_tables = table_storage
  }

let store_to_storage db storage =
  let pending_entries = ref [] in
  let stored_tables =
    List.map (fun (_, table) -> store_table pending_entries table) db.eavt_index.ci_store.cs_tables
  in
  let table_storage = List.map fst stored_tables in
  let updated_tables =
    List.map2 (fun (attr, _) (_, table) -> attr, table) db.eavt_index.ci_store.cs_tables stored_tables
  in
  let root = root_of_columnar_store db table_storage in
  storage.storage_store
    (List.rev !pending_entries
     @ [ root_address, Storage_root root
       ; tail_address, Storage_tail []
       ]);
  let updated_store = { db.eavt_index.ci_store with cs_tables = updated_tables } in
  { db with
    eavt_index = Columnar_store.view updated_store Eavt
  ; aevt_index = Columnar_store.view updated_store Aevt
  ; avet_index = Columnar_store.view updated_store Avet
  ; eavt_entity_memo = Hashtbl.create 0
  ; avet_scan_memo = Hashtbl.create 0
  }

let store ?storage db =
  (* The bound storage_ref always wins: it carries the batch buffer the
     columnar block writes use. cljs throws when asked to store a db to a
     different IStorage than it was created with; preferring the bound one
     keeps that single-storage invariant. *)
  let storage =
    match db.storage_ref, storage with
    | Some bound, _ -> bound
    | None, Some storage -> batch_node_writes storage
    | None, None -> invalid_arg "db has no attached storage"
  in
  { (store_to_storage db storage) with storage_ref = Some storage }

let store_tail storage tail =
  storage.storage_store [ tail_address, Storage_tail tail ]

(* Keep upstream's tail-compaction cadence.  Columnar block size is a storage
   layout parameter, not a transaction-log batching policy. *)
let tail_compaction_threshold (_db : db) = 32

let tail_datom_count tail =
  List.fold_left (fun count group -> count + List.length group) 0 tail

let restore_ev_block storage attr_by_name attr rows address =
  Columnar_store.lazy_ev_block rows address (fun () ->
    match storage.storage_restore address with
    | Some (Storage_ev_block block) ->
      { (normalize_ev_block attr_by_name attr block) with cev_storage_address = Some address }
    | Some _ -> invalid_arg ("columnar EV block address contains another payload: " ^ address)
    | None -> invalid_arg ("columnar EV block is missing: " ^ address))

let restore_av_block storage attr_by_name attr rows address =
  Columnar_store.lazy_av_block rows address (fun () ->
    match storage.storage_restore address with
    | Some (Storage_av_block block) ->
      { (normalize_av_block attr_by_name attr block) with cav_storage_address = Some address }
    | Some _ -> invalid_arg ("columnar AV block address contains another payload: " ^ address)
    | None -> invalid_arg ("columnar AV block is missing: " ^ address))

let lazy_blocks label addresses rows restore =
  if Array.length addresses <> Array.length rows then
    invalid_arg ("columnar table " ^ label ^ " block/row metadata length mismatch");
  Array.init (Array.length addresses) (fun index -> restore rows.(index) addresses.(index))

let restore_table storage attr_by_name table_meta =
  let attr = table_meta.storage_table_attr in
  let ev_blocks =
    lazy_blocks
      "EV"
      table_meta.storage_table_ev_blocks
      table_meta.storage_table_ev_rows
      (restore_ev_block storage attr_by_name attr)
  in
  let av_blocks =
    match table_meta.storage_table_av_blocks, table_meta.storage_table_av_rows with
    | Some addresses, Some rows ->
      Some (lazy_blocks "AV" addresses rows (restore_av_block storage attr_by_name attr))
    | None, None -> None
    | _ -> invalid_arg "columnar table AV block/row metadata mismatch"
  in
  { ct_attr = attr
  ; ct_ev_blocks = ev_blocks
  ; ct_ev_starts = Columnar_store.ev_starts ev_blocks
  ; ct_av_blocks = av_blocks
  ; ct_av_starts = Option.map Columnar_store.av_starts av_blocks
  ; ct_rows = table_meta.storage_table_rows
  }

let restore_columnar_store schema root storage =
  let attr_by_name = memoized_attr_by_name schema in
  let tables =
    List.map
      (fun table_meta ->
        let table = restore_table storage attr_by_name table_meta in
        table.ct_attr, table)
      root.storage_columnar_tables
  in
  { cs_tables = tables
  ; cs_rows = List.fold_left (fun count (_, table) -> count + table.ct_rows) 0 tables
  ; cs_block_size = root.storage_block_size
  }

let restore_root_snapshot storage =
  let storage = batch_node_writes storage in
  match storage.storage_restore root_address with
  | Some (Storage_root root) ->
    note_storage_root root;
    let schema = Schema.validate_schema root.storage_schema in
    let store = restore_columnar_store schema root storage in
    let datoms =
      Columnar_store.to_list (Columnar_store.view store Eavt)
      @ normalize_stored_datoms schema root.storage_duplicate_datoms
      |> List.sort (Util.compare_datom Eavt)
    in
    Some
      { serializable_schema = root.storage_schema
      ; serializable_datoms = datoms
      ; serializable_max_eid = root.storage_max_eid
      ; serializable_max_tx = root.storage_max_tx
      }
  | Some (Storage_tail _) -> invalid_arg "storage root does not contain a db"
  | Some (Storage_ev_block _) | Some (Storage_av_block _) ->
    invalid_arg "storage root does not contain root metadata"
  | None -> None

let restore_tail_groups storage =
  match storage.storage_restore tail_address with
  | Some (Storage_tail tail) -> tail
  | Some (Storage_root _) | Some (Storage_ev_block _) | Some (Storage_av_block _) ->
    invalid_arg "storage tail does not contain datom groups"
  | None -> []

let db_with_tail context db tail =
  List.fold_left
    (fun db group ->
      match group with
      | [] -> db
      | first :: _ ->
        let group_tx = first.tx in
        let db_before_group = { db with max_tx = group_tx - 1 } in
        let db_after_group =
          match context.apply_group db_before_group group with
          | db -> db
          | exception Invalid_argument _ -> db_before_group
        in
        { db_after_group with max_tx = group_tx })
    db
    tail

let duplicate_eavt_by_entity duplicate_datoms =
  let table = Hashtbl.create 1024 in
  List.iter
    (fun datom ->
      let existing = Option.value (Hashtbl.find_opt table datom.e) ~default:[] in
      Hashtbl.replace table datom.e (datom :: existing))
    duplicate_datoms;
  Hashtbl.iter (fun entity_id datoms -> Hashtbl.replace table entity_id (List.rev datoms)) table;
  table

let duplicate_datoms_by_attr duplicate_datoms =
  let table = Hashtbl.create 1024 in
  List.iter
    (fun datom ->
      let existing = Option.value (Hashtbl.find_opt table datom.a) ~default:[] in
      Hashtbl.replace table datom.a (datom :: existing))
    duplicate_datoms;
  Hashtbl.iter (fun attr datoms -> Hashtbl.replace table attr (List.rev datoms)) table;
  table

let restore context storage =
  let storage = batch_node_writes storage in
  match storage.storage_restore root_address with
  | None -> None
  | Some (Storage_root root) ->
    note_storage_root root;
    let schema = Schema.validate_schema root.storage_schema in
    let columnar_store = restore_columnar_store schema root storage in
    let duplicate_datoms = normalize_stored_datoms schema root.storage_duplicate_datoms in
    let duplicate_aevt_datoms = List.sort (Util.compare_datom Aevt) duplicate_datoms in
    let duplicate_avet_datoms =
      duplicate_datoms
      |> List.filter (fun datom -> Schema.schema_attr_is_avet_accessible schema datom.a)
      |> List.sort (Util.compare_datom Avet)
    in
    let db =
      { db_uid = context.next_db_uid ()
      ; schema
      ; eavt_index = Columnar_store.view columnar_store Eavt
      ; aevt_index = Columnar_store.view columnar_store Aevt
      ; avet_index = Columnar_store.view columnar_store Avet
      ; aevt_by_attr = Hashtbl.create 0
      ; avet_by_attr = Hashtbl.create 0
      ; eavt_entity_memo = Hashtbl.create 0
      ; avet_scan_memo = Hashtbl.create 0
      ; duplicate_datoms
      ; duplicate_aevt_datoms
      ; duplicate_avet_datoms
      ; duplicate_eavt_by_entity = duplicate_eavt_by_entity duplicate_datoms
      ; duplicate_aevt_by_attr = duplicate_datoms_by_attr duplicate_aevt_datoms
      ; duplicate_avet_by_attr = duplicate_datoms_by_attr duplicate_avet_datoms
      ; max_eid = root.storage_max_eid
      ; max_datom_e = root.storage_max_eid
      ; max_tx = root.storage_max_tx
      ; filter_pred = None
      ; storage_ref = Some storage
      ; tx_fns = []
      }
    in
    Some (context.db_with_tail db (normalize_stored_tail schema (restore_tail_groups storage)))
  | Some (Storage_tail _) -> invalid_arg "storage root does not contain root metadata"
  | Some (Storage_ev_block _) | Some (Storage_av_block _) ->
    invalid_arg "storage root does not contain root metadata"

let storage_addresses storage = storage.storage_list_addresses ()

let storage (db : db) = db.storage_ref

let storage_root_addresses storage =
  match storage.storage_restore root_address with
  | Some (Storage_root root) ->
    [ root_address; tail_address ]
    @ List.concat_map
        (fun table ->
          Array.to_list table.storage_table_ev_blocks
          @ (Option.value ~default:[||] table.storage_table_av_blocks |> Array.to_list))
        root.storage_columnar_tables
  | Some (Storage_tail _) | Some (Storage_ev_block _) | Some (Storage_av_block _) | None ->
    []

let addresses dbs =
  dbs
  |> List.concat_map (fun db ->
    match db.storage_ref with
    | None -> []
    | Some storage -> storage_root_addresses storage)
  |> List.sort_uniq compare

let settings (db : db) =
  [ "branching-factor", Int64 (Int64.of_int db.eavt_index.ci_store.cs_block_size)
  ; "storage", Bool (Option.is_some db.storage_ref)
  ]

let collect_garbage storage =
  let live = Hashtbl.create 257 in
  List.iter (fun address -> Hashtbl.replace live address ()) (storage_root_addresses storage);
  storage.storage_list_addresses ()
  |> List.filter (fun address -> not (Hashtbl.mem live address))
  |> storage.storage_delete
