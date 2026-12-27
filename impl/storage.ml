open Datascript_types

module PSet = Persistent_sorted_set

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

(* A connection retains the root and tail as the backend actually wrote
   them. Only a successful publication advances either part of the base. *)
let make_writer storage ~read ~decode ~commit () =
  let expected = ref None in
  let storage_restore address =
    if address <> root_address && address <> tail_address then storage.storage_restore address
    else begin
      if !expected = None then expected := Some (read ());
      let root, tail = Option.get !expected in
      Option.map decode (if address = root_address then root else tail)
    end
  in
  let storage_store entries =
    expected := Some (commit !expected entries)
  in
  { storage with storage_restore; storage_store }

let register_writer storage ~read ~decode ~commit =
  Platform.register_writer storage (make_writer storage ~read ~decode ~commit)

(* store and store_tail serialize this check with other local writers. *)
let local_writer ?(project = Fun.id) storage =
  let read () = storage.storage_restore root_address, storage.storage_restore tail_address in
  let commit expected entries =
    (match expected with
     | Some head when compare head (read ()) <> 0 -> invalid_arg "stale storage snapshot"
     | _ -> ());
    (* Compute the next witness before writing. A read after a durable
       write could fail or observe another writer's replacement. *)
    let next =
      List.fold_left (fun (root, tail) (address, payload) ->
        if address = root_address then Some (project payload), tail
        else if address = tail_address then root, Some (project payload)
        else root, tail)
        (Option.value expected ~default:(None, None)) entries
    in
    storage.storage_store entries;
    next
  in
  make_writer storage ~read ~decode:Fun.id ~commit

let register_projection storage project =
  Platform.register_writer storage (local_writer ~project storage)

(* A db exposes the same batched storage used by its indexes. Only a
   connection publication may advance its private writer, never an
   explicit store through that handle or a second connection using it. *)
type writer = unit ref
type publication = Preparing of writer | Committing
let current_writer, set_writer = Platform.thread_local ()

let with_publication scope use =
  let previous = current_writer () in
  set_writer (Some scope);
  (* Fun.protect relies on backtrace primitives unavailable in Melange. *)
  match use () with
  | result -> set_writer previous; result
  | exception exn -> set_writer previous; raise exn

(* Raw tail delegation may reuse the lock. A nested transaction would
   validate against the outer writer's old base and then be overwritten. *)
let check_writer writer =
  if Option.is_some writer && Option.is_some (current_writer ()) then
    invalid_arg "reentrant storage write"

let publishing writer use =
  check_writer writer;
  match writer with
  | None -> use ()
  | Some key -> with_publication (Preparing key) use

let with_writer ?(restore = false) storage use =
  let make = Option.value (Platform.new_writer storage) ~default:(local_writer storage) in
  let writer = make () in
  let key = ref () in
  let binding = ref true in
  let storage_restore address =
    (if !binding then writer else storage).storage_restore address
  in
  let storage_store rows =
    match current_writer () with
    | Some (Preparing active) when active == key ->
      with_publication Committing (fun () -> writer.storage_store rows)
    | _ -> storage.storage_store rows
  in
  let bound = { storage with storage_restore; storage_store } in
  Platform.register_writer bound make;
  match publishing (if restore then None else Some key) (fun () -> use key bound) with
  | result -> binding := false; result
  | exception exn -> binding := false; raise exn

let buffered_node_storage pending_entries =
  { PSet.store_node =
      (fun ?address:_ node ->
        (* Addresses are append-only: never write a changed node back to its
           previous address, because older db snapshots keep deferred refs to
           that address and would silently observe the new content
           (a tx-report's db_before then appears to already contain the tx's
           own datoms). Obsolete addresses are reclaimed by collect_garbage. *)
        let address = next_storage_address () in
        pending_entries := (address, Storage_node node) :: !pending_entries;
        address)
  ; restore_node = (fun _address -> None)
  ; accessed = (fun _address -> ())
  }

let normalize_stored_datom_with value_type datom =
  match value_type, datom.v with
  | Some RefType, Int64 entity_id ->
    (match Util.int64_to_int entity_id with
     | Some entity_id -> { datom with v = Ref entity_id }
     | None -> datom)
  | Some InstantType, Int64 millis ->
    (* older databases stored plain ints under instant attrs as Instant *)
    { datom with v = Instant millis }
  | Some InstantType, Instant _ -> datom
  | Some NumberType, Int64 value ->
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
  | Some TupleType, Vector values ->
    { datom with v = Tuple (List.map (fun value -> Some value) values) }
  | Some TupleType, List values ->
    { datom with v = Tuple (List.map (fun value -> Some value) values) }
  | _ -> datom

let normalize_stored_datom schema datom =
  let value_type =
    match Schema.schema_attr_by_name schema datom.a with
    | Some schema_attr -> schema_attr.value_type
    | None -> None
  in
  normalize_stored_datom_with value_type datom

(* Schema assoc lists are immutable. Keep one consistent schema/table pair
   so readers either use the complete old table or the complete new table;
   rebuilding per storage node would allocate a hash bucket for every attr
   in every decoded node. *)
let attr_by_name_cache = ref ([], Hashtbl.create 0)

let memoized_value_type_by_name schema =
  let cached_schema, cached_tbl = !attr_by_name_cache in
  let tbl =
    if schema == cached_schema then cached_tbl
    else begin
      let tbl = Hashtbl.create (List.length schema) in
      List.iter
        (fun (attr, schema_attr) ->
          if not (Hashtbl.mem tbl attr) then Hashtbl.add tbl attr schema_attr.value_type)
        schema;
      attr_by_name_cache := (schema, tbl);
      tbl
    end
  in
  (* Missing attributes are normal in a partial schema. Avoid a JavaScript
     exception on every miss while keeping native hits allocation-free. *)
  match Sys.backend_type with
  | Native | Bytecode -> (fun attr -> try Hashtbl.find tbl attr with Not_found -> None)
  | Other _ -> (fun attr -> Option.join (Hashtbl.find_opt tbl attr))

let normalize_stored_datoms schema =
  let value_type_by_name = memoized_value_type_by_name schema in
  List.map (fun datom -> normalize_stored_datom_with (value_type_by_name datom.a) datom)

let normalize_stored_node schema =
  let value_type_by_name = memoized_value_type_by_name schema in
  let normalize datom = normalize_stored_datom_with (value_type_by_name datom.a) datom in
  function
  | PSet.Leaf datoms -> PSet.Leaf (Array.map normalize datoms)
  | PSet.Branch (keys, child_addresses) ->
    PSet.Branch (Array.map normalize keys, child_addresses)

let normalize_stored_tail schema =
  List.map (normalize_stored_datoms schema)

let index_roots root = [ root.storage_eavt; root.storage_aevt; root.storage_avet ]

(* Keep only weak readers here. Prune even if an application never calls
   collect_garbage, without scanning the registry on every flush. *)
let snapshots = ref []
let until_prune = ref 256

let visit_snapshots visit =
  snapshots :=
    List.filter (fun read ->
      match read () with
      | None -> false
      | Some snapshot -> visit snapshot; true)
      !snapshots;
  until_prune := max 256 (List.length !snapshots)

let remember_snapshot storage root =
  if !until_prune = 0 then visit_snapshots ignore;
  decr until_prune;
  let snapshot = { snapshot_storage = storage; snapshot_roots = index_roots root } in
  snapshots := Platform.weak_snapshot snapshot :: !snapshots;
  snapshot

let restoring_node_storage ~schema snapshot =
  { PSet.store_node =
      (fun ?address:_ node ->
        (* See buffered_node_storage: writes must be append-only so older
           snapshots' deferred refs to the previous address keep resolving to
           the content they were created with. *)
        let address = next_storage_address () in
        snapshot.snapshot_storage.storage_store [ address, Storage_node node ];
        address)
  ; restore_node =
      (fun address ->
        match snapshot.snapshot_storage.storage_restore address with
        | Some (Storage_node node) -> Some (normalize_stored_node schema node)
        | Some _ -> invalid_arg ("storage node address does not contain a node: " ^ address)
        | None -> None)
  ; accessed = (fun _address -> ())
  }

(* cljs datascript's storage root carries :eavt-metadata/:aevt-metadata/
   :avet-metadata ({:count n :shift n}) so that restore-by can rebuild a
   lazy BTSet without reading nodes. shift is the index tree's depth in
   branch levels: a root leaf is 0, a root branch over leaves is 1. *)
let index_metadata pending_entries storage index_set root_address =
  let rec depth address =
    let node =
      match
        List.find_map
          (fun (addr, payload) ->
             match payload with
             | Storage_node node when String.equal addr address -> Some node
             | _ -> None)
          pending_entries
      with
      | Some node -> Some node
      | None ->
          (match storage.storage_restore address with
           | Some (Storage_node node) -> Some node
           | _ -> None)
    in
    match node with
    (* the tree is balanced, so every root-to-leaf path has the same depth:
       descending a single path is enough *)
    | Some (PSet.Branch (_, child_addresses)) when Array.length child_addresses > 0 ->
        1 + depth child_addresses.(0)
    | _ -> 0
  in
  { storage_index_count = PSet.count index_set
  ; storage_index_shift = depth root_address
  }

let root_of_stored_indexes db ~eavt_metadata ~aevt_metadata ~avet_metadata eavt_address aevt_address
    avet_address =
  let settings = PSet.settings db.eavt_index in
  let schema_idents =
    (* eid -> :db/ident pairs, matching cljs's schema map entries *)
    let first_ident = { e = 0; a = "db/ident"; v = Nil; tx = 0; added = true } in
    db.aevt_index
    |> PSet.slice_seq ~from_:first_ident
    |> PSet.to_seq
    |> Seq.take_while (fun d -> String.equal d.a "db/ident")
    |> Seq.filter_map (fun d -> match d.v with Keyword ident -> Some (d.e, ident) | _ -> None)
    |> List.of_seq
  in
  { storage_schema = db.schema
  ; storage_schema_idents = schema_idents
  ; storage_max_eid = db.max_eid
  ; storage_max_tx = db.max_tx
  ; storage_eavt = eavt_address
  ; storage_aevt = aevt_address
  ; storage_avet = avet_address
  ; storage_eavt_metadata = Some eavt_metadata
  ; storage_aevt_metadata = Some aevt_metadata
  ; storage_avet_metadata = Some avet_metadata
  ; storage_duplicate_datoms = db.duplicate_datoms
  ; storage_max_addr = !max_storage_addr
  ; storage_branching_factor = settings.branching_factor
  (* ref-type is an in-memory node-cache policy, recorded honestly: the
     strong cache is bounded by LRU eviction on every platform, so a JS
     restore of a native-written database can safely honor it. *)
  ; storage_ref_type = settings.ref_type
  }

let stored_settings_of_root root =
  { PSet.branching_factor = root.storage_branching_factor
  ; ref_type = root.storage_ref_type
  }

(* Upstream caches restored index nodes behind js/WeakRef, which survives
   V8 minor GCs; the OCaml GC clears weak slots on every major collection,
   so hot slices keep paying a sqlite reload + transit decode on native.
   Strong refs reproduce the effective upstream cache lifetime there. The
   stored metadata is untouched — this only affects the in-memory cache. *)
let settings_of_root root =
  if Platform.strong_index_node_cache then
    { (stored_settings_of_root root) with PSet.ref_type = PSet.Strong }
  else
    stored_settings_of_root root

let storage_backed_index node_storage index index_set =
  let cmp = Util.compare_datom index in
  let settings = PSet.settings index_set in
  let items = index_set |> PSet.to_list |> Array.of_list in
  PSet.of_sorted_array_by ~settings ~storage:node_storage ~cmp items

let store_index node_storage index index_set =
  match PSet.store index_set with
  | address, _ -> address
  | exception Invalid_argument message when String.equal message "store requires a storage-backed set" ->
    fst (PSet.store (storage_backed_index node_storage index index_set))

(* cljs store-impl! buffers every node write in *store-buffer* and commits a
   single -store batch per tx. The index node storages above used to call
   storage_store once per stored node — Graph_store maps each call to one
   sqlite transaction, so a ~300B node row paid a full commit (~4KB+ WAL)
   instead of ~300B inside a batch.

   Wrap the backend storage so node-only batches accumulate in pending and
   flush together with the first batch carrying the root/tail — the markers
   store_to_storage/store_tail append at the end of every write batch. The
   wrapped record must be the one bound to the conn/db and to the index node
   storages, so all per-node writes within one conn lifetime share the same
   pending buffer; bind it at every entry point below (store, restore,
   restore_root_snapshot, create_conn via empty_db/init_db). Wrapping an
   already wrapped storage stays correct: the inner buffer still flushes on
   the outer flush call. *)
let batch_node_writes (storage : storage) : storage =
  let pending = ref [] in
  let batched = { storage with
      storage_store =
        (fun entries ->
          let nodes, rest =
            List.partition
              (fun (_, payload) -> match payload with Storage_node _ -> true | _ -> false)
              entries
          in
          pending := List.rev_append nodes !pending;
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
  } in
  Option.iter (Platform.register_writer batched) (Platform.new_writer storage);
  batched

let store_to_storage db storage =
  let pending_entries = ref [] in
  let node_storage = buffered_node_storage pending_entries in
  let eavt_address = store_index node_storage Eavt db.eavt_index in
  let aevt_address = store_index node_storage Aevt db.aevt_index in
  let avet_address = store_index node_storage Avet db.avet_index in
  let eavt_metadata = index_metadata !pending_entries storage db.eavt_index eavt_address in
  let aevt_metadata = index_metadata !pending_entries storage db.aevt_index aevt_address in
  let avet_metadata = index_metadata !pending_entries storage db.avet_index avet_address in
  let root =
    root_of_stored_indexes db ~eavt_metadata ~aevt_metadata ~avet_metadata eavt_address aevt_address
      avet_address
  in
  storage.storage_store
    (List.rev !pending_entries
     @ [ root_address, Storage_root root
       ; tail_address, Storage_tail []
       ]);
  (* store_node_tree can't write addresses back into immutable nodes, so
     reinstall each index as a lazy Deferred set over the freshly stored
     root — cljs achieves the same by flagging nodes stored in place.
     Rebuild via PSet.restore with the real (readable) node storage:
     the set PSet.store returns inherits whatever storage the input set
     carried, which for sets built by storage_backed_index is this call's
     throwaway buffered storage — adopting it would route later node
     writes into a dead buffer and lose them. *)
  let snapshot = remember_snapshot storage root in
  let adopt_node_storage = restoring_node_storage ~schema:db.schema snapshot in
  let adopt index address metadata =
    match
      PSet.restore ~cmp:(Util.compare_datom index) ~settings:(settings_of_root root)
        ~count:metadata.storage_index_count adopt_node_storage address
    with
    | Some index -> index
    | None -> invalid_arg "stored index failed to restore"
  in
  (* the adopted indexes are reconstituted through storage encoding, so
     scan memos taken from the pre-store indexes may not match what fresh
     scans return (e.g. number representation after transit roundtrip) —
     install fresh tables *)
  { db with
      storage_snapshot = Some snapshot
    ; eavt_index = adopt Eavt eavt_address eavt_metadata
    ; aevt_index = adopt Aevt aevt_address aevt_metadata
    ; avet_index = adopt Avet avet_address avet_metadata
    ; eavt_entity_memo = Hashtbl.create 0
    ; avet_scan_memo = Hashtbl.create 0
    }

let store ?storage db =
  (* The bound storage_ref always wins: it carries the batch buffer the
     index node storages write into. cljs throws when asked to store a db
     to a different IStorage than it was created with; preferring the
     bound one keeps that single-storage invariant. *)
  let storage =
    match db.storage_ref, storage with
    | Some bound, _ -> bound
    | None, Some storage -> batch_node_writes storage
    | None, None -> invalid_arg "db has no attached storage"
  in
  Platform.with_storage_lock (fun () ->
    { (store_to_storage db storage) with storage_ref = Some storage })

let store_tail storage tail =
  Platform.with_storage_lock (fun () -> storage.storage_store [ tail_address, Storage_tail tail ])

(* cljs store-after-transact! compacts the tail once its datom count
   exceeds (:branching-factor (set/settings (:eavt db))) — read the
   branching factor off the db's eavt index, never a constant. *)
let tail_compaction_threshold (db : db) =
  (PSet.settings db.eavt_index).branching_factor

let tail_datom_count tail =
  List.fold_left (fun count group -> count + List.length group) 0 tail

let read_root_snapshot storage =
  let storage = batch_node_writes storage in
  match storage.storage_restore root_address with
  | Some (Storage_root root) ->
    note_storage_root root;
    let schema = Schema.validate_schema root.storage_schema in
    let settings = settings_of_root root in
    let snapshot = remember_snapshot storage root in
    let node_storage = restoring_node_storage ~schema snapshot in
    (match PSet.restore ~cmp:(Util.compare_datom Eavt) ~settings node_storage root.storage_eavt with
     | Some eavt ->
       Some
         { serializable_schema = root.storage_schema
         ; serializable_datoms =
             PSet.to_list eavt @ normalize_stored_datoms schema root.storage_duplicate_datoms
             |> List.sort (Util.compare_datom Eavt)
         ; serializable_max_eid = root.storage_max_eid
         ; serializable_max_tx = root.storage_max_tx
         }
     | None -> invalid_arg ("storage root points at a missing index: " ^ root.storage_eavt))
  | Some (Storage_tail _) -> invalid_arg "storage root does not contain a db"
  | Some (Storage_node _) -> invalid_arg "storage root does not contain root metadata"
  | None -> None

let restore_root_snapshot storage =
  Platform.with_storage_lock (fun () -> read_root_snapshot storage)

let restore_tail_groups storage =
  match storage.storage_restore tail_address with
  | Some (Storage_tail tail) -> tail
  | Some (Storage_root _) | Some (Storage_node _) -> invalid_arg "storage tail does not contain datom groups"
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

let restore_db context storage =
  let storage = batch_node_writes storage in
  match storage.storage_restore root_address with
  | None -> None
  | Some (Storage_root root) ->
    note_storage_root root;
    let schema = Schema.validate_schema root.storage_schema in
    let settings = settings_of_root root in
    let snapshot = remember_snapshot storage root in
    let node_storage = restoring_node_storage ~schema snapshot in
    let restore_index index address metadata =
      let cmp = Util.compare_datom index in
      (* Counts and index addresses come from the same stored root
         snapshot. Seed before replaying its separate tail, whose edits
         update counts. Older roots without metadata retain PSS's lazy
         counting fallback. *)
      let count = Option.map (fun metadata -> metadata.storage_index_count) metadata in
      match PSet.restore ?count ~cmp ~settings node_storage address with
      | Some index -> index
      | None -> invalid_arg ("storage root points at a missing index: " ^ address)
    in
    let duplicate_datoms = normalize_stored_datoms schema root.storage_duplicate_datoms in
    let duplicate_eavt_by_entity =
      let table = Hashtbl.create 1024 in
      List.iter
        (fun datom ->
          let existing = Option.value (Hashtbl.find_opt table datom.e) ~default:[] in
          Hashtbl.replace table datom.e (datom :: existing))
        duplicate_datoms;
      Hashtbl.iter (fun entity_id datoms -> Hashtbl.replace table entity_id (List.rev datoms)) table;
      table
    in
    let duplicate_datoms_by_attr duplicate_datoms =
      let table = Hashtbl.create 1024 in
      List.iter
        (fun datom ->
          let existing = Option.value (Hashtbl.find_opt table datom.a) ~default:[] in
          Hashtbl.replace table datom.a (datom :: existing))
        duplicate_datoms;
      Hashtbl.iter (fun attr datoms -> Hashtbl.replace table attr (List.rev datoms)) table;
      table
    in
    let duplicate_aevt_datoms = List.sort (Util.compare_datom Aevt) duplicate_datoms in
    let duplicate_avet_datoms =
      duplicate_datoms
      |> List.filter (fun datom -> Schema.schema_attr_is_avet_accessible schema datom.a)
      |> List.sort (Util.compare_datom Avet)
    in
    let aevt_index = restore_index Aevt root.storage_aevt root.storage_aevt_metadata in
    let avet_index = restore_index Avet root.storage_avet root.storage_avet_metadata in
    let db =
      { db_uid = context.next_db_uid ()
      ; schema
      ; eavt_index = restore_index Eavt root.storage_eavt root.storage_eavt_metadata
      ; aevt_index
      ; avet_index
      ; aevt_by_attr = Hashtbl.create 0
      ; avet_by_attr = Hashtbl.create 0
      ; eavt_entity_memo = Hashtbl.create 0
  ; avet_scan_memo = Hashtbl.create 0
      ; duplicate_datoms
      ; duplicate_aevt_datoms
      ; duplicate_avet_datoms
      ; duplicate_eavt_by_entity
      ; duplicate_aevt_by_attr = duplicate_datoms_by_attr duplicate_aevt_datoms
      ; duplicate_avet_by_attr = duplicate_datoms_by_attr duplicate_avet_datoms
      ; max_eid = root.storage_max_eid
      ; max_datom_e = root.storage_max_eid
      ; max_tx = root.storage_max_tx
      ; filter_pred = None
      ; storage_ref = Some storage
      ; storage_snapshot = Some snapshot
      ; tx_fns = []
      }
    in
    Some (context.db_with_tail db (normalize_stored_tail schema (restore_tail_groups storage)))
  | Some (Storage_tail _) -> invalid_arg "storage root does not contain root metadata"
  | Some (Storage_node _) -> invalid_arg "storage root does not contain root metadata"

let restore context storage =
  Platform.with_storage_lock (fun () -> restore_db context storage)

let storage_addresses storage = storage.storage_list_addresses ()

let storage (db : db) = db.storage_ref

(* Several snapshots usually share most of their subtrees. Read each
   address once per backend, regardless of how many roots reach it. *)
let mark_indexes live storage roots =
  let rec visit address =
    if not (Hashtbl.mem live address) then begin
      Hashtbl.add live address ();
      match storage.storage_restore address with
      | Some (Storage_node (PSet.Branch (_, children))) -> Array.iter visit children
      | Some (Storage_node (PSet.Leaf _)) -> ()
      | _ -> invalid_arg ("invalid stored index node: " ^ address)
    end
  in
  Hashtbl.replace live root_address ();
  Hashtbl.replace live tail_address ();
  List.iter visit roots

let addresses dbs =
  List.concat_map (fun db ->
    match db.storage_snapshot with
    | None -> []
    | Some snapshot ->
      let live = Hashtbl.create 257 in
      mark_indexes live snapshot.snapshot_storage snapshot.snapshot_roots;
      List.of_seq (Hashtbl.to_seq_keys live)) dbs
  |> List.sort_uniq compare

let ref_type_keyword = function
  | PSet.Strong -> "strong"
  | PSet.Weak -> "weak"

let settings (db : db) =
  let index_settings = PSet.settings db.eavt_index in
  [ "branching-factor", Int64 (Int64.of_int index_settings.branching_factor)
  ; "ref-type", Keyword (ref_type_keyword index_settings.ref_type)
  ; "storage", Bool (Option.is_some db.storage_ref)
  ]

let set_gc_identity = Platform.set_gc_identity

let sweep storage =
  let identity = Platform.gc_identity storage in
  let live = Hashtbl.create 257 in
  (match storage.storage_restore root_address with
   | Some (Storage_root root) -> mark_indexes live storage (index_roots root)
   | None -> ()
   | Some _ -> invalid_arg "storage root does not contain root metadata");
  visit_snapshots (fun snapshot ->
    (* batch_node_writes preserves this callback across all wrappers. *)
    let source = snapshot.snapshot_storage in
    if source.storage_list_addresses == storage.storage_list_addresses
       || (Option.is_some identity && Platform.gc_identity source = identity) then
      mark_indexes live storage snapshot.snapshot_roots);
  storage.storage_list_addresses ()
  |> List.filter (fun address -> not (Hashtbl.mem live address))
  |> storage.storage_delete

let collect_garbage storage =
  Platform.collect_snapshots ();
  Platform.with_storage_lock (fun () -> sweep storage)
