open Datascript_types

module PSet = Persistent_sorted_set

type context =
  { next_db_uid : unit -> int
  ; validate_schema : schema -> schema
  ; normalize_datom_for_schema : schema -> datom -> datom
  ; refresh_db_indexes : db -> db
  }

let serializable db =
  if Option.is_some db.filter_pred then
    invalid_arg "serializable does not support filtered dbs";
  let index_datoms = PSet.to_list db.eavt_index in
  { serializable_schema = db.schema
  ; serializable_datoms =
      (match db.duplicate_datoms with
       | [] -> index_datoms
       | duplicate_datoms ->
           index_datoms @ duplicate_datoms |> List.sort (Util.compare_datom Eavt))
  ; serializable_max_eid = db.max_eid
  ; serializable_max_tx = db.max_tx
  }

let empty_index index =
  PSet.empty_by ~cmp:(Util.compare_datom index) ()

let index_from_datoms index datoms =
  let cmp = Util.compare_datom index in
  let items = Array.of_list datoms in
  Array.sort cmp items;
  PSet.of_sorted_array_by ~cmp items

let duplicate_datoms datoms =
  let datoms = List.sort (Util.compare_datom Eavt) datoms in
  let rec loop previous duplicates = function
    | [] -> List.rev duplicates
    | datom :: rest ->
      (match previous with
       | Some previous when Util.compare_datom Eavt previous datom = 0 ->
         loop (Some datom) (datom :: duplicates) rest
       | _ -> loop (Some datom) duplicates rest)
  in
  loop None [] datoms

let duplicate_aevt_datoms duplicate_datoms =
  List.sort (Util.compare_datom Aevt) duplicate_datoms

let duplicate_avet_datoms schema duplicate_datoms =
  duplicate_datoms
  |> List.filter (fun datom -> Schema.schema_attr_is_avet_accessible schema datom.a)
  |> List.sort (Util.compare_datom Avet)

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

let from_serializable context snapshot =
  let schema = context.validate_schema snapshot.serializable_schema in
  let datoms = List.map (context.normalize_datom_for_schema schema) snapshot.serializable_datoms in
  (* upstream restores a db through the same datom fold as init-db, so the
     allocation floor is derived from the datoms themselves; the snapshot
     fields only raise it further (retracted entities keep max-eid
     monotonic). *)
  let max_eid =
    List.fold_left
      (fun max_eid d -> Db.max_eid_in_value (Db.max_eid_with_entity_id max_eid d.e) d.v)
      snapshot.serializable_max_eid datoms
  in
  let max_datom_e = List.fold_left (fun max_e d -> max max_e d.e) 0 datoms in
  let max_tx = List.fold_left (fun max_tx d -> max max_tx d.tx) snapshot.serializable_max_tx datoms in
  let duplicate_datoms = duplicate_datoms datoms in
  let duplicate_aevt_datoms = duplicate_aevt_datoms duplicate_datoms in
  let duplicate_avet_datoms = duplicate_avet_datoms schema duplicate_datoms in
  { db_uid = context.next_db_uid ()
  ; avet_order = avet_order ~complete:true
  ; schema
  ; eavt_index = index_from_datoms Eavt datoms
  ; aevt_index = empty_index Aevt
  ; avet_index = empty_index Avet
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
  ; max_eid
  ; max_datom_e
  ; max_tx
  ; filter_pred = None
  ; storage_ref = None
  ; storage_snapshot = None
  ; tx_fns = []
  }
  |> context.refresh_db_indexes
