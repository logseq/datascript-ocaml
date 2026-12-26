open Datascript_types

module CStore = Columnar_store

let tx0 = 0x20000000

let datom ?(tx = tx0) ?(added = true) ~e ~a ~v () = { e; a; v; tx; added }

let is_datom (_ : datom) = true

type core_context =
  { next_db_uid : unit -> int
  }

let max_entity_id = 0x7fffffff
let max_allocatable_entity_id = tx0 - 1

let validate_entity_id entity_id =
  if entity_id < 0 then
    invalid_arg ("entity id must not be negative: " ^ string_of_int entity_id);
  if entity_id > max_entity_id then
    invalid_arg
      ("Highest supported entity id is "
       ^ string_of_int max_entity_id
       ^ ", got "
       ^ string_of_int entity_id);
  entity_id

let max_eid_with_entity_id max_eid entity_id =
  let entity_id = validate_entity_id entity_id in
  if entity_id <= max_allocatable_entity_id then max max_eid entity_id else max_eid

let refresh_identity context db =
  { db with db_uid = context.next_db_uid () }

let rec max_eid_in_value max_eid = function
  | Ref entity_id -> max_eid_with_entity_id max_eid entity_id
  | List values | Vector values ->
    List.fold_left max_eid_in_value max_eid values
  | Map entries ->
    List.fold_left
      (fun max_eid (key, value) ->
        max_eid_in_value (max_eid_in_value max_eid key) value)
      max_eid
      entries
  | Set values ->
    List.fold_left max_eid_in_value max_eid values
  | Tuple values ->
    List.fold_left
      (fun max_eid -> function
        | None -> max_eid
        | Some value -> max_eid_in_value max_eid value)
      max_eid
      values
  | Nil | Int64 _ | Float _ | String _ | Symbol _ | Bool _ | Keyword _ | Uuid _ | Instant _ | Regex _ | TxRef | Ref_to _ -> max_eid

let value_equal = Util.value_equal

let same_fact left right = left.e = right.e && left.a = right.a && value_equal left.v right.v

let normalize_datom_for_schema schema d =
  ignore schema;
  Util.normalize_datom_value d

let empty_index index =
  CStore.view (CStore.empty_store ()) index

let views_of_store store =
  CStore.view store Eavt, CStore.view store Aevt, CStore.view store Avet

let with_index_store db store =
  let eavt_index, aevt_index, avet_index = views_of_store store in
  { db with eavt_index; aevt_index; avet_index }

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

let datoms_by_attr datoms =
  let table = Hashtbl.create 1024 in
  List.iter
    (fun datom ->
      let existing = Option.value (Hashtbl.find_opt table datom.a) ~default:[] in
      Hashtbl.replace table datom.a (datom :: existing))
    datoms;
  Hashtbl.iter (fun attr datoms -> Hashtbl.replace table attr (List.rev datoms)) table;
  table

let invalidate_attr_tables db =
  if
    Hashtbl.length db.aevt_by_attr = 0
    && Hashtbl.length db.avet_by_attr = 0
    && Hashtbl.length db.eavt_entity_memo = 0
  then db
  else
    { db with
      aevt_by_attr = Hashtbl.create 0
    ; avet_by_attr = Hashtbl.create 0
  ; eavt_entity_memo = Hashtbl.create 0
  ; avet_scan_memo = Hashtbl.create 0
    }

let set_indexes_from_datoms db datoms =
  let store = CStore.build_store (Schema.schema_attr_is_avet_accessible db.schema) datoms in
  let eavt_index, aevt_index, avet_index = views_of_store store in
  let duplicate_datoms = duplicate_datoms datoms in
  let duplicate_aevt_datoms = List.sort (Util.compare_datom Aevt) duplicate_datoms in
  let duplicate_avet_datoms =
    duplicate_datoms
    |> List.filter (fun datom -> Schema.schema_attr_is_avet_accessible db.schema datom.a)
    |> List.sort (Util.compare_datom Avet)
  in
  let duplicate_eavt_by_entity = duplicate_eavt_by_entity duplicate_datoms in
  let duplicate_aevt_by_attr = duplicate_datoms_by_attr duplicate_aevt_datoms in
  let duplicate_avet_by_attr = duplicate_datoms_by_attr duplicate_avet_datoms in
  let max_datom_e = List.fold_left (fun max_e d -> max max_e d.e) 0 datoms in
  { db with
    eavt_index
  ; aevt_index
  ; avet_index
  ; aevt_by_attr = datoms_by_attr (CStore.to_list aevt_index)
  ; avet_by_attr = datoms_by_attr (CStore.to_list avet_index)
  ; eavt_entity_memo = Hashtbl.create 0
  ; avet_scan_memo = Hashtbl.create 0
  ; duplicate_datoms
  ; duplicate_aevt_datoms
  ; duplicate_avet_datoms
  ; duplicate_eavt_by_entity
  ; duplicate_aevt_by_attr
  ; duplicate_avet_by_attr
  ; max_datom_e
  }

let eavt_datoms db =
  CStore.to_list db.eavt_index @ db.duplicate_datoms |> List.sort (Util.compare_datom Eavt)

let refresh_indexes db =
  set_indexes_from_datoms db (eavt_datoms db)

let add_datoms_to_columnar_store schema datoms store =
  List.fold_left
    (fun store datom ->
      fst (CStore.add_datom_to_store (Schema.schema_attr_is_avet_accessible schema datom.a) store datom))
    store
    datoms

let ensure_index_accessibility db =
  let store =
    CStore.ensure_av_indexes
      (Schema.schema_attr_is_avet_accessible db.schema)
      db.eavt_index.ci_store
  in
  with_index_store db store

let refresh_indexes_with_added_datoms db added_datoms =
  let max_datom_e = List.fold_left (fun max_e d -> max max_e d.e) db.max_datom_e added_datoms in
  let store = add_datoms_to_columnar_store db.schema added_datoms db.eavt_index.ci_store in
  { (ensure_index_accessibility (with_index_store db store)) with
    duplicate_datoms = db.duplicate_datoms
  ; duplicate_aevt_datoms = db.duplicate_aevt_datoms
  ; duplicate_avet_datoms = db.duplicate_avet_datoms
  ; duplicate_eavt_by_entity = db.duplicate_eavt_by_entity
  ; duplicate_aevt_by_attr = db.duplicate_aevt_by_attr
  ; duplicate_avet_by_attr = db.duplicate_avet_by_attr
  ; max_datom_e
  }
  |> invalidate_attr_tables

let find_active_datom_by_fact db datom =
  let duplicate_matches =
    Option.value (Hashtbl.find_opt db.duplicate_eavt_by_entity datom.e) ~default:[]
    |> List.filter (fun active -> active.a = datom.a && value_equal active.v datom.v)
  in
  let indexed_matches = CStore.scan_prefix ~e:datom.e ~a:datom.a ~v:datom.v db.eavt_index |> List.of_seq in
  match indexed_matches @ duplicate_matches with
  | [] -> None
  | first :: rest ->
    Some
      (List.fold_left
         (fun best d -> if Util.compare_datom Eavt d best < 0 then d else best)
         first
         rest)

(* Index mutations must not carry memoized scan results into the new db
   value: entries captured before the mutation would be stale. The tables
   themselves are shared with prior immutable db values, so the correct
   move is to give the mutated db fresh empty tables and let scans refill
   them — prior db values keep their own tables and stay correct. *)
let with_fresh_scan_memos db =
  { db with
    aevt_by_attr = Hashtbl.create 0
  ; avet_by_attr = Hashtbl.create 0
  ; eavt_entity_memo = Hashtbl.create 0
  ; avet_scan_memo = Hashtbl.create 0
  }

let add_datom_to_indexes db datom =
  let store, _ =
    CStore.add_datom_to_store
      (Schema.schema_attr_is_avet_accessible db.schema datom.a)
      db.eavt_index.ci_store
      datom
  in
  { (with_index_store (with_fresh_scan_memos db) store) with
    max_datom_e = max db.max_datom_e datom.e
  }

let remove_facts_from_duplicate_tables db actives =
  (* Retraction removes the fact entirely, so every stored copy — including
     the ones kept out of the PSet indexes in the duplicate tables — must go.
     The tables are shared with prior db values, so rebuild them rather than
     mutate in place. Facts are batched so the whole duplicate list is
     filtered and re-sorted once per transaction, not once per datom. *)
  if db.duplicate_datoms = [] then
    db
  else
    let removed : (int * string, value list) Hashtbl.t =
      Hashtbl.create (List.length actives)
    in
    List.iter
      (fun (d : datom) ->
         let key = (d.e, d.a) in
         match Hashtbl.find_opt removed key with
         | Some vs -> Hashtbl.replace removed key (d.v :: vs)
         | None -> Hashtbl.replace removed key [ d.v ])
      actives;
    let is_removed (d : datom) =
      match Hashtbl.find_opt removed (d.e, d.a) with
      | Some vs -> List.exists (value_equal d.v) vs
      | None -> false
    in
    let duplicate_datoms = List.filter (fun d -> not (is_removed d)) db.duplicate_datoms in
    if duplicate_datoms == db.duplicate_datoms then
      db
    else
      let duplicate_aevt_datoms = List.sort (Util.compare_datom Aevt) duplicate_datoms in
      let duplicate_avet_datoms =
        duplicate_datoms
        |> List.filter (fun datom -> Schema.schema_attr_is_avet_accessible db.schema datom.a)
        |> List.sort (Util.compare_datom Avet)
      in
      { db with
        duplicate_datoms
      ; duplicate_aevt_datoms
      ; duplicate_avet_datoms
      ; duplicate_eavt_by_entity = duplicate_eavt_by_entity duplicate_datoms
      ; duplicate_aevt_by_attr = duplicate_datoms_by_attr duplicate_aevt_datoms
      ; duplicate_avet_by_attr = duplicate_datoms_by_attr duplicate_avet_datoms
      }

let refresh_indexes_with_tx_data db tx_data =
  let db, removed_actives =
    List.fold_left
      (fun (db, removed) datom ->
        if datom.added then
          add_datom_to_indexes db datom, removed
        else
          match find_active_datom_by_fact db datom with
          | None -> db, removed
          | Some active ->
            let store, _ = CStore.remove_datom_from_store db.eavt_index.ci_store active in
            (with_index_store (with_fresh_scan_memos db) store, active :: removed))
      (db, [])
      tx_data
  in
  let db = remove_facts_from_duplicate_tables db removed_actives in
  let schema_may_have_changed =
    List.exists (fun datom -> List.mem datom.a Schema.schema_fields) tx_data
  in
  invalidate_attr_tables (if schema_may_have_changed then ensure_index_accessibility db else db)

let with_datoms db datoms =
  set_indexes_from_datoms db datoms

let empty_db context ?(schema = []) ?storage () =
  let schema = Schema.validate_schema schema in
  { db_uid = context.next_db_uid ()
  ; schema
  ; eavt_index = empty_index Eavt
  ; aevt_index = empty_index Aevt
  ; avet_index = empty_index Avet
  ; aevt_by_attr = Hashtbl.create 0
  ; avet_by_attr = Hashtbl.create 0
  ; eavt_entity_memo = Hashtbl.create 0
  ; avet_scan_memo = Hashtbl.create 0
  ; duplicate_datoms = []
  ; duplicate_aevt_datoms = []
  ; duplicate_avet_datoms = []
  ; duplicate_eavt_by_entity = Hashtbl.create 0
  ; duplicate_aevt_by_attr = Hashtbl.create 0
  ; duplicate_avet_by_attr = Hashtbl.create 0
  ; max_eid = 0
  ; max_datom_e = 0
  ; max_tx = tx0
  ; filter_pred = None
  ; storage_ref = storage
  ; tx_fns = []
  }

let empty context db = empty_db context ~schema:db.schema ?storage:db.storage_ref ()

let init_db context ?(schema = []) ?storage datoms =
  let schema = Schema.validate_schema schema in
  let datoms = List.map (normalize_datom_for_schema schema) datoms in
  let max_eid =
    List.fold_left (fun max_eid d -> max_eid_in_value (max_eid_with_entity_id max_eid d.e) d.v) 0 datoms
  in
  let max_tx = List.fold_left (fun max_tx d -> max max_tx d.tx) tx0 datoms in
  { db_uid = context.next_db_uid ()
  ; schema
  ; eavt_index = empty_index Eavt
  ; aevt_index = empty_index Aevt
  ; avet_index = empty_index Avet
  ; aevt_by_attr = Hashtbl.create 0
  ; avet_by_attr = Hashtbl.create 0
  ; eavt_entity_memo = Hashtbl.create 0
  ; avet_scan_memo = Hashtbl.create 0
  ; duplicate_datoms = []
  ; duplicate_aevt_datoms = []
  ; duplicate_avet_datoms = []
  ; duplicate_eavt_by_entity = Hashtbl.create 0
  ; duplicate_aevt_by_attr = Hashtbl.create 0
  ; duplicate_avet_by_attr = Hashtbl.create 0
  ; max_eid
  ; max_datom_e = 0
  ; max_tx
  ; filter_pred = None
  ; storage_ref = storage
  ; tx_fns = []
  }
  |> fun db -> with_datoms db datoms

let visible_datoms db =
  match db.filter_pred with
  | None -> eavt_datoms db
  | Some pred -> List.filter pred (eavt_datoms db)

let is_filtered db = Option.is_some db.filter_pred

let unfiltered context db = refresh_identity context { db with filter_pred = None }

let filter context db pred =
  let unfiltered_db = unfiltered context db in
  let apply datom =
    Query_timeout.check ();
    pred unfiltered_db datom
  in
  let filter_pred =
    match db.filter_pred with
    | None -> apply
    | Some existing -> fun datom -> existing datom && apply datom
  in
  refresh_identity context { db with filter_pred = Some filter_pred }

type index_context =
  { is_avet_accessible : db -> attr -> bool
  ; resolve_entity_ref : db -> entity_ref -> entity_id
  ; resolve_value_for_optional_attr : db -> attr option -> value -> value
  ; resolve_value_for_attr : db -> attr -> value -> value
  ; compare_value : value -> value -> int
  ; first_nonzero : int list -> int
  }

let hash_cache : (int, int) Hashtbl.t = Hashtbl.create 128

let hash db =
  match Hashtbl.find_opt hash_cache db.db_uid with
  | Some hash -> hash
  | None ->
    let hash =
      Hashtbl.hash
        ( db.schema
        , eavt_datoms db
        , db.max_eid
        , db.max_tx
        )
    in
    Hashtbl.replace hash_cache db.db_uid hash;
    hash

let hash_cache_size () = Hashtbl.length hash_cache

let stored_index db = function
  | Eavt -> db.eavt_index
  | Aevt -> db.aevt_index
  | Avet -> db.avet_index

let merge_sorted_datoms index left right =
  let cmp = Util.compare_datom index in
  let rec merge acc left right =
    match left, right with
    | [], rest | rest, [] -> List.rev_append acc rest
    | left_datom :: left_rest, right_datom :: right_rest ->
      if cmp left_datom right_datom <= 0 then
        merge (left_datom :: acc) left_rest right
      else
        merge (right_datom :: acc) left right_rest
  in
  merge [] left right

let merge_sorted_datom_seqs compare_datom left right =
  let rec merge left_node right_node () =
    match left_node, right_node with
    | Seq.Nil, Seq.Nil -> Seq.Nil
    | Seq.Nil, Seq.Cons (datom, right_tail) -> Seq.Cons (datom, right_tail)
    | Seq.Cons (datom, left_tail), Seq.Nil -> Seq.Cons (datom, left_tail)
    | Seq.Cons (left_datom, left_rest), Seq.Cons (right_datom, right_rest) ->
      if compare_datom left_datom right_datom <= 0 then
        Seq.Cons (left_datom, merge (left_rest ()) right_node)
      else
        Seq.Cons (right_datom, merge left_node (right_rest ()))
  in
  merge (left ()) (right ())

let duplicate_index_datoms db index =
  match index with
  | Eavt -> db.duplicate_datoms
  | Aevt -> db.duplicate_aevt_datoms
  | Avet -> db.duplicate_avet_datoms

let duplicate_attr_datoms db index attr =
  match index with
  | Aevt -> Option.value (Hashtbl.find_opt db.duplicate_aevt_by_attr attr) ~default:[]
  | Avet -> Option.value (Hashtbl.find_opt db.duplicate_avet_by_attr attr) ~default:[]
  | Eavt -> duplicate_index_datoms db index

let duplicate_prefix_datoms db index e a =
  match index, e, a with
  | Eavt, Some entity_id, _ -> Option.value (Hashtbl.find_opt db.duplicate_eavt_by_entity entity_id) ~default:[]
  | (Aevt | Avet), _, Some attr -> duplicate_attr_datoms db index attr
  | _ -> duplicate_index_datoms db index

let raw_index_datoms_list db index =
  merge_sorted_datoms index (stored_index db index |> CStore.to_list) (duplicate_index_datoms db index)

let visible_index_datoms db index =
  let datoms = raw_index_datoms_list db index in
  match db.filter_pred with
  | None -> datoms
  | Some pred -> List.filter pred datoms

let index_datoms_seq db index =
  match db.duplicate_datoms with
  | [] -> stored_index db index |> CStore.seq
  | _ -> raw_index_datoms_list db index |> List.to_seq

let reverse_index_datoms_seq db index =
  match db.duplicate_datoms with
  | [] -> stored_index db index |> CStore.rseq
  | _ ->
    let indexed = stored_index db index |> CStore.rseq in
    let duplicates = duplicate_index_datoms db index |> List.rev |> List.to_seq in
    merge_sorted_datom_seqs
      (fun left right -> Util.compare_datom index right left)
      indexed
      duplicates

let apply_filter_pred db seq =
  match db.filter_pred with
  | None -> seq
  | Some pred -> Seq.filter pred seq

let matches maybe expected = Option.fold ~none:true ~some:(fun actual -> actual = expected) maybe

let values_compare_equal context actual expected =
  match actual, expected with
  | Nil, Nil -> true
  | Int64 actual, Int64 expected ->
    actual = expected
  | Ref actual, Ref expected ->
    actual = expected
  | Int64 actual, Ref expected ->
    actual = Int64.of_int expected
  | Ref actual, Int64 expected ->
    Int64.of_int actual = expected
  | String actual, String expected
  | Symbol actual, Symbol expected
  | Keyword actual, Keyword expected
  | Uuid actual, Uuid expected
  | Regex actual, Regex expected ->
    actual = expected
  | Bool actual, Bool expected -> actual = expected
  | Instant actual, Instant expected -> actual = expected
  | TxRef, TxRef -> true
  | _ -> context.compare_value actual expected = 0

let matches_value context maybe expected =
  Option.fold ~none:true ~some:(fun actual -> values_compare_equal context actual expected) maybe

let first_nonzero4 first second third fourth =
  if first <> 0 then first
  else if second <> 0 then second
  else if third <> 0 then third
  else fourth

let compare_optional actual = function
  | Some expected -> compare actual expected
  | None -> 0

let compare_optional_with compare_item actual = function
  | Some expected -> compare_item actual expected
  | None -> 0

let compare_datom_to_bound context index d e a v tx =
  match index with
  | Eavt ->
    first_nonzero4
      (compare_optional d.e e)
      (compare_optional_with Util.compare_attr d.a a)
      (compare_optional_with context.compare_value d.v v)
      (compare_optional d.tx tx)
  | Aevt ->
    first_nonzero4
      (compare_optional_with Util.compare_attr d.a a)
      (compare_optional d.e e)
      (compare_optional_with context.compare_value d.v v)
      (compare_optional d.tx tx)
  | Avet ->
    first_nonzero4
      (compare_optional_with Util.compare_attr d.a a)
      (compare_optional_with context.compare_value d.v v)
      (compare_optional d.e e)
      (compare_optional d.tx tx)

let exact_prefix_supported index e a v tx =
  match index with
  | Eavt ->
    (match e, a, v, tx with
     | Some _, None, None, None
     | Some _, Some _, None, None
     | Some _, Some _, Some _, None
     | Some _, Some _, Some _, Some _ -> true
     | _ -> false)
  | Aevt ->
    (match a, e, v, tx with
     | Some _, None, None, None
     | Some _, Some _, None, None
     | Some _, Some _, Some _, None
     | Some _, Some _, Some _, Some _ -> true
     | _ -> false)
  | Avet ->
    (match a, v, e, tx with
     | Some _, None, None, None
     | Some _, Some _, None, None
     | Some _, Some _, Some _, None
     | Some _, Some _, Some _, Some _ -> true
     | _ -> false)

(* Bounded index scans repeat many times per page render: attribute
   lookups, reference visibility checks and batch assembly re-seek the
   same small ranges. Memoize per db value — but only once a scan has
   been observed twice: the first access is served by the lazy index scan
   directly, so one-shot consumers (e.g. first-match required-attribute
   pulls) never pay an eager read they would not have paid upstream.
   When a scan does repeat, it is materialized once and cached.
   The memo lives in the db record and is reset together with the attr
   tables on transaction, so entries never outlive the immutable db
   state they were read from. *)
(* Caching requires eager materialization, so cap it: a scan that turns
   out large (e.g. incoming references of a heavily referenced entity)
   is marked Scan_large and always served lazily — memoization must never
   make a bounded consumer (a capped count, a first-match probe) read
   much further than it would have upstream. Small scans are the ones
   repeated seeks hurt most for, and they are exactly what gets cached. *)
let scan_memo_cap = ref 256

let memoized_scan memo key scan =
  match Hashtbl.find_opt memo key with
  | Some (Scan_cached datoms) -> List.to_seq datoms
  | Some Scan_large -> scan ()
  | Some Scan_observed ->
      let fresh = scan () in
      let prefix, rest =
        let rec take n s acc =
          if n = 0 then List.rev acc, Some s
          else
            match s () with
            | Seq.Nil -> List.rev acc, None
            | Seq.Cons (x, xs) -> take (n - 1) xs (x :: acc)
        in
        take (!scan_memo_cap + 1) fresh []
      in
      (match rest with
       | None ->
           Hashtbl.replace memo key (Scan_cached prefix);
           List.to_seq prefix
       | Some remaining ->
           Hashtbl.replace memo key Scan_large;
           Seq.append (List.to_seq prefix) remaining)
  | None ->
      Hashtbl.replace memo key Scan_observed;
      scan ()

let memoized_entity_scan db eid =
  let scan () = CStore.scan_prefix ~e:eid (stored_index db Eavt) in
  memoized_scan db.eavt_entity_memo eid scan

(* Same per-db memoization for exact (attr, value) Avet seeks: reverse-ref
   and reaction lookups repeat the same bounded scan many times within a
   page render. *)
let memoized_avet_scan db attr value =
  let scan () = CStore.scan_prefix ~a:attr ~v:value (stored_index db Avet) in
  memoized_scan db.avet_scan_memo (attr, value) scan

let scan_constraints_match context e a v tx datom =
  matches e datom.e
  && matches a datom.a
  && matches_value context v datom.v
  && matches tx datom.tx

let exact_component_matches a v tx datom =
  (match a with Some expected -> String.equal datom.a expected | None -> true)
  && (match v with Some expected -> Util.compare_value datom.v expected = 0 | None -> true)
  && (match tx with Some expected -> datom.tx = expected | None -> true)

let primary_exact_scan db index e a v tx =
  match index, e, a, v with
  | Eavt, Some eid, _, _ ->
    memoized_entity_scan db eid |> Seq.filter (exact_component_matches a v tx)
  | Avet, None, Some attr, Some value ->
    memoized_avet_scan db attr value |> Seq.filter (exact_component_matches a v tx)
  | _ -> CStore.scan_prefix ?e ?a ?v ?tx (stored_index db index)

let exact_prefix_datoms context db index e a v tx =
  if not (exact_prefix_supported index e a v tx) then None
  else
    let indexed = primary_exact_scan db index e a v tx in
    match db.duplicate_datoms with
    | [] -> Some indexed
    | _ ->
      let duplicates =
        duplicate_prefix_datoms db index e a
        |> List.filter (scan_constraints_match context e a v tx)
        |> List.to_seq
      in
      Some (merge_sorted_datom_seqs (Util.compare_datom index) indexed duplicates)

let exact_prefix_datoms_list context db index e a v tx =
  exact_prefix_datoms context db index e a v tx |> Option.map List.of_seq

let lower_prefix_datoms context db index e a v tx =
  if not (exact_prefix_supported index e a v tx) then None
  else
    let indexed = CStore.seek_prefix ?e ?a ?v ?tx (stored_index db index) in
    match db.duplicate_datoms with
    | [] -> Some indexed
    | _ ->
      let duplicates =
        duplicate_prefix_datoms db index e a
        |> List.filter (fun datom -> compare_datom_to_bound context index datom e a v tx >= 0)
        |> List.to_seq
      in
      Some (merge_sorted_datom_seqs (Util.compare_datom index) indexed duplicates)

let reverse_upper_prefix_datoms context db index e a v tx =
  if not (exact_prefix_supported index e a v tx) then None
  else
    let indexed = CStore.rseek_prefix ?e ?a ?v ?tx (stored_index db index) in
    match db.duplicate_datoms with
    | [] -> Some indexed
    | _ ->
      let duplicates =
        duplicate_prefix_datoms db index e a
        |> List.filter (fun datom -> compare_datom_to_bound context index datom e a v tx <= 0)
        |> List.rev
        |> List.to_seq
      in
      Some
        (merge_sorted_datom_seqs
           (fun left right -> Util.compare_datom index right left)
           indexed
           duplicates)

let avet_range_datoms context db attr start stop =
  let lower_matches datom =
    match start with
    | None -> datom.a = attr
    | Some start -> datom.a = attr && context.compare_value datom.v start >= 0
  in
  let upper_matches datom =
    match stop with
    | None -> datom.a = attr
    | Some stop -> datom.a = attr && context.compare_value datom.v stop <= 0
  in
  let indexed = CStore.scan_avet_range db.avet_index attr start stop in
  match db.duplicate_datoms with
  | [] -> indexed
  | _ ->
    let duplicates =
      duplicate_attr_datoms db Avet attr
      |> List.filter (fun datom -> lower_matches datom && upper_matches datom)
    in
    merge_sorted_datom_seqs (Util.compare_datom Avet) indexed (List.to_seq duplicates)

let indexed_attr_required_message attr =
  "Attribute :" ^ attr ^ " should be marked as :db/index true"

let validate_index_access context db index attr =
  match index, attr with
  | Avet, Some attr when not (context.is_avet_accessible db attr) ->
    invalid_arg (indexed_attr_required_message attr)
  | _ -> ()

let resolved_entity_ref_option context db = Option.map (context.resolve_entity_ref db)

let resolved_value_option_for_optional_attr context db attr =
  Option.map (context.resolve_value_for_optional_attr db attr)

(* cljs ISearch/-search (used by the query engine and entity reverse-attr
   lookups) does not validate index access; an avet scan on a non-indexed
   attr simply yields nothing (avet only stores avet-accessible datoms).
   IIndexAccess entry points (d/datoms, d/find-datom, d/seek-datoms,
   d/rseek-datoms, d/index-range) all run upstream's validate-indexed and
   raise when the :avet attr is not a ref, unique, or :db/index true. *)
let search_datoms context db index ?e ?a ?v ?tx () =
  let v = resolved_value_option_for_optional_attr context db a v in
  let datoms, exact =
    let prefix_v, prefix_tx =
      match index, e, a, v with
      | Aevt, None, Some _, Some _ -> None, None
      | _ -> v, tx
    in
    match exact_prefix_datoms context db index e a prefix_v prefix_tx with
    | Some datoms -> datoms, true
    | None -> index_datoms_seq db index, false
  in
  let exact_needs_value_filter =
    match index, e, a, v with
    | Aevt, None, Some _, Some _ -> exact
    | _ -> false
  in
  let datoms = Query_timeout.scan datoms in
  let datoms =
    if (exact && not exact_needs_value_filter) || (e, a, v, tx) = (None, None, None, None) then
      datoms
    else
      datoms
      |> Seq.filter (fun d -> matches e d.e && matches a d.a && matches_value context v d.v && matches tx d.tx)
  in
  apply_filter_pred db datoms

let datoms context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  search_datoms context db index ?e ?a ?v ?tx ()

let fold_datoms f init context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  search_datoms context db index ?e ?a ?v ?tx ()
  |> Seq.fold_left (Query_timeout.fold f) init

let apply_filter_pred_list db datoms =
  match db.filter_pred with
  | None -> datoms
  | Some pred -> List.filter pred datoms

let datoms_list_fast context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  let v = resolved_value_option_for_optional_attr context db a v in
  let datoms, exact =
    let prefix_v, prefix_tx =
      match index, e, a, v with
      | Aevt, None, Some _, Some _ -> None, None
      | _ -> v, tx
    in
    match exact_prefix_datoms_list context db index e a prefix_v prefix_tx with
    | Some datoms -> datoms, true
    | None -> raw_index_datoms_list db index, false
  in
  let exact_needs_value_filter =
    match index, e, a, v with
    | Aevt, None, Some _, Some _ -> exact
    | _ -> false
  in
  let datoms =
    if (exact && not exact_needs_value_filter) || (e, a, v, tx) = (None, None, None, None) then
      datoms
    else
      datoms
      |> List.filter (fun d -> matches e d.e && matches a d.a && matches_value context v d.v && matches tx d.tx)
  in
  apply_filter_pred_list db datoms

let datoms_list context db index ?e ?a ?v ?tx () =
  match Query_timeout.current () with
  | None -> datoms_list_fast context db index ?e ?a ?v ?tx ()
  | Some _ -> datoms context db index ?e ?a ?v ?tx () |> List.of_seq

let datoms_ref context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  let e = resolved_entity_ref_option context db e in
  search_datoms context db index ?e ?a ?v ?tx ()

let find_datom context db index ?e ?a ?v ?tx () =
  datoms context db index ?e ?a ?v ?tx () |> Seq.uncons |> Option.map fst

let find_datom_ref context db index ?e ?a ?v ?tx () =
  datoms_ref context db index ?e ?a ?v ?tx () |> Seq.uncons |> Option.map fst

let seek_datoms context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  let v = resolved_value_option_for_optional_attr context db a v in
  match lower_prefix_datoms context db index e a v tx with
  | Some datoms -> apply_filter_pred db datoms
  | None ->
    search_datoms context db index ()
    |> Seq.filter (fun d -> compare_datom_to_bound context index d e a v tx >= 0)

let seek_datoms_ref context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  let e = resolved_entity_ref_option context db e in
  seek_datoms context db index ?e ?a ?v ?tx ()

let rseek_datoms context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  let v = resolved_value_option_for_optional_attr context db a v in
  match reverse_upper_prefix_datoms context db index e a v tx with
  | Some datoms -> apply_filter_pred db datoms
  | None ->
    reverse_index_datoms_seq db index
    |> Seq.filter (fun d -> compare_datom_to_bound context index d e a v tx <= 0)
    |> apply_filter_pred db

let rseek_datoms_ref context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  let e = resolved_entity_ref_option context db e in
  rseek_datoms context db index ?e ?a ?v ?tx ()

let index_range context db attr ?start ?stop () =
  if not (context.is_avet_accessible db attr) then
    invalid_arg (indexed_attr_required_message attr);
  let start = Option.map (context.resolve_value_for_attr db attr) start in
  let stop = Option.map (context.resolve_value_for_attr db attr) stop in
  avet_range_datoms context db attr start stop
  |> Query_timeout.scan
  |> apply_filter_pred db

let diff left right =
  let left_datoms = visible_index_datoms left Eavt in
  let right_datoms = visible_index_datoms right Eavt in
  (* (e, a) -> values hash table per side turns the pairwise same_fact
     scan into an O(1)-amortized lookup per datom. *)
  let fact_table datoms =
    let tbl : (int * string, value list) Hashtbl.t =
      Hashtbl.create (List.length datoms)
    in
    List.iter
      (fun (d : datom) ->
         let key = (d.e, d.a) in
         match Hashtbl.find_opt tbl key with
         | Some vs -> Hashtbl.replace tbl key (d.v :: vs)
         | None -> Hashtbl.replace tbl key [ d.v ])
      datoms;
    tbl
  in
  let has_fact tbl (d : datom) =
    match Hashtbl.find_opt tbl (d.e, d.a) with
    | Some vs -> List.exists (value_equal d.v) vs
    | None -> false
  in
  let left_facts = fact_table left_datoms in
  let right_facts = fact_table right_datoms in
  ( List.filter (fun d -> not (has_fact right_facts d)) left_datoms
  , List.filter (fun d -> not (has_fact left_facts d)) right_datoms
  , List.filter (fun d -> has_fact right_facts d) left_datoms
  )

let squuid_counter = ref 0
let squuid_random_initialized = ref false
let hex_digits = "0123456789abcdef"

let ensure_squuid_random_initialized () =
  if not !squuid_random_initialized then (
    Random.self_init ();
    squuid_random_initialized := true)

let hex8_of_seconds seconds =
  let bytes = Bytes.make 8 '0' in
  let rec loop index value =
    if index >= 0 then (
      let digit = int_of_float (mod_float value 16.0) in
      Bytes.set bytes index hex_digits.[digit];
      loop (index - 1) (floor (value /. 16.0)))
  in
  loop 7 (floor seconds);
  Bytes.unsafe_to_string bytes

let squuid ?msec () =
  ensure_squuid_random_initialized ();
  incr squuid_counter;
  let seconds =
    match msec with
    | Some msec -> Int64.to_float msec /. 1000.0
    | None -> Platform.now_seconds ()
  in
  let seconds_hex = hex8_of_seconds seconds in
  let r1 = Random.bits () land 0xffff in
  let r2 = ((Random.bits () land 0x0fff) lor 0x4000) land 0xffff in
  let r3 = ((Random.bits () land 0x3fff) lor 0x8000) land 0xffff in
  let r4 = !squuid_counter land 0xffff in
  let r5 = Random.bits () land 0xffff in
  let r6 = Random.bits () land 0xffff in
  Uuid (Printf.sprintf "%s-%04x-%04x-%04x-%04x%04x%04x" seconds_hex r1 r2 r3 r4 r5 r6)

let squuid_time_millis = function
  | Uuid uuid ->
    if String.length uuid < 8 then invalid_arg "invalid squuid";
    Int64.mul (Int64.of_string ("0x" ^ String.sub uuid 0 8)) 1000L
  | _ -> invalid_arg "squuid_time_millis expects a uuid value"
