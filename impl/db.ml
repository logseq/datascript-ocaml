open Datascript_types

module PSet = Persistent_sorted_set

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
  PSet.empty_by ~cmp:(Util.compare_datom index) ()

let build_index index datoms =
  let cmp = Util.compare_datom index in
  let items = Array.of_list datoms in
  Array.stable_sort cmp items;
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

let build_avet_index schema datoms =
  datoms
  |> List.filter (fun d -> Schema.schema_attr_is_avet_accessible schema d.a)
  |> build_index Avet

(* The persisted comparator orders numbers before text and dates after
   text, but compares dates and numbers numerically. In a mixed attribute
   an equal-value run can therefore be split across arbitrary pages. *)
let note_kind kinds = function
  | String _ | Regex _ -> (match kinds with Dates | Mixed -> Mixed | _ -> Text)
  | Instant _ -> (match kinds with Text | Mixed -> Mixed | _ -> Dates)
  | _ -> kinds

let iter_avet_attr index attr visit =
  let bound = datom ~e:0 ~a:attr ~v:Nil () in
  let cmp l r = Util.compare_attr l.a r.a in
  Query_timeout.iter_range ~from_:bound ~to_:bound ~cmp visit index

(* Only the transient lookup index groups dates with numbers. Never use
   this comparator to build, modify or persist the physical index. *)
let lookup_value = function Instant n -> Int64 n | v -> v

let lookup_cmp l r =
  let c = Util.compare_value (lookup_value l.v) (lookup_value r.v) in
  if c <> 0 then c else
    let c = Int.compare l.e r.e in
    if c <> 0 then c else Int.compare l.tx r.tx

let lookup_scalar = function
  | String _ | Regex _ | Instant _ | Float _ | Int64 _ | Ref _ -> true
  | _ -> false

let copy_order order =
  { order with kinds = order.kinds }

let note_add order d =
  (match d.v with
   | String _ | Regex _ | Instant _ ->
     (match Attr_map.find_opt d.a order.kinds with
      | None when not order.complete -> ()
      | previous ->
        let old = Option.value previous ~default:No_text_or_dates in
        let next = note_kind old d.v in
        if old <> next then order.kinds <- Attr_map.add d.a next order.kinds)
   | _ -> ());
  if not (Attr_map.is_empty order.positions) then
    order.positions <- Attr_map.remove d.a order.positions;
  if lookup_scalar d.v then
    match Attr_map.find_opt d.a order.by_value with
    | Some index -> order.by_value <- Attr_map.add d.a (PSet.add d index) order.by_value
    | None -> ()

let order_after_adds order datoms =
  let order = copy_order order in
  List.iter (note_add order) datoms;
  order

let avet_needs_filter db attr value =
  lookup_scalar value &&
  let order = db.avet_order in
  let kinds =
    match Attr_map.find_opt attr order.kinds with
    | Some kinds -> kinds
    | None when order.complete -> No_text_or_dates
    | None ->
      let kinds = ref No_text_or_dates in
      iter_avet_attr db.avet_index attr (fun d -> kinds := note_kind !kinds d.v);
      order.kinds <- Attr_map.add attr !kinds order.kinds;
      !kinds
  in
  match kinds, value with
  | Mixed, _ | Text, Instant _ | Dates, (String _ | Regex _) -> true
  | _ -> false

let mixed_avet_matches db attr value =
  let order = db.avet_order in
  let index =
    match Attr_map.find_opt attr order.by_value with
    | Some index -> index
    | None ->
      let index = ref (PSet.empty_by ~cmp:lookup_cmp ()) in
      iter_avet_attr db.avet_index attr (fun d ->
        if d.a = attr && lookup_scalar d.v then index := PSet.add d !index);
      order.by_value <- Attr_map.add attr !index order.by_value;
      !index
  in
  let bound = datom ~e:0 ~a:attr ~v:value () in
  let cmp l r = Util.compare_value (lookup_value l.v) (lookup_value r.v) in
  PSet.slice ~from_:bound ~to_:bound ~cmp index

let remove_avet order active avet =
  let next = PSet.remove active avet in
  let next =
    if next != avet then next
    else
      (* Deletions preserve relative order. Reuse these positions until
         the next insertion into this attribute, even across transactions. *)
      let ranks =
        match Attr_map.find_opt active.a order.positions with
        | Some ranks -> ranks
        | None ->
          let ranks = Hashtbl.create 32 in
          iter_avet_attr avet active.a (fun d -> Hashtbl.add ranks d (Hashtbl.length ranks));
          order.positions <- Attr_map.add active.a ranks order.positions;
          ranks
      in
      let cmp l r =
        let c = Util.compare_attr l.a r.a in
        if c <> 0 then c else Int.compare (Hashtbl.find ranks l) (Hashtbl.find ranks r)
      in
      if Hashtbl.mem ranks active then PSet.remove_by ~cmp active avet else avet
  in
  (match Attr_map.find_opt active.a order.by_value with
   | Some index when lookup_scalar active.v ->
     order.by_value <- Attr_map.add active.a (PSet.remove active index) order.by_value
   | _ -> ());
  next

let set_indexes_from_datoms db datoms =
  let eavt_index = build_index Eavt datoms in
  let aevt_index = build_index Aevt datoms in
  let avet_index = build_avet_index db.schema datoms in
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
    storage_snapshot = None
  ; avet_order = order_after_adds (avet_order ~complete:true) datoms
  ; eavt_index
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
  ; duplicate_aevt_by_attr
  ; duplicate_avet_by_attr
  ; max_datom_e
  }

let eavt_datoms db =
  PSet.to_list db.eavt_index @ db.duplicate_datoms |> List.sort (Util.compare_datom Eavt)

let refresh_indexes db =
  set_indexes_from_datoms db (eavt_datoms db)

let compare_eavt_datom = Util.compare_datom Eavt
let compare_aevt_datom = Util.compare_datom Aevt
let compare_avet_datom = Util.compare_datom Avet

let array_is_sorted cmp arr =
  let n = Array.length arr in
  let rec loop i =
    if i >= n then true
    else if cmp arr.(i - 1) arr.(i) <= 0 then loop (i + 1)
    else false
  in
  loop 1

(* The set keeps the first datom on a comparator tie. Stable batch sorts
   keep that representative consistent across all three indexes. *)
let sort_array_if_needed cmp arr =
  if Array.length arr > 1 && not (array_is_sorted cmp arr) then
    Array.stable_sort cmp arr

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

let compare_eavt_same_e left right =
  let cmp = Util.compare_attr left.a right.a in
  if cmp <> 0 then cmp
  else
    let cmp = Util.compare_value left.v right.v in
    if cmp <> 0 then cmp else Int.compare left.tx right.tx

let compare_aevt_same_a left right =
  let cmp = Int.compare left.e right.e in
  if cmp <> 0 then cmp
  else
    let cmp = Util.compare_value left.v right.v in
    if cmp <> 0 then cmp else Int.compare left.tx right.tx

let compare_avet_same_a left right =
  let cmp = Util.compare_value left.v right.v in
  if cmp <> 0 then cmp
  else
    let cmp = Int.compare left.e right.e in
    if cmp <> 0 then cmp else Int.compare left.tx right.tx

let array_range_is_sorted cmp arr start len =
  let stop = start + len in
  let rec loop i =
    if i >= stop then true
    else if cmp (Array.unsafe_get arr (i - 1)) (Array.unsafe_get arr i) <= 0 then loop (i + 1)
    else false
  in
  len <= 1 || loop (start + 1)

let insertion_sort_range cmp arr start stop =
  for i = start + 1 to stop - 1 do
    let key = Array.unsafe_get arr i in
    let j = ref (i - 1) in
    while !j >= start && cmp (Array.unsafe_get arr !j) key > 0 do
      Array.unsafe_set arr (!j + 1) (Array.unsafe_get arr !j);
      decr j
    done;
    Array.unsafe_set arr (!j + 1) key
  done

let sort_eavt_array arr =
  let n = Array.length arr in
  if n <= 1 then ()
  else
    let rec e_nondecreasing i =
      if i >= n then true
      else if (Array.unsafe_get arr (i - 1)).e <= (Array.unsafe_get arr i).e then
        e_nondecreasing (i + 1)
      else false
    in
    if e_nondecreasing 1 then (
      let i = ref 0 in
      while !i < n do
        let e = (Array.unsafe_get arr !i).e in
        let j = ref (!i + 1) in
        while !j < n && (Array.unsafe_get arr !j).e = e do
          incr j
        done;
        let run_len = !j - !i in
        if run_len > 1 then (
          if run_len <= 32 then insertion_sort_range compare_eavt_same_e arr !i !j
          else (
            let sub = Array.sub arr !i run_len in
            Array.stable_sort compare_eavt_same_e sub;
            Array.blit sub 0 arr !i run_len));
        i := !j
      done)
    else
      sort_array_if_needed compare_eavt_datom arr

let add_datom_batch_to_indexes db datoms =
  let db = { db with avet_order = order_after_adds db.avet_order datoms } in
  match datoms with
  | [] -> db
  | [ datom ] ->
    let avet_index =
      if Schema.schema_attr_is_avet_accessible db.schema datom.a then
        PSet.add datom db.avet_index
      else
        db.avet_index
    in
    { db with
      eavt_index = PSet.add datom db.eavt_index
    ; aevt_index = PSet.add datom db.aevt_index
    ; avet_index
    ; max_datom_e = max db.max_datom_e datom.e
    ; aevt_by_attr = Hashtbl.create 0
    ; avet_by_attr = Hashtbl.create 0
    ; eavt_entity_memo = Hashtbl.create 0
    ; avet_scan_memo = Hashtbl.create 0
    }
  | _ ->
    (* A mixed attribute can compare cyclically. Preserve transaction order
       for its insertions, including after a cold restore with unknown kinds.
       Do not scan persisted pages to decide whether batching is safe. *)
    let needs_sequential attr =
      match Attr_map.find_opt attr db.avet_order.kinds with
      | Some Mixed -> true
      | Some _ -> false
      | None -> not db.avet_order.complete
    in
    let add_one set d = PSet.add d set in
    let all_arr = Array.of_list datoms in
    let n = Array.length all_arr in
    let max_datom_e = ref db.max_datom_e in
    let sort_directly () =
      let avet_count = ref 0 in
      for i = 0 to n - 1 do
        let d = Array.unsafe_get all_arr i in
        if d.e > !max_datom_e then max_datom_e := d.e;
        if Schema.schema_attr_is_avet_accessible db.schema d.a then incr avet_count
      done;
      let avet_index =
        let m = !avet_count in
        if m = 0 then db.avet_index
        else if m = 1 then
          let rec find_one i =
            let d = Array.unsafe_get all_arr i in
            if Schema.schema_attr_is_avet_accessible db.schema d.a then d
            else find_one (i + 1)
          in
          PSet.add (find_one 0) db.avet_index
        else (
          let avet_arr = Array.make m (Array.unsafe_get all_arr 0) in
          let w = ref 0 in
          for i = 0 to n - 1 do
            let d = Array.unsafe_get all_arr i in
            if Schema.schema_attr_is_avet_accessible db.schema d.a then (
              Array.unsafe_set avet_arr !w d;
              incr w)
          done;
          if Array.exists (fun d -> needs_sequential d.a) avet_arr then
            Array.fold_left add_one db.avet_index avet_arr
          else (
            sort_array_if_needed compare_avet_datom avet_arr;
            PSet.add_sorted_array avet_arr db.avet_index))
      in
      sort_eavt_array all_arr;
      let eavt_index = PSet.add_sorted_array all_arr db.eavt_index in
      sort_array_if_needed compare_aevt_datom all_arr;
      let aevt_index = PSet.add_sorted_array all_arr db.aevt_index in
      { db with
        eavt_index
      ; aevt_index
      ; avet_index
      ; max_datom_e = !max_datom_e
      ; aevt_by_attr = Hashtbl.create 0
      ; avet_by_attr = Hashtbl.create 0
      ; eavt_entity_memo = Hashtbl.create 0
      ; avet_scan_memo = Hashtbl.create 0
      }
    in
    if n < 256 then sort_directly ()
    else (
      (* Bucket by attribute name so AEVT/AVET sorting compares each distinct
         attribute name only once and never re-compares attributes inside
         per-bucket sorts. *)
      let counts : (attr, int ref * bool) Hashtbl.t = Hashtbl.create 32 in
      let attrs_rev = ref [] in
      let avet_total = ref 0 in
      for i = 0 to n - 1 do
        let d = Array.unsafe_get all_arr i in
        if d.e > !max_datom_e then max_datom_e := d.e;
        match Hashtbl.find_opt counts d.a with
        | Some (cnt, is_avet) ->
          incr cnt;
          if is_avet then incr avet_total
        | None ->
          let is_avet = Schema.schema_attr_is_avet_accessible db.schema d.a in
          Hashtbl.add counts d.a (ref 1, is_avet);
          attrs_rev := d.a :: !attrs_rev;
          if is_avet then incr avet_total
      done;
      let sorted_attrs = Array.of_list !attrs_rev in
      Array.sort Util.compare_attr sorted_attrs;
      let n_attrs = Array.length sorted_attrs in
      (* Distinct strings such as "a" and "/a" can compare equal. Their
         datoms must interleave by entity and value, even on a bucket sort. *)
      let rec tied_attrs i =
        i < n_attrs
        && (Util.compare_attr sorted_attrs.(i - 1) sorted_attrs.(i) = 0 || tied_attrs (i + 1))
      in
      if tied_attrs 1 then sort_directly ()
      else
      let aevt_starts = Array.make n_attrs 0 in
      let aevt_lens = Array.make n_attrs 0 in
      let aevt_cursors = Array.make n_attrs 0 in
      let avet_buckets = Array.make n_attrs [||] in
      let avet_cursors = Array.make n_attrs 0 in
      let attr_slot : (attr, int) Hashtbl.t = Hashtbl.create (n_attrs * 2) in
      let dummy = Array.unsafe_get all_arr 0 in
      let offset = ref 0 in
      for idx = 0 to n_attrs - 1 do
        let attr = Array.unsafe_get sorted_attrs idx in
        let cnt_ref, is_avet = Hashtbl.find counts attr in
        let len = !cnt_ref in
        Hashtbl.add attr_slot attr idx;
        Array.unsafe_set aevt_starts idx !offset;
        Array.unsafe_set aevt_lens idx len;
        Array.unsafe_set aevt_cursors idx !offset;
        offset := !offset + len;
        if is_avet then Array.unsafe_set avet_buckets idx (Array.make len dummy)
      done;
      let aevt_arr = Array.make n dummy in
      for i = 0 to n - 1 do
        let d = Array.unsafe_get all_arr i in
        let idx = Hashtbl.find attr_slot d.a in
        let pos = Array.unsafe_get aevt_cursors idx in
        Array.unsafe_set aevt_arr pos d;
        Array.unsafe_set aevt_cursors idx (pos + 1);
        let ab = Array.unsafe_get avet_buckets idx in
        if Array.length ab > 0 then (
          let apos = Array.unsafe_get avet_cursors idx in
          Array.unsafe_set ab apos d;
          Array.unsafe_set avet_cursors idx (apos + 1))
      done;
      for idx = 0 to n_attrs - 1 do
        let start = Array.unsafe_get aevt_starts idx in
        let len = Array.unsafe_get aevt_lens idx in
        if not (array_range_is_sorted compare_aevt_same_a aevt_arr start len) then (
          let sub = Array.sub aevt_arr start len in
          Array.stable_sort compare_aevt_same_a sub;
          Array.blit sub 0 aevt_arr start len)
      done;
      let avet_index =
        let m = !avet_total in
        if m = 0 then db.avet_index
        else (
          let avet_arr = Array.make m dummy in
          let sequential = ref db.avet_index in
          let w = ref 0 in
          for idx = 0 to n_attrs - 1 do
            let ab = Array.unsafe_get avet_buckets idx in
            let len = Array.length ab in
            if len > 0 then
              if needs_sequential sorted_attrs.(idx) then
                sequential := Array.fold_left add_one !sequential ab
              else (
                sort_array_if_needed compare_avet_same_a ab;
                Array.blit ab 0 avet_arr !w len;
                w := !w + len)
          done;
          if !w = 0 then !sequential
          else
            let batch = if !w = m then avet_arr else Array.sub avet_arr 0 !w in
            PSet.add_sorted_array batch !sequential)
      in
      let aevt_index = PSet.add_sorted_array aevt_arr db.aevt_index in
      sort_eavt_array all_arr;
      let eavt_index = PSet.add_sorted_array all_arr db.eavt_index in
      { db with
        eavt_index
      ; aevt_index
      ; avet_index
      ; max_datom_e = !max_datom_e
      ; aevt_by_attr = Hashtbl.create 0
      ; avet_by_attr = Hashtbl.create 0
      ; eavt_entity_memo = Hashtbl.create 0
      ; avet_scan_memo = Hashtbl.create 0
      })

let refresh_indexes_with_added_datoms db added_datoms =
  add_datom_batch_to_indexes db added_datoms

let find_active_datom_by_fact_in db eavt_index datom =
  let bound = { datom with tx = tx0; added = true } in
  let compare_to_fact left right =
    let cmp = compare left.e right.e in
    if cmp <> 0 then cmp
    else
      let cmp = Util.compare_attr left.a right.a in
      if cmp <> 0 then cmp else Util.compare_value left.v right.v
  in
  let cmp left right =
    if right == bound then
      compare_to_fact left right
    else if left == bound then
      -(compare_to_fact right left)
    else
      Util.compare_datom Eavt left right
  in
  let duplicate_matches =
    if db.duplicate_datoms = [] then []
    else
      Option.value (Hashtbl.find_opt db.duplicate_eavt_by_entity datom.e) ~default:[]
      |> List.filter (fun active -> active.a = datom.a && value_equal active.v datom.v)
  in
  let primary =
    PSet.slice ~from_:bound ~to_:bound ~cmp eavt_index
    |> List.filter (fun d -> d.a = datom.a)
  in
  match primary @ duplicate_matches with
  | [] -> None
  | first :: rest ->
    Some
      (List.fold_left
         (fun best d -> if Util.compare_datom Eavt d best < 0 then d else best)
         first
         rest)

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
  match tx_data with
  | [] -> db
  | _ when List.for_all (fun d -> d.added) tx_data ->
    add_datom_batch_to_indexes db tx_data
  | _ ->
    let order = copy_order db.avet_order in
    let eavt, aevt, avet, max_datom_e, removed_actives =
      List.fold_left
        (fun (eavt, aevt, avet, max_e, removed) datom ->
          if datom.added then
            let avet =
              if Schema.schema_attr_is_avet_accessible db.schema datom.a then (
                note_add order datom;
                PSet.add datom avet)
              else avet
            in
            PSet.add datom eavt, PSet.add datom aevt, avet, max max_e datom.e, removed
          else
            match find_active_datom_by_fact_in db eavt datom with
            | None -> eavt, aevt, avet, max_e, removed
            | Some active ->
              (* The fact may have been indexed under a previous schema. *)
              let avet = remove_avet order active avet in
              PSet.remove active eavt, PSet.remove active aevt, avet, max_e, active :: removed)
        (db.eavt_index, db.aevt_index, db.avet_index, db.max_datom_e, [])
        tx_data
    in
    let db =
      { (with_fresh_scan_memos db) with
        avet_order = order
      ; eavt_index = eavt
      ; aevt_index = aevt
      ; avet_index = avet
      ; max_datom_e
      }
    in
    remove_facts_from_duplicate_tables db removed_actives

let with_datoms db datoms =
  set_indexes_from_datoms db datoms

let empty_db context ?(schema = []) ?storage () =
  let schema = Schema.validate_schema schema in
  { db_uid = context.next_db_uid ()
  ; avet_order = avet_order ~complete:true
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
  ; storage_snapshot = None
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
  ; avet_order = avet_order ~complete:true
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
  ; storage_snapshot = None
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

let primary_attr_datoms db index attr =
  let attr_prefix_datoms index index_set =
    let bound = datom ~e:0 ~a:attr ~v:Nil () in
    let compare_prefix left right = Util.compare_attr left.a right.a in
    let cmp left right =
      if right == bound then compare_prefix left right
      else if left == bound then -compare_prefix right left
      else Util.compare_datom index left right
    in
    PSet.slice ~from_:bound ~to_:bound ~cmp index_set
  in
  match index with
  | Aevt ->
    (match Hashtbl.find_opt db.aevt_by_attr attr with
     | Some datoms -> datoms
     | None ->
       let datoms = attr_prefix_datoms Aevt db.aevt_index in
       Hashtbl.replace db.aevt_by_attr attr datoms;
       datoms)
  | Avet ->
    (match Hashtbl.find_opt db.avet_by_attr attr with
     | Some datoms -> datoms
     | None ->
       let datoms = attr_prefix_datoms Avet db.avet_index in
       Hashtbl.replace db.avet_by_attr attr datoms;
       datoms)
  | Eavt -> PSet.to_list db.eavt_index

let duplicate_prefix_datoms db index e a =
  match index, e, a with
  | Eavt, Some entity_id, _ -> Option.value (Hashtbl.find_opt db.duplicate_eavt_by_entity entity_id) ~default:[]
  | (Aevt | Avet), _, Some attr -> duplicate_attr_datoms db index attr
  | _ -> duplicate_index_datoms db index

let exact_sorted_slice cmp bound datoms =
  let rec drop_before = function
    | datom :: rest when cmp datom bound < 0 -> drop_before rest
    | datoms -> take_equal [] datoms
  and take_equal acc = function
    | datom :: rest when cmp datom bound = 0 -> take_equal (datom :: acc) rest
    | _ -> List.rev acc
  in
  drop_before datoms

let raw_index_datoms_list db index =
  merge_sorted_datoms index (stored_index db index |> PSet.to_list) (duplicate_index_datoms db index)

let visible_index_datoms db index =
  let datoms = raw_index_datoms_list db index in
  match db.filter_pred with
  | None -> datoms
  | Some pred -> List.filter pred datoms

let index_datoms_seq db index =
  match db.duplicate_datoms with
  | [] -> stored_index db index |> PSet.seq |> PSet.to_seq
  | _ -> raw_index_datoms_list db index |> List.to_seq

let reverse_index_datoms_seq db index =
  match db.duplicate_datoms with
  | [] -> stored_index db index |> PSet.rslice_seq |> PSet.to_seq
  | _ ->
    let indexed = stored_index db index |> PSet.rslice_seq |> PSet.to_seq in
    let duplicates = duplicate_index_datoms db index |> List.rev |> List.to_seq in
    merge_sorted_datom_seqs
      (fun left right -> Util.compare_datom index right left)
      indexed
      duplicates

let apply_filter_pred db seq =
  match db.filter_pred with
  | None -> seq
  | Some pred -> Seq.filter pred seq

let matches maybe expected =
  match maybe with
  | None -> true
  | Some actual -> actual = expected

let values_compare_equal compare_value actual expected =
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
  | _ -> compare_value actual expected = 0

let matches_value context maybe expected =
  match maybe with
  | None -> true
  | Some actual -> values_compare_equal context.compare_value actual expected

type bound_fields =
  { bound_e : bool
  ; bound_a : bool
  ; bound_v : bool
  ; bound_tx : bool
  }

let bound_datom ?(e = 0) ?(a = "") ?(v = Nil) ?(tx = tx0) () =
  { e; a; v; tx; added = true }

let first_nonzero4 first second third fourth =
  if first <> 0 then first
  else if second <> 0 then second
  else if third <> 0 then third
  else fourth

let compare_bound_e fields left right =
  if fields.bound_e then compare left.e right.e else 0

let compare_bound_a fields left right =
  if fields.bound_a then Util.compare_attr left.a right.a else 0

let compare_bound_v context fields left right =
  if fields.bound_v then context.compare_value left.v right.v else 0

let compare_bound_tx fields left right =
  if fields.bound_tx then compare left.tx right.tx else 0

let compare_bound_fields context fields left right = function
  | Eavt ->
    let cmp = compare_bound_e fields left right in
    if cmp <> 0 then cmp else
    let cmp = compare_bound_a fields left right in
    if cmp <> 0 then cmp else
    let cmp = compare_bound_v context fields left right in
    if cmp <> 0 then cmp else compare_bound_tx fields left right
  | Aevt ->
    let cmp = compare_bound_a fields left right in
    if cmp <> 0 then cmp else
    let cmp = compare_bound_e fields left right in
    if cmp <> 0 then cmp else
    let cmp = compare_bound_v context fields left right in
    if cmp <> 0 then cmp else compare_bound_tx fields left right
  | Avet ->
    let cmp = compare_bound_a fields left right in
    if cmp <> 0 then cmp else
    let cmp = compare_bound_v context fields left right in
    if cmp <> 0 then cmp else
    let cmp = compare_bound_e fields left right in
    if cmp <> 0 then cmp else compare_bound_tx fields left right

let slice_cmp context index from_bound from_fields to_bound to_fields left right =
  if right == from_bound then
    compare_bound_fields context from_fields left right index
  else if left == from_bound then
    -compare_bound_fields context from_fields right left index
  else if right == to_bound then
    compare_bound_fields context to_fields left right index
  else if left == to_bound then
    -compare_bound_fields context to_fields right left index
  else
    Util.compare_datom index left right

let compare_single_field_prefix_bound index left right =
  match index with
  | Eavt -> compare left.e right.e
  | Aevt | Avet -> Util.compare_attr left.a right.a

let single_field_prefix_cmp index bound left right =
  if right == bound then
    compare_single_field_prefix_bound index left right
  else if left == bound then
    -compare_single_field_prefix_bound index right left
  else
    Util.compare_datom index left right

let exact_prefix_slice_cmp context index bound bound_fields =
  match index, bound_fields with
  | Eavt, { bound_e = true; bound_a = false; bound_v = false; bound_tx = false }
  | Aevt, { bound_e = false; bound_a = true; bound_v = false; bound_tx = false }
  | Avet, { bound_e = false; bound_a = true; bound_v = false; bound_tx = false } ->
    single_field_prefix_cmp index bound
  | _ -> slice_cmp context index bound bound_fields bound bound_fields

let fields ?(e = false) ?(a = false) ?(v = false) ?(tx = false) () =
  { bound_e = e; bound_a = a; bound_v = v; bound_tx = tx }

let exact_prefix_bound index e a v tx =
  match index with
  | Eavt ->
    (match e, a, v, tx with
     | Some e, None, None, None ->
       Some (bound_datom ~e (), fields ~e:true ())
     | Some e, Some a, None, None ->
       Some (bound_datom ~e ~a (), fields ~e:true ~a:true ())
     | Some e, Some a, Some v, None ->
       Some (bound_datom ~e ~a ~v (), fields ~e:true ~a:true ~v:true ())
     | Some e, Some a, Some v, Some tx ->
       Some (bound_datom ~e ~a ~v ~tx (), fields ~e:true ~a:true ~v:true ~tx:true ())
     | _ -> None)
  | Aevt ->
    (match a, e, v, tx with
     | Some a, None, None, None ->
       Some (bound_datom ~a (), fields ~a:true ())
     | Some a, Some e, None, None ->
       Some (bound_datom ~e ~a (), fields ~e:true ~a:true ())
     | Some a, Some e, Some v, None ->
       Some (bound_datom ~e ~a ~v (), fields ~e:true ~a:true ~v:true ())
     | Some a, Some e, Some v, Some tx ->
       Some (bound_datom ~e ~a ~v ~tx (), fields ~e:true ~a:true ~v:true ~tx:true ())
     | _ -> None)
  | Avet ->
    (match a, v, e, tx with
     | Some a, None, None, None ->
       Some (bound_datom ~a (), fields ~a:true ())
     | Some a, Some v, None, None ->
       Some (bound_datom ~a ~v (), fields ~a:true ~v:true ())
     | Some a, Some v, Some e, None ->
       Some (bound_datom ~e ~a ~v (), fields ~e:true ~a:true ~v:true ())
     | Some a, Some v, Some e, Some tx ->
       Some (bound_datom ~e ~a ~v ~tx (), fields ~e:true ~a:true ~v:true ~tx:true ())
     | _ -> None)

(* Upstream `-rseek-datoms` bounds the reverse slice at the *end* of the
   matched component range: missing e/tx components default to emax/txmax
   while missing a/v components act as wildcards (cmp returns 0 for nil).
   Reusing [bound_datom] defaults (e = 0, tx = tx0) would instead position
   the bound at the *start* of the range. *)
let rseek_prefix_bound e a v tx =
  let emax = max_int in
  let txmax = max_int in
  Some
    ( bound_datom
        ~e:(Option.value e ~default:emax)
        ~a:(Option.value a ~default:"")
        ~v:(Option.value v ~default:Nil)
        ~tx:(Option.value tx ~default:txmax)
        ()
    , fields ~e:true ~a:(Option.is_some a) ~v:(Option.is_some v) ~tx:true () )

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

let memoized_entity_scan context db eid =
  match exact_prefix_bound Eavt (Some eid) None None None with
  | None -> Seq.empty
  | Some (entity_bound, entity_fields) ->
      let entity_cmp = exact_prefix_slice_cmp context Eavt entity_bound entity_fields in
      let scan () =
        PSet.slice_seq ~from_:entity_bound ~to_:entity_bound ~cmp:entity_cmp (stored_index db Eavt)
        |> PSet.to_seq
      in
      memoized_scan db.eavt_entity_memo eid scan

(* Same per-db memoization for exact (attr, value) Avet seeks: reverse-ref
   and reaction lookups repeat the same bounded scan many times within a
   page render. *)
let memoized_avet_scan context db attr value =
  let key = (attr, value) in
  match exact_prefix_bound Avet None (Some attr) (Some value) None with
  | None -> Seq.empty
  | Some (scan_bound, scan_fields) ->
      let scan_cmp = exact_prefix_slice_cmp context Avet scan_bound scan_fields in
      let scan () =
        PSet.slice_seq ~from_:scan_bound ~to_:scan_bound ~cmp:scan_cmp (stored_index db Avet)
        |> PSet.to_seq
      in
      memoized_scan db.avet_scan_memo key scan

(* Cross-type equality (including inside vectors) can interrupt value
   ordering. Seek the contiguous entity/attribute range, then test the
   full bound, including the transaction when supplied. *)
let eavt_attribute_slice context db bound =
  let by_attr = exact_prefix_slice_cmp context Eavt bound (fields ~e:true ~a:true ()) in
  PSet.slice_seq ~from_:bound ~to_:bound ~cmp:by_attr (stored_index db Eavt)

let entity_attr_datoms db entity_id attr =
  let bound = { e = entity_id; a = attr; v = Nil; tx = tx0; added = true } in
  let cmp left right =
    if right == bound then (
      let c = compare left.e right.e in
      if c <> 0 then c else Util.compare_attr left.a right.a)
    else if left == bound then (
      let c = compare right.e left.e in
      if c <> 0 then -c else -Util.compare_attr right.a left.a)
    else
      Util.compare_datom Eavt left right
  in
  let primary =
    PSet.slice ~from_:bound ~to_:bound ~cmp db.eavt_index
    |> List.filter (fun d -> d.a = attr)
  in
  let merged =
    if db.duplicate_datoms = [] then primary
    else
      let dups =
        Option.value (Hashtbl.find_opt db.duplicate_eavt_by_entity entity_id) ~default:[]
        |> List.filter (fun d -> d.a = attr)
      in
      if dups = [] then primary else merge_sorted_datoms Eavt primary dups
  in
  match db.filter_pred with
  | None -> merged
  | Some pred -> List.filter pred merged

let exact_eavt_values context db bound cmp =
  eavt_attribute_slice context db bound
  |> PSet.to_seq
  |> Seq.filter (fun datom -> cmp datom bound = 0)

let exact_prefix_datoms context db index e a v tx =
  match exact_prefix_bound index e a v tx with
  | None -> None
  | Some (bound, bound_fields) ->
    (match index, e, a, v, tx with
     | Avet, _, Some attr, Some value, _ when avet_needs_filter db attr value ->
       let matches = mixed_avet_matches db attr value in
       let duplicates = duplicate_attr_datoms db Avet attr
         |> List.filter (fun d -> Util.compare_value d.v value = 0) in
       Some (List.to_seq (merge_sorted_datoms Avet matches duplicates))
     | (Aevt | Avet), None, Some attr, None, None when db.duplicate_datoms <> [] ->
       let indexed = primary_attr_datoms db index attr in
       let duplicates = duplicate_attr_datoms db index attr in
       Some (merge_sorted_datom_seqs (Util.compare_datom index) (List.to_seq indexed) (List.to_seq duplicates))
     | _ ->
       let cmp = exact_prefix_slice_cmp context index bound bound_fields in
       (match index, a, db.duplicate_datoms with
        | (Aevt | Avet), Some attr, _ :: _ ->
          let indexed = primary_attr_datoms db index attr |> exact_sorted_slice cmp bound in
          let duplicates = duplicate_prefix_datoms db index e a |> exact_sorted_slice cmp bound in
          Some (merge_sorted_datom_seqs (Util.compare_datom index) (List.to_seq indexed) (List.to_seq duplicates))
        | _ ->
          let stored_slice () =
            match index, e, a, v, tx with
            | Eavt, Some _, Some _, Some _, _ ->
              exact_eavt_values context db bound cmp
            | Eavt, Some eid, None, _, _ ->
              memoized_entity_scan context db eid
              |> Seq.filter (fun datom -> cmp datom bound = 0)
            | Avet, None, Some attr, Some value, None ->
              memoized_avet_scan context db attr value
            | _ ->
              (PSet.slice_seq ~from_:bound ~to_:bound ~cmp (stored_index db index)) |> PSet.to_seq
          in
          (match db.duplicate_datoms with
           | [] -> Some (stored_slice ())
           | _ ->
             let indexed = stored_slice () in
             let duplicates = duplicate_prefix_datoms db index e a in
             let duplicates =
               match index, v with
               | Eavt, Some _ -> List.filter (fun datom -> cmp datom bound = 0) duplicates
               | _ -> exact_sorted_slice cmp bound duplicates
             in
             Some (merge_sorted_datom_seqs (Util.compare_datom index) indexed (List.to_seq duplicates)))))

let exact_prefix_datoms_list context db index e a v tx =
  match exact_prefix_bound index e a v tx with
  | None -> None
  | Some (bound, bound_fields) ->
    let cmp = exact_prefix_slice_cmp context index bound bound_fields in
    (match db.duplicate_datoms with
     | [] when index = Avet && bound_fields.bound_v && avet_needs_filter db bound.a bound.v ->
       Some (mixed_avet_matches db bound.a bound.v)
     | [] ->
       (match index, e, a, v, tx with
        | Eavt, Some _, Some _, Some _, _ ->
          Some (exact_eavt_values context db bound cmp |> List.of_seq)
        | Eavt, Some eid, None, _, _ ->
          (match Hashtbl.find_opt db.eavt_entity_memo eid with
           | Some (Scan_cached datoms) ->
             Some (List.filter (fun datom -> cmp datom bound = 0) datoms)
           | Some Scan_large ->
             Some (PSet.slice ~from_:bound ~to_:bound ~cmp (stored_index db Eavt))
           | _ ->
             Some
               (memoized_entity_scan context db eid
                |> Seq.filter (fun datom -> cmp datom bound = 0)
                |> List.of_seq))
        | Avet, None, Some attr, Some value, None ->
          (match Hashtbl.find_opt db.avet_scan_memo (attr, value) with
           | Some (Scan_cached datoms) -> Some datoms
           | Some Scan_large ->
             Some (PSet.slice ~from_:bound ~to_:bound ~cmp (stored_index db Avet))
           | _ ->
             Some (memoized_avet_scan context db attr value |> List.of_seq))
        | _ ->
          Some (PSet.slice ~from_:bound ~to_:bound ~cmp (stored_index db index)))
     | _ ->
       exact_prefix_datoms context db index e a v tx
       |> Option.map List.of_seq)

let lower_prefix_datoms context db index e a v tx =
  match exact_prefix_bound index e a v tx with
  | None -> None
  | Some (bound, bound_fields) ->
    let cmp = slice_cmp context index bound bound_fields bound bound_fields in
    let indexed =
      match index, e, a, v, tx with
      | (Aevt | Avet), None, Some attr, None, None when db.duplicate_datoms <> [] ->
        primary_attr_datoms db index attr
        |> List.filter (fun datom -> cmp datom bound >= 0)
        |> List.to_seq
      | _ -> (PSet.slice_seq ~from_:bound ~cmp (stored_index db index)) |> PSet.to_seq
    in
    (match db.duplicate_datoms with
     | [] -> Some indexed
     | _ ->
       let duplicates = duplicate_prefix_datoms db index e a |> List.filter (fun datom -> cmp datom bound >= 0) in
       Some (merge_sorted_datom_seqs (Util.compare_datom index) indexed (List.to_seq duplicates)))

let reverse_upper_prefix_datoms context db index e a v tx =
  match rseek_prefix_bound e a v tx with
  | None -> None
  | Some (bound, bound_fields) ->
    let cmp = slice_cmp context index bound bound_fields bound bound_fields in
    let indexed =
      match index, e, a, v, tx with
      | (Aevt | Avet), None, Some attr, None, None when db.duplicate_datoms <> [] ->
        primary_attr_datoms db index attr
        |> List.filter (fun datom -> cmp datom bound <= 0)
        |> List.rev
        |> List.to_seq
      | _ -> PSet.rslice_seq ~from_:bound ~cmp (stored_index db index) |> PSet.to_seq
    in
    (match db.duplicate_datoms with
     | [] -> Some indexed
     | _ ->
       let duplicates = duplicate_prefix_datoms db index e a |> List.filter (fun datom -> cmp datom bound <= 0) |> List.rev in
       Some
         (merge_sorted_datom_seqs
            (fun left right -> Util.compare_datom index right left)
            indexed
            (List.to_seq duplicates)))

let avet_range_datoms context db attr start stop =
  let from_bound =
    match start with
    | Some value -> bound_datom ~a:attr ~v:value ()
    | None -> bound_datom ~a:attr ()
  in
  let from_fields =
    match start with
    | Some _ -> fields ~a:true ~v:true ()
    | None -> fields ~a:true ()
  in
  let to_bound =
    match stop with
    | Some value -> bound_datom ~a:attr ~v:value ()
    | None -> bound_datom ~a:attr ()
  in
  let to_fields =
    match stop with
    | Some _ -> fields ~a:true ~v:true ()
    | None -> fields ~a:true ()
  in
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
  let indexed =
    match db.duplicate_datoms with
    | [] ->
      let cmp = slice_cmp context Avet from_bound from_fields to_bound to_fields in
      PSet.slice_seq ~from_:from_bound ~to_:to_bound ~cmp db.avet_index |> PSet.to_seq
    | _ ->
      primary_attr_datoms db Avet attr
      |> List.filter (fun datom -> lower_matches datom && upper_matches datom)
      |> List.to_seq
  in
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
  let exact_attr_prefix =
    match index, e, a, v, tx with
    | Aevt, None, Some _, None, None -> exact
    | _ -> false
  in
  let datoms = Query_timeout.scan datoms in
  let datoms =
    if exact_attr_prefix || (e, a, v, tx) = (None, None, None, None) then
      datoms
    else
      datoms
      |> Seq.filter (fun d -> matches e d.e && matches a d.a && matches_value context v d.v && matches tx d.tx)
  in
  apply_filter_pred db datoms

let datoms context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  search_datoms context db index ?e ?a ?v ?tx ()

let fold_index_datoms f init context db index e a v tx =
  let v = resolved_value_option_for_optional_attr context db a v in
  let prefix_v, prefix_tx =
    match index, e, a, v with
    | Aevt, None, Some _, Some _ -> None, None
    | _ -> v, tx
  in
  let exact_attr_prefix =
    match index, e, a, v, tx with
    | Aevt, None, Some _, None, None -> true
    | _ -> false
  in
  let visible =
    match db.filter_pred with
    | None -> f
    | Some pred -> fun acc datom -> if pred datom then f acc datom else acc
  in
  let fold_matching acc datom =
    if matches e datom.e && matches a datom.a && matches_value context v datom.v && matches tx datom.tx then
      visible acc datom
    else
      acc
  in
  match db.duplicate_datoms, exact_prefix_bound index e a prefix_v prefix_tx with
  | [], Some (bound, bound_fields) when index = Avet && bound_fields.bound_v
                                      && avet_needs_filter db bound.a bound.v ->
    List.fold_left (Query_timeout.fold fold_matching) init (mixed_avet_matches db bound.a bound.v)
  | [], Some (bound, bound_fields) ->
    let seq =
      if index = Eavt && bound_fields.bound_v then
        eavt_attribute_slice context db bound
      else
        let cmp = exact_prefix_slice_cmp context index bound bound_fields in
        PSet.slice_seq ~from_:bound ~to_:bound ~cmp (stored_index db index)
    in
    let fold = if exact_attr_prefix then visible else fold_matching in
    PSet.fold_seq (Query_timeout.fold fold) init seq
  | [], None when (e, a, v, tx) = (None, None, None, None) ->
    PSet.fold (Query_timeout.fold visible) init (stored_index db index)
  | _ ->
    search_datoms context db index ?e ?a ?v ?tx () |> Seq.fold_left f init

(* A streaming fold can reuse a complete scan populated by datoms, but
   walking a graph must not add a memo entry for each entity visited. *)
let fold_datoms f init context db index ?e ?a ?v ?tx () =
  validate_index_access context db index a;
  match db.duplicate_datoms, index, e, a, v, tx with
  | [], Eavt, Some eid, None, None, None ->
    (match Hashtbl.find_opt db.eavt_entity_memo eid with
     | Some (Scan_cached rows) ->
       let visible =
         match db.filter_pred with
         | None -> f
         | Some pred -> fun acc row -> if pred row then f acc row else acc
       in
       List.fold_left (Query_timeout.fold visible) init rows
     | _ -> fold_index_datoms f init context db index e a v tx)
  | _ -> fold_index_datoms f init context db index e a v tx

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
  let exact_attr_prefix =
    match index, e, a, v, tx with
    | Aevt, None, Some _, None, None -> exact
    | _ -> false
  in
  let datoms =
    if exact_attr_prefix || (e, a, v, tx) = (None, None, None, None) then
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
