open Datascript

let failf fmt = Printf.ksprintf failwith fmt

let one =
  { cardinality = One; unique = None; indexed = false; is_component = false
  ; no_history = false; doc = None; value_type = None; tuple_attrs = None; tuple_types = None }

let ref_one = { one with value_type = Some RefType }
let unique_identity = { one with unique = Some Identity; indexed = true }
let schema = [ "one", one; "friend", ref_one ]
let force_slow ops = ops @ [ Call (fun _ -> []) ]

let check label ops expect_t3 expect_facts =
  List.iter
    (fun (tag, ops) ->
      let report = transact (empty_db ~schema ()) ops in
      let t3 = match List.assoc_opt "-3" report.tempids with
        | Some e -> e | None -> failf "%s/%s: missing -3" label tag in
      if t3 <> expect_t3 then
        failf "%s/%s: upstream binds -3 to %d, got %d" label tag expect_t3 t3;
      let facts =
        datoms report.db_after Eavt ()
        |> List.of_seq
        |> List.map (fun d -> d.e, d.a)
        |> List.sort compare
      in
      if List.map fst facts <> expect_facts then
        failf "%s/%s: entity ids in facts %s differ from upstream %s"
          label tag
          (List.map string_of_int (List.map fst facts) |> String.concat ",")
          (List.map string_of_int expect_facts |> String.concat ","))
    [ "fast", ops; "slow", force_slow ops ]

let () =
  (* upstream-verified (npm, ref schema): the value-position tempid resolves
     before the op's own entity position advances max-eid, so on an empty db
     it allocates 1 and merges with the explicit entity 1 *)
  check "value-tempid-before-entity-advance"
    [ Add (Entity_id 1, "friend", Ref_to (Temp_id "-3"))
    ; Add (Temp_id "-3", "one", String "z")
    ]
    1 [ 1; 1 ];
  (* upstream-verified: a materialized explicit id raises the floor first *)
  check "explicit6-first"
    [ Add (Entity_id 6, "one", String "x")
    ; Add (Entity_id 1, "friend", Ref_to (Temp_id "-3"))
    ; Add (Temp_id "-3", "one", String "z")
    ]
    7 [ 1; 6; 7 ];
  (* strings are tempids upstream: a string in ref value position resolves as a
     tempid reference, merges, and does not error *)
  (let report =
     transact (empty_db ~schema:[ "friend", ref_one ] ())
       [ Add (Entity_id 1, "friend", Ref_to (Temp_id "Petr")) ]
   in
   (match List.assoc_opt "Petr" report.tempids with
    | Some 1 -> ()
    | _ -> failf "string tempid merge: expected Petr=1"));
  (* upstream chain ordering: within each op the value tempid allocates before
     the entity-position tempid — [[-1 friend -2] [-2 friend -3] [-3 one z]]
     binds -2=1, -1=2, -3=3 *)
  (let report =
     transact (empty_db ~schema ())
       [ Add (Temp_id "-1", "friend", Ref_to (Temp_id "-2"))
       ; Add (Temp_id "-2", "friend", Ref_to (Temp_id "-3"))
       ; Add (Temp_id "-3", "one", String "z")
       ]
   in
   let expect = [ "-2", 1; "-1", 2; "-3", 3 ] in
   List.iter
     (fun (k, v) ->
       match List.assoc_opt k report.tempids with
       | Some actual when actual = v -> ()
       | _ -> failf "chain ordering: expected %s=%d" k v)
     expect);
  (* a deferred op's discarded resolutions must not leak into value-tempid
     validation: the lookup target is defined later, the tentative allocation
     is rewound, and an explicit id pushes the real binding elsewhere *)
  (match
     try
       let report =
         transact (empty_db ~schema:[ "ident", unique_identity; "friend", ref_one; "one", one ] ())
           [ Add (Lookup_ref ("ident", String "idX"), "friend", Ref_to (Temp_id "t"))
           ; Add (Entity_id 100, "one", String "y")
           ; Entity { db_id = Some (Temp_id "t"); attrs = [ "one", One_value (String "x") ] }
           ; Entity { db_id = Some (Temp_id "u"); attrs = [ "ident", One_value (String "idX") ] }
           ]
       in
       ignore report;
       `Ok
     with Invalid_argument msg -> `Error msg
   with
   | `Ok -> ()
   | `Error msg -> failf "deferred value-tempid rollback: unexpected error: %s" msg);
  (* upsert retry does not reserve the ids of bindings carried into the
     retry: a value-only tempid's unmaterialized eid can be reallocated to a
     later fresh tempid, merging them — upstream binds both "st3" and -4 to
     the same entity and validation passes because that eid materializes *)
  (let report =
     transact
       (transact (empty_db ~schema:[ "ident", unique_identity; "friend", ref_one; "one", one; "num", one ] ())
          [ Entity { db_id = Some (Temp_id "-100"); attrs = [ "ident", One_value (String "id-a") ] } ]).db_after
       [ Add (Temp_id "-3", "friend", Ref_to (Temp_id "st3"))
       ; Entity { db_id = Some (Temp_id "-3"); attrs = [ "ident", One_value (String "id-a") ] }
       ; Entity { db_id = Some (Temp_id "-4"); attrs = [ "one", One_value (String "y") ] }
       ]
   in
   (match List.assoc_opt "st3" report.tempids, List.assoc_opt "-4" report.tempids with
    | Some a, Some b when a = b -> ()
    | a, b ->
      failf "retry collision: expected st3 and -4 at the same eid, got st3=%s -4=%s"
        (match a with Some n -> string_of_int n | None -> "none")
        (match b with Some n -> string_of_int n | None -> "none")));
  (* nested entity maps explode positionally like upstream: when a nested
     entity attr precedes the parent's first scalar attr, the nested entity
     allocates first and the parent's tempid is bound later — upstream binds
     -4 to 2 and the anonymous nested entity to 1 in this shape *)
  (let nested_y = { db_id = None; attrs = [ "one", One_value (String "y") ] } in
   let report =
     transact
       (empty_db ~schema:[ "friend", ref_one; "one", one ] ())
       [ Entity { db_id = Some (Temp_id "-4"); attrs = [ "friend", One_entity nested_y; "one", One_value (String "p") ] }
       ; Entity { db_id = Some (Temp_id "-2"); attrs = [ "one", One_value (String "z") ] }
       ]
   in
   (match List.assoc_opt "-4" report.tempids, List.assoc_opt "-2" report.tempids with
    | Some 2, Some 3 -> ()
    | a, b ->
      failf "nested-first ordering: expected -4:2 -2:3, got -4=%s -2=%s"
        (match a with Some n -> string_of_int n | None -> "none")
        (match b with Some n -> string_of_int n | None -> "none"));
   let datom_set =
     datoms report.db_after Eavt ()
     |> List.of_seq
     |> List.map (fun d -> d.e, d.a)
     |> List.sort compare
   in
   (match datom_set with
    | [ (1, "one"); (2, "friend"); (2, "one"); (3, "one") ] -> ()
    | other ->
      failf "nested-first datoms: expected nested at eid 1, got %s"
        (String.concat " " (List.map (fun (e, a) -> Printf.sprintf "%d|%s" e a) other))));
  (* when a scalar attr precedes the nested attr, the parent allocates
     first — matching upstream's positional stream order *)
  (let nested_y = { db_id = None; attrs = [ "one", One_value (String "y") ] } in
   let report =
     transact
       (empty_db ~schema:[ "friend", ref_one; "one", one ] ())
       [ Entity { db_id = Some (Temp_id "-4"); attrs = [ "one", One_value (String "p"); "friend", One_entity nested_y ] }
       ; Entity { db_id = Some (Temp_id "-2"); attrs = [ "one", One_value (String "z") ] }
       ]
   in
   match List.assoc_opt "-4" report.tempids, List.assoc_opt "-2" report.tempids with
   | Some 1, Some 3 -> ()
   | a, b ->
     failf "scalar-first ordering: expected -4:1 -2:3, got -4=%s -2=%s"
       (match a with Some n -> string_of_int n | None -> "none")
       (match b with Some n -> string_of_int n | None -> "none"));
  (* reverse scalar refs emit [:db/add v straight-a parent] upstream, so the
     parent occupies the value position and allocates before the reverse
     member — upstream binds -4:1 -5:2 in this shape *)
  (let report =
     transact
       (empty_db ~schema:[ "friend", ref_one; "one", one ] ())
       [ Entity { db_id = Some (Temp_id "-4"); attrs = [ "_friend", One_value (Ref_to (Temp_id "-5")); "one", One_value (String "p") ] } ]
   in
   match List.assoc_opt "-4" report.tempids, List.assoc_opt "-5" report.tempids with
   | Some 1, Some 2 -> ()
   | a, b ->
     failf "reverse scalar ordering: expected -4:1 -5:2, got -4=%s -5=%s"
       (match a with Some n -> string_of_int n | None -> "none")
       (match b with Some n -> string_of_int n | None -> "none"));
  (* collections explode into one db/add per member upstream: the first
     member's op allocates the parent before a fresh tempid member resolves
     — upstream binds -4:1 -6:2 in this shape *)
  (let report =
     transact
       (empty_db ~schema:[ "manyref", { ref_one with cardinality = Many }; "one", one ] ())
       [ Entity { db_id = Some (Temp_id "-4"); attrs = [ "manyref", One_value (List [ Ref_to (Entity_id 9); Ref_to (Temp_id "-6") ]); "one", One_value (String "p") ] }
       ; Entity { db_id = Some (Entity_id 9); attrs = [ "one", One_value (String "x") ] }
       ; Entity { db_id = Some (Temp_id "-6"); attrs = [ "one", One_value (String "y") ] }
       ]
   in
   match List.assoc_opt "-4" report.tempids, List.assoc_opt "-6" report.tempids with
   | Some 1, Some 2 -> ()
   | a, b ->
     failf "collection interleaving: expected -4:1 -6:2, got -4=%s -6=%s"
       (match a with Some n -> string_of_int n | None -> "none")
       (match b with Some n -> string_of_int n | None -> "none"));
  (* explicit entity ids advance max-eid positionally at their first emitted
     op, not at entity level: a reverse-nested entity preceding the parent's
     first scalar attr allocates first — upstream binds -4:5 here *)
  (let nested_anon = { db_id = None; attrs = [ "one", One_value (String "y1") ] } in
   let report =
     transact
       (empty_db ~schema:[ "friend", ref_one; "one", one; "many", { one with cardinality = Many } ] ())
       [ Entity { db_id = Some (Entity_id 4); attrs = [ "_friend", One_entity nested_anon; "one", One_value (String "y1"); "many", One_value (Int64 4L) ] }
       ; Add (Temp_id "-4", "many", Int64 6L)
       ]
   in
   (match List.assoc_opt "-4" report.tempids with
    | Some 5 -> ()
    | other ->
      failf "explicit positional advance: expected -4:5, got %s"
        (match other with Some n -> string_of_int n | None -> "none")));
  print_endline "fix_wave3_tx ok"

(* seed-71: upstream assigns anonymous entity maps synthetic tempids in a
   pre-pass (assoc-auto-tempids), so their bindings are carried across upsert
   retries instead of being re-allocated on the replay — where the fresh
   allocation could collide with a carried value-position tempid binding and
   merge the two entities *)
let () =
  let many = { one with cardinality = Many } in
  let schema71 = [ "ident", unique_identity; "friend", ref_one; "one", one; "many", many; "num", one ] in
  let preload () =
    (transact (empty_db ~schema:schema71 ())
       [ Entity { db_id = Some (Temp_id "-100"); attrs = [ "ident", One_value (String "id-a") ] }
       ; Entity { db_id = Some (Temp_id "-101"); attrs = [ "ident", One_value (String "id-b") ] }
       ; Entity { db_id = Some (Temp_id "-102"); attrs = [ "ident", One_value (String "id-c") ] } ]).db_after
  in
  let ops71 tail =
    let nested = { db_id = None; attrs = [ "one", One_value (String "y0") ] } in
    [ Retract (Entity_id 1, "num", None)
    ; Entity { db_id = Some (Temp_id "-1"); attrs = [ "many", One_value (Int64 3L) ] }
    ; Add (Entity_id 3, "friend", Ref_to (Entity_id 4))
    ; Entity { db_id = Some (Entity_id 2)
             ; attrs = [ "friend", One_value (Ref_to (Temp_id "-3"))
                       ; "many", One_value (Int64 1L)
                       ; "_friend", One_entity nested
                       ; "one", One_value (String "z0") ] }
    ; Add (Temp_id "-2", "num", Int64 21L)
    ; Entity { db_id = Some (Temp_id "-2"); attrs = [ "num", One_value (Int64 91L); "ident", One_value (String "id-c") ] }
    ; Add (Temp_id "-4", "friend", Ref_to (Temp_id "-3"))
    ] @ tail
  in
  (* upstream errors: the value-only -3 never materializes — the anonymous
     nested entity must NOT collide with its carried binding on the retry
     replay and thereby excuse the validation *)
  (try
     ignore (transact (preload ()) (ops71 []));
     failf "seed71: expected tempids-only-as-value error"
   with
   | Invalid_argument msg when String.sub msg 0 8 = "Tempids " -> ()
   | exn -> failf "seed71: unexpected error %s" (Printexc.to_string exn));
  (* upstream-verified (npm): materializing -3 binds -1:4, -3:5, -2:3, -4:7
     with the anonymous nested entity at the skipped eid 6 *)
  let report =
    transact (preload ()) (ops71 [ Add (Temp_id "-3", "one", String "mat") ])
  in
  (match List.assoc_opt "-4" report.tempids with
   | Some 7 -> ()
   | other -> failf "seed71 materialized: upstream binds -4 to 7, got %s"
       (match other with Some e -> string_of_int e | None -> "missing"));
  let nested_facts =
    datoms report.db_after Eavt ()
    |> List.of_seq
    |> List.filter (fun d -> d.e = 6)
    |> List.map (fun d -> d.a)
    |> List.sort compare
  in
  if nested_facts <> [ "friend"; "one" ] then
    failf "seed71 materialized: anonymous nested entity must live at eid 6, e6 attrs = %s"
      (String.concat "," nested_facts)

(* upstream-verified (npm): lookup vectors as collection members under a ref
   attribute resolve as lookup refs — they are not expanded as nested
   collections — and duplicate members dedupe to a single datom *)
let () =
  let uid = { one with unique = Some Identity; indexed = true } in
  let ref_many = { ref_one with cardinality = Many; indexed = true } in
  let schema_lv = [ "ident", uid; "friend", { ref_one with indexed = true }; "mfriend", ref_many; "one", one ] in
  let lv = Vector [ String "ident"; String "id-a" ] in
  let db0 =
    (transact (empty_db ~schema:schema_lv ())
       [ Entity { db_id = Some (Temp_id "-100"); attrs = [ "ident", One_value (String "id-a") ] } ]).db_after
  in
  let r =
    transact db0
      [ Entity { db_id = Some (Temp_id "-1"); attrs = [ "mfriend", One_value (Vector [ lv; lv ]) ] } ]
  in
  let mfriend_datoms =
    datoms r.db_after Eavt ()
    |> List.of_seq
    |> List.filter (fun d -> d.a = "mfriend")
  in
  (match mfriend_datoms with
   | [ d ] when d.e = 2 && d.v = Ref 1 -> ()
   | _ -> failf "lookup-vector members: expected single [2 mfriend 1], got %d datoms" (List.length mfriend_datoms));
  let r2 =
    transact db0
      [ Entity { db_id = Some (Temp_id "-1"); attrs = [ "friend", One_value lv ] } ]
  in
  (match datoms r2.db_after Eavt () |> List.of_seq |> List.filter (fun d -> d.a = "friend") with
   | [ d ] when d.v = Ref 1 -> ()
   | _ -> failf "lookup-vector single: expected friend resolving to entity 1")

(* upstream-verified (npm) maybe-wrap-multival semantics: collections under
   one-cardinality attributes are single literal values (a vector stays a
   vector), while nested maps in many-ref collections explode as independent
   stream ops interleaved positionally — first nested 1, parent 2, second
   nested 3 *)
let () =
  let ref_many = { ref_one with cardinality = Many; indexed = true } in
  let schema_mw = [ "friend", { ref_one with indexed = true }; "mfriend", ref_many; "one", one; "num", one ] in
  let r =
    transact (empty_db ~schema:schema_mw ())
      [ Entity { db_id = Some (Temp_id "-1"); attrs = [ "num", One_value (Vector [ Int64 1L; Int64 2L ]) ] } ]
  in
  (match datoms r.db_after Eavt () |> List.of_seq with
   | [ d ] when d.a = "num" && d.e = 1 -> ()
   | rows -> failf "one-cardinality vector: expected single literal num datom, got %d" (List.length rows));
  let n1 = { db_id = None; attrs = [ "num", One_value (Int64 5L) ] } in
  let n2 = { db_id = None; attrs = [ "num", One_value (Int64 6L) ] } in
  let r2 =
    transact (empty_db ~schema:schema_mw ())
      [ Entity { db_id = Some (Temp_id "-1"); attrs = [ "mfriend", Many_entities [ n1; n2 ] ] } ]
  in
  let facts =
    datoms r2.db_after Eavt ()
    |> List.of_seq
    |> List.map (fun d -> d.e, d.a)
    |> List.sort compare
  in
  if facts <> [ 1, "num"; 2, "mfriend"; 2, "mfriend"; 3, "num" ] then
    failf "many-coll-nested interleaving: upstream facts [1num 2mfriend 2mfriend 3num], got %s"
      (String.concat " " (List.map (fun (e, a) -> string_of_int e ^ a) facts))
