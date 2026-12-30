open Datascript

let failf fmt = Printf.ksprintf failwith fmt

let one =
  { cardinality = One
  ; unique = None
  ; indexed = false
  ; is_component = false
  ; no_history = false
  ; doc = None
  ; value_type = None
  ; tuple_attrs = None
  ; tuple_types = None
  }

let many = { one with cardinality = Many }
let unique_identity = { one with unique = Some Identity; indexed = true }
let ref_one = { one with value_type = Some RefType }
let ref_many = { many with value_type = Some RefType }

let schema =
  [ "one", one
  ; "many", many
  ; "ident", unique_identity
  ; "friend", ref_one
  ; "friends", ref_many
  ]

let force_slow ops = ops @ [ Call (fun _ -> []) ]

let datom_facts db =
  datoms db Eavt ()
  |> List.of_seq
  |> List.map (fun d -> d.e, d.a, d.v)
  |> List.sort compare

let assert_int label expected actual =
  if expected <> actual then failf "%s: expected %d, got %d" label expected actual

let assert_facts label expected actual =
  if expected <> actual then begin
    let show facts =
      facts
      |> List.map (fun (e, a, _) -> Printf.sprintf "(%d,%s)" e a)
      |> String.concat " "
    in
    failf "%s: expected facts [%s], got [%s]" label (show expected) (show actual)
  end

let tempid report name =
  match List.assoc_opt name report.tempids with
  | Some entity_id -> entity_id
  | None -> failf "missing tempid %s" name

let test_t7_explicit_id_is_not_preallocated () =
  let ops =
    [ Add (Temp_id "x", "one", String "x")
    ; Add (Entity_id 1, "many", String "y")
    ]
  in
  List.iter
    (fun (label, ops) ->
      let report = transact (empty_db ~schema ()) ops in
      assert_int (label ^ ": tempid x allocation") 1 (tempid report "x");
      assert_int (label ^ ": max-eid") 1 report.db_after.max_eid;
      assert_facts
        (label ^ ": both datoms belong to the same entity")
        [ 1, "many", String "y"; 1, "one", String "x" ]
        (datom_facts report.db_after))
    [ "fast", ops; "slow", force_slow ops ]

let test_t8_noop_retractions_do_not_advance_max_eid () =
  let check label ops =
    let report = transact (empty_db ~schema ()) ops in
    if report.tx_data <> [] then failf "%s: expected empty tx_data" label;
    assert_int (label ^ ": max-eid") 0 report.db_after.max_eid
  in
  check "retract entity" [ RetractEntity (Entity_id 6) ];
  check "retract exact value" [ Retract (Entity_id 6, "one", Some (String "x")) ];
  check "retract attribute" [ Retract (Entity_id 6, "one", None) ];
  check "retract exact value slow" (force_slow [ Retract (Entity_id 6, "one", Some (String "x")) ]);
  List.iter
    (fun (label, ops) ->
      let report = transact (empty_db ~schema ()) ops in
      assert_int (label ^ ": no-op retraction does not shift allocation") 1 (tempid report "x");
      assert_int (label ^ ": final max-eid") 1 report.db_after.max_eid)
    [ "fast", [ Retract (Entity_id 6, "one", None); Add (Temp_id "x", "one", String "x") ]
    ; "slow", force_slow [ Retract (Entity_id 6, "one", None); Add (Temp_id "x", "one", String "x") ]
    ]

let test_materialized_explicit_ids_advance_in_mention_order () =
  List.iter
    (fun (label, ops) ->
      let report = transact (empty_db ~schema ()) ops in
      assert_int (label ^ ": tempid follows a materialized explicit id") 7 (tempid report "x");
      assert_int (label ^ ": final max-eid") 7 report.db_after.max_eid)
    [ "fast", [ Add (Entity_id 6, "one", String "six"); Add (Temp_id "x", "one", String "x") ]
    ; "slow", force_slow [ Add (Entity_id 6, "one", String "six"); Add (Temp_id "x", "one", String "x") ]
    ]

let test_t9_upsert_retry_discards_provisional_allocation () =
  let db0 =
    (transact (empty_db ~schema ()) [ Add (Entity_id 1, "ident", String "id0") ]).db_after
  in
  let ops =
    [ Add (Temp_id "x", "one", String "x")
    ; Add (Temp_id "x", "ident", String "id0")
    ]
  in
  List.iter
    (fun (label, ops) ->
      let report = transact db0 ops in
      assert_int (label ^ ": upserted tempid") 1 (tempid report "x");
      assert_int (label ^ ": max-eid after retried upsert") 1 report.db_after.max_eid;
      assert_facts
        (label ^ ": facts merge onto the existing entity")
        [ 1, "ident", String "id0"; 1, "one", String "x" ]
        (datom_facts report.db_after);
      let next =
        transact report.db_after [ Add (Temp_id "fresh", "one", String "fresh") ]
      in
      assert_int (label ^ ": next fresh tempid") 2 (tempid next "fresh"))
    [ "direct", ops; "forced slow", force_slow ops ]

let test_t9_retry_preserves_prior_bindings_like_upstream () =
  let db0 =
    (transact (empty_db ~schema ()) [ Add (Entity_id 1, "ident", String "id0") ]).db_after
  in
  let check label ops expected_max expected_bindings =
    List.iter
      (fun (path, ops) ->
        let report = transact db0 ops in
        assert_int (label ^ "/" ^ path ^ ": max-eid") expected_max report.db_after.max_eid;
        List.iter
          (fun (name, expected) ->
            assert_int
              (label ^ "/" ^ path ^ ": tempid " ^ name)
              expected
              (tempid report name))
          expected_bindings)
      [ "direct", ops; "forced slow", force_slow ops ]
  in
  check
    "unrelated tempid before upserted tempid"
    [ Add (Temp_id "a", "one", String "A")
    ; Add (Temp_id "x", "one", String "X")
    ; Add (Temp_id "x", "ident", String "id0")
    ; Add (Temp_id "y", "one", String "Y")
    ]
    3
    [ "a", 2; "x", 1; "y", 3 ];
  check
    "unrelated tempid after provisional allocation"
    [ Add (Temp_id "x", "one", String "X")
    ; Add (Temp_id "a", "one", String "A")
    ; Add (Temp_id "x", "ident", String "id0")
    ; Add (Temp_id "y", "one", String "Y")
    ]
    4
    [ "x", 1; "a", 3; "y", 4 ];
  check
    "entity-map retry"
    [ Entity { db_id = Some (Temp_id "x"); attrs = [ "one", One_value (String "X") ] }
    ; Entity { db_id = Some (Temp_id "x"); attrs = [ "ident", One_value (String "id0") ] }
    ; Entity { db_id = Some (Temp_id "y"); attrs = [ "one", One_value (String "Y") ] }
    ]
    2
    [ "x", 1; "y", 2 ]

let test_t9_conflicting_upsert_targets_error () =
  let db0 =
    (transact
       (empty_db ~schema ())
       [ Add (Entity_id 1, "ident", String "id0")
       ; Add (Entity_id 2, "ident", String "id1")
       ]).db_after
  in
  let ops =
    [ Entity { db_id = Some (Temp_id "x"); attrs = [ "ident", One_value (String "id0") ] }
    ; Entity { db_id = Some (Temp_id "x"); attrs = [ "ident", One_value (String "id1") ] }
    ]
  in
  List.iter
    (fun (path, ops) ->
      match transact db0 ops with
      | exception Invalid_argument message
        when String.length message >= 18 && String.sub message 0 18 = "Conflicting upsert" -> ()
      | exception exn -> failf "%s: expected conflicting upsert, got %s" path (Printexc.to_string exn)
      | _ -> failf "%s: expected conflicting upsert" path)
    [ "direct", ops; "forced slow", force_slow ops ]

let test_fast_slow_allocation_differential () =
  let seeded_db =
    (transact
       (empty_db ~schema ())
       [ Add (Entity_id 1, "ident", String "id0")
       ; Add (Entity_id 2, "ident", String "id1")
       ]).db_after
  in
  let scalar rng =
    match Random.State.int rng 3 with
    | 0 -> String (Printf.sprintf "v%d" (Random.State.int rng 4))
    | 1 -> Int64 (Int64.of_int (Random.State.int rng 5))
    | _ -> Bool (Random.State.int rng 2 = 0)
  in
  let ident_value rng = String (Printf.sprintf "id%d" (Random.State.int rng 3)) in
  let eid rng = 1 + Random.State.int rng 5 in
  let tid rng = Printf.sprintf "t%d" (Random.State.int rng 4) in
  let gen_ops rng =
    let n_ops = 3 + Random.State.int rng 7 in
    List.init n_ops (fun _ ->
      match Random.State.int rng 13 with
      | 0 -> Add (Entity_id (eid rng), "one", scalar rng)
      | 1 -> Add (Entity_id (eid rng), "many", scalar rng)
      | 2 -> Add (Entity_id (eid rng), "ident", ident_value rng)
      | 3 -> Retract (Entity_id (eid rng), "many", Some (scalar rng))
      | 4 -> Retract (Entity_id (eid rng), "one", None)
      | 5 -> Add (Temp_id (tid rng), "one", scalar rng)
      | 6 -> Add (Temp_id (tid rng), "ident", ident_value rng)
      | 7 ->
        Entity
          { db_id = Some (Temp_id (tid rng))
          ; attrs = [ "one", One_value (scalar rng) ]
          }
      | 8 ->
        Entity
          { db_id = Some (Temp_id (tid rng))
          ; attrs = [ "ident", One_value (ident_value rng); "many", One_value (scalar rng) ]
          }
      | 9 -> Add (Entity_id (eid rng), "friend", Ref_to (Entity_id (eid rng)))
      | 10 -> Add (Entity_id (eid rng), "friends", Ref_to (Entity_id (eid rng)))
      | 11 -> Add (Entity_id (eid rng), "friend", Ref_to (Temp_id (tid rng)))
      | _ -> Add (Lookup_ref ("ident", ident_value rng), "one", scalar rng))
  in
  let facts db =
    datoms db Eavt ()
    |> List.of_seq
    |> List.map (fun d -> d.e, d.a, d.v)
    |> List.sort compare
  in
  let tx_facts report =
    report.tx_data
    |> List.map (fun d -> d.e, d.a, d.v, d.added)
  in
  let observable report =
    ( facts report.db_after
    , tx_facts report
    , report.db_after.max_eid
    , report.tempids
      |> List.filter (fun (name, _) -> name <> "db/current-tx")
      |> List.sort compare )
  in
  let run ops =
    try `Ok (observable (transact seeded_db ops))
    with _ -> `Error
  in
  let failures = ref 0 in
  for seed = 1 to 200 do
    let rng = Random.State.make [| seed |] in
    let ops = gen_ops rng in
    match run ops, run (force_slow ops) with
    | `Ok fast, `Ok slow when fast = slow -> ()
    | `Error, `Error -> ()
    | fast_outcome, slow_outcome ->
      incr failures;
      if !failures <= 3 then begin
        (match fast_outcome, slow_outcome with
         | `Ok _, `Error -> Printf.eprintf "seed %d: fast succeeds, slow errors\n" seed
         | `Error, `Ok _ -> Printf.eprintf "seed %d: fast errors, slow succeeds\n" seed
         | `Ok fast, `Ok slow ->
           let fast_facts, fast_tx, fast_max, fast_tempids = fast in
           let slow_facts, slow_tx, slow_max, slow_tempids = slow in
           Printf.eprintf
             "seed %d: facts=%B tx=%B max %d/%d tempids=%B\n"
             seed
             (fast_facts = slow_facts)
             (fast_tx = slow_tx)
             fast_max
             slow_max
             (fast_tempids = slow_tempids)
         | `Error, `Error -> ())
      end
  done;
  if !failures <> 0 then failf "fast/slow allocation differential: %d failures" !failures


(* Regression for the review finding on deferred compare-and-set: when a CAS
   op waits on a forward lookup-ref target, its explicit entity id must keep
   its tx position. Otherwise the lookup target's tempid allocates that very
   id, merging the two entities and writing a self-reference. *)
let test_deferred_cas_reserves_entity_position () =
  let db0 =
    (transact (empty_db ~schema ())
       [ Add (Temp_id "p", "one", String "p")
       ; Add (Temp_id "q", "one", String "q")
       ; Add (Temp_id "r", "one", String "r")
       ; Add (Temp_id "s", "one", String "s")
       ])
      .db_after
  in
  let ops =
    [ CompareAndSet (Entity_id 5, "friend", None, Ref_to (Lookup_ref ("ident", String "later")))
    ; Entity { db_id = Some (Temp_id "t"); attrs = [ "ident", One_value (String "later") ] }
    ]
  in
  List.iter
    (fun (label, ops) ->
      let report = transact db0 ops in
      assert_int (label ^ ": lookup target tempid must not take the cas entity id") 6 (tempid report "t");
      let friend =
        datoms report.db_after Eavt ~e:5 ~a:"friend" ()
        |> List.of_seq
      in
      (match friend with
       | [ d ] ->
         if d.v <> Ref 6 then
           failf "%s: expected friend ref6, got a self-reference or wrong value" label
       | _ -> failf "%s: expected exactly one friend datom" label))
    [ "fast", ops; "slow", force_slow ops ]

(* Regression for the review finding on numeric type tags: upstream cljs has a
   single number type, and both upstream ordering and compare_value equate
   numbers across constructors, so equality must too — otherwise a storage
   round trip canonicalizing integral floats changes which values
   compare-and-set matches. *)
let test_numeric_equality_crosses_type_tags () =
  let db0 =
    (transact (empty_db ~schema ()) [ Add (Entity_id 1, "one", Float 5.0) ]).db_after
  in
  (* cas with the Int64 spelling of the same number must match the Float value *)
  let report =
    transact db0 [ CompareAndSet (Entity_id 1, "one", Some (Int64 5L), String "updated") ]
  in
  (match List.of_seq (datoms report.db_after Eavt ~e:1 ~a:"one" ()) with
   | [ d ] when d.v = String "updated" -> ()
   | _ -> failf "cas with Int64 5 against stored Float 5.0 must succeed");
  (* and the reverse direction *)
  let db1 =
    (transact (empty_db ~schema ()) [ Add (Entity_id 1, "one", Int64 5L) ]).db_after
  in
  let report =
    transact db1 [ CompareAndSet (Entity_id 1, "one", Some (Float 5.0), String "updated") ]
  in
  (match List.of_seq (datoms report.db_after Eavt ~e:1 ~a:"one" ()) with
   | [ d ] when d.v = String "updated" -> ()
   | _ -> failf "cas with Float 5.0 against stored Int64 5 must succeed");
  (* entity ids and plain numbers are the same numbers upstream *)
  if not (Util.value_equal (Ref 5) (Int64 5L)) then
    failf "Ref 5 must equal Int64 5";
  if not (Util.value_equal (Float 2.0) (Int64 2L)) then
    failf "Float 2.0 must equal Int64 2";
  if Util.value_equal (Float 2.5) (Int64 2L) then
    failf "Float 2.5 must not equal Int64 2"

let test_index_ties_keep_first_value () =
  let schema = [ "z", { many with indexed = true }; "a", many ] in
  let db = empty_db ~schema () in
  let check first second padding =
    let ops = Add (Entity_id 1, "z", first) :: Add (Entity_id 1, "z", second) :: padding in
    let updated = db_with ops db in
    let storage = memory_storage () in
    ignore (store ~storage updated);
    List.iter
      (fun (stage, db) ->
        List.iter
          (fun (name, index) ->
            match List.of_seq (datoms db index ~a:"z" ~e:1 ()) with
            | [ d ] when d.v = first -> ()
            | _ -> failf "%s %s lost first value in batch of %d" stage name (List.length ops))
          [ "EAVT", Eavt; "AEVT", Aevt; "AVET", Avet ])
      [ "updated", updated; "restored", Option.get (restore storage) ]
  in
  List.iter
    (fun (first, second) ->
      let tied v = datom ~e:1 ~a:"z" ~v () in
      let initial = init_db ~schema [ tied first; tied second; datom ~e:2 ~a:"a" ~v:(String "t") () ] in
      List.iter
        (fun index ->
          let values = datoms initial index ~a:"z" () |> Seq.map (fun d -> d.v) |> List.of_seq in
          if values <> [ first; second ] then failf "init_db lost a tied value")
        [ Eavt; Aevt; Avet ];
      check first second [ Add (Entity_id 2, "a", String "t") ];
      List.iter
        (fun n ->
          check first second
            (List.init n (fun i -> Add (Entity_id (n + 1 - i), "z", Int64 0L)));
          check first second
            (List.init n (fun i -> Add (Entity_id 1, "a", Int64 (Int64.of_int i)))))
        [ 40; 256 ])
    [ Instant 1L, Int64 1L; Int64 1L, Instant 1L ]

let test_tied_attr_buckets () =
  let indexed = { many with indexed = true } in
  let db = empty_db ~schema:[ "a", indexed; "/a", indexed ] () in
  let ops =
    List.init 130 (fun i ->
      let e = Entity_id (i + 1) in
      let first, second = if i mod 2 = 0 then "a", "/a" else "/a", "a" in
      [ Add (e, first, Int64 1L); Add (e, second, Int64 1L) ])
    |> List.concat
  in
  let db = db_with ops db in
  List.iter
    (fun index ->
      let attrs = datoms db index () |> Seq.map (fun d -> d.a) |> List.of_seq in
      if attrs <> List.init 130 (fun i -> if i mod 2 = 0 then "a" else "/a") then
        failf "equal attribute keys changed batch order")
    [ Eavt; Aevt; Avet ]

let test_ref_validation_on_untyped_attrs () =
  let db = empty_db ~schema () in
  let entity id value = Entity { db_id = Some id; attrs = [ "many", Many_values [ value ] ] } in
  List.iter
    (fun (label, ops) ->
      (match transact db (ops (Ref (-1))) with
       | exception Invalid_argument _ -> ()
       | _ -> failf "%s accepted an invalid ref" label);
      let report = transact db (ops (Ref 2)) in
      if not (List.exists (fun d -> d.v = Ref 2) report.tx_data) then
        failf "%s dropped a valid ref" label)
    [ "add", (fun value -> [ Add (Entity_id 1, "one", value) ])
    ; "explicit", (fun value -> [ entity (Entity_id 1) value ])
    ; "tempid", (fun value -> [ entity (Temp_id "first") value ])
    ; "bulk", (fun value -> [ entity (Temp_id "first") value; entity (Temp_id "second") (Int64 3L) ])
    ]

let test_large_many_values () =
  let db = empty_db ~schema:[ "tags", { many with indexed = true } ] () in
  let values = List.init 8000 (fun i -> Int64 (Int64.of_int i)) in
  let ops = [ Entity { db_id = Some (Entity_id 1); attrs = [ "tags", Many_values values ] } ] in
  let report = transact db ops in
  if List.map (fun d -> d.v) report.tx_data <> values then failf "many values changed order";
  List.iter
    (fun index -> assert_int "indexed tags" 8000 (Seq.length (datoms report.db_after index ())))
    [ Eavt; Aevt; Avet ]

let test_restored_tx_subjects () =
  let e = tx0 + 1 in
  let id = Entity_id e in
  let old = String "old" and fresh = String "new" in
  let initial = init_db [ datom ~e ~a:"one" ~v:old () ] in
  let storage = memory_storage () in
  ignore (store ~storage initial);
  let restored = Option.get (restore storage) in
  let add value = Add (id, "one", value) in
  let entity value = Entity { db_id = Some id; attrs = [ "one", One_value value ] } in
  let check db ops expected values =
    let report = transact db ops in
    let changes =
      List.filter_map (fun d -> if d.e = e then Some (d.v, d.added) else None) report.tx_data
    in
    if changes <> expected then failf "unexpected transaction subject changes";
    let stored = datoms report.db_after Eavt ~e ~a:"one" () |> Seq.map (fun d -> d.v) |> List.of_seq in
    if stored <> values then failf "unexpected transaction subject facts"
  in
  List.iter
    (fun db ->
      List.iter
        (fun op ->
          List.iter
            (fun rest ->
              check db (op old :: rest) [] [ old ];
              check db (op fresh :: rest) [ old, false; fresh, true ] [ fresh ])
            [ []; [ Add (Entity_id 1, "one", old) ] ])
        [ add; entity ];
      check db [ Retract (id, "one", Some old) ] [ old, false ] [];
      check db [ Retract (id, "one", None); add fresh ] [ old, false; fresh, true ] [ fresh ])
    [ initial; restored ]

let test_current_tx_maps () =
  let db = empty_db ~schema () in
  List.iter
    (fun alias ->
      let entity attrs = Entity { db_id = Some (Temp_id alias); attrs } in
      let op = entity [ "one", One_value (String "x") ] in
      List.iter
        (fun ops ->
          let report = transact db ops in
          let tx = report.db_after.max_tx in
          assert_int alias tx (tempid report alias);
          assert_int "alias max-eid" 0 report.db_after.max_eid;
          assert_facts alias [ tx, "one", String "x" ] (datom_facts report.db_after))
        [ [ op ]; [ op; op ]; [ op; Add (CurrentTx, "one", String "x") ]; force_slow [ op ] ];
      List.iter
        (fun value ->
          let empty = transact db [ entity [ "many", value ] ] in
          assert_int "empty alias" empty.db_after.max_tx (tempid empty alias);
          if empty.tx_data <> [] then failf "empty alias emitted a fact")
        [ Many_values []; Many_entities []; One_value (Set []) ];
      let db = db_with [ Add (Entity_id 1, "ident", String "taken") ] db in
      match transact db [ entity [ "ident", One_value (String "taken") ] ] with
      | exception Invalid_argument _ -> ()
      | _ -> failf "%s upserted onto a regular entity" alias)
    [ "datomic.tx"; "datascript.tx"; ":db/current-tx" ]

let test_empty_many_maps () =
  let db = empty_db ~schema () in
  let scalar = Entity { db_id = Some (Temp_id "scalar"); attrs = [ "one", One_value (Set []) ] } in
  let report = transact db [ scalar ] in
  assert_facts "empty set on a scalar attribute" [ 1, "one", Set [] ] (datom_facts report.db_after);
  let ordinary = Entity { db_id = Some (Temp_id "next"); attrs = [ "one", One_value (String "x") ] } in
  List.iter
    (fun id ->
      let empty = Entity { db_id = id; attrs = [ "many", Many_values [] ] } in
      let report = transact db [ empty ] in
      assert_int "empty max-eid" 0 report.db_after.max_eid;
      if List.mem_assoc "empty" report.tempids || report.tx_data <> [] then failf "empty map allocated";
      List.iter
        (fun ops ->
          let report = transact db ops in
          assert_int "next tempid" 1 (tempid report "next");
          assert_int "bulk max-eid" 1 report.db_after.max_eid;
          if List.mem_assoc "empty" report.tempids then failf "empty map allocated in batch";
          assert_facts "bulk facts" [ 1, "one", String "x" ] (datom_facts report.db_after))
        [ [ empty; ordinary ]; [ empty; Add (Temp_id "next", "one", String "x") ]
        ; force_slow [ empty; ordinary ]
        ])
    [ Some (Temp_id "empty"); Some (Entity_id 77); None ];
  List.iter
    (fun value ->
      let attrs = [ "many", value; "one", One_value (String "x") ] in
      let mixed = transact db [ Entity { db_id = Some (Temp_id "mixed"); attrs } ] in
      assert_int "mixed tempid" 1 (tempid mixed "mixed");
      assert_facts "mixed facts" [ 1, "one", String "x" ] (datom_facts mixed.db_after))
    [ Many_values []; Many_entities []; One_value (Set []) ]

let () =
  test_restored_tx_subjects ();
  test_current_tx_maps ();
  test_empty_many_maps ();
  test_tied_attr_buckets ();
  test_large_many_values ();
  test_index_ties_keep_first_value ();
  test_ref_validation_on_untyped_attrs ();
  test_t7_explicit_id_is_not_preallocated ();
  test_t8_noop_retractions_do_not_advance_max_eid ();
  test_materialized_explicit_ids_advance_in_mention_order ();
  test_t9_upsert_retry_discards_provisional_allocation ();
  test_t9_retry_preserves_prior_bindings_like_upstream ();
  test_t9_conflicting_upsert_targets_error ();
  test_deferred_cas_reserves_entity_position ();
  test_numeric_equality_crosses_type_tags ();
  test_fast_slow_allocation_differential ();
  print_endline "fix_wave2_tx ok"
