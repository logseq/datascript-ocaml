open Datascript

let failf fmt = Printf.ksprintf failwith fmt
let indexed =
  { cardinality = One; unique = None; indexed = true; is_component = false;
    no_history = false; doc = None; value_type = None; tuple_attrs = None; tuple_types = None }

let rules body = Parser.parse_rules (read_edn body)
let scalar n = Result_value (Int64 (Int64.of_int n))
let text s = Result_value (String s)

let fixture () =
  let db = init_db ~schema:["name", indexed; "plain", {indexed with indexed = false}]
    (datom ~e:1 ~a:"name" ~v:(String "Alice") () ::
     datom ~e:2 ~a:"name" ~v:(String "Bob") () ::
     datom ~e:3 ~a:"name" ~v:(String "Alice") () ::
     datom ~e:1 ~a:"plain" ~v:(String "Alice") () ::
     List.init 10_000 (fun i -> datom ~e:(100 + i) ~a:"name" ~v:(String ("Unrelated " ^ string_of_int i)) ())) in
  let storage = memory_storage () in
  ignore (store ~storage db);
  let reads = ref 0 in
  let storage = {storage with storage_restore = (fun addr -> incr reads; storage.storage_restore addr)} in
  let db = Option.get (restore storage) in
  reads := 0;
  db, reads

let named = rules "[[(named ?scope ?b ?title) [?b :name ?title] [(identity ?scope) ?scope]]]"
let query = "[:find ?scope ?b :in $ % [?scope ...] :where (named ?scope ?b \"Alice\")]"

let assert_rows expected actual =
  if List.sort compare expected <> List.sort compare actual then
    let show rows = rows |> List.map (fun row -> row |> List.map (function
      | Result_entity e -> "entity:" ^ string_of_int e
      | Result_value (Int64 v) -> Int64.to_string v
      | Result_value (Keyword v) -> ":" ^ v
      | _ -> "other") |> String.concat ",") |> String.concat ";" in
    failf "expected [%s], got [%s]" (show expected) (show actual)

let run ?(inputs = []) ?(rule_set = named) db query =
  q_string ~inputs:(Arg_rules rule_set :: inputs) db query

let expect_bounded reads =
  if !reads > 80 then failf "bound indexed values should not scan 10k unrelated names: %d storage reads" !reads

let matching_rows () =
  let db, reads = fixture () in
  run ~inputs:[Arg_collection [scalar 10; scalar 11]] db query
  |> assert_rows [[scalar 10; Result_entity 1]; [scalar 10; Result_entity 3];
                  [scalar 11; Result_entity 1]; [scalar 11; Result_entity 3]];
  expect_bounded reads

let missing_rows () =
  let db, reads = fixture () in
  run ~inputs:[Arg_collection [scalar 10; scalar 11]] db
    "[:find ?scope ?b :in $ % [?scope ...] :where (named ?scope ?b \"Nobody\")]"
  |> assert_rows [];
  expect_bounded reads

let varying_values () =
  let db, reads = fixture () in
  let rule_set = rules "[[(named ?scope ?b ?title) [?b :name ?title]]]" in
  run ~rule_set ~inputs:[Arg_relation [[scalar 10; text "Alice"]; [scalar 11; text "Bob"]]] db
    "[:find ?scope ?b :in $ % [[?scope ?title]] :where (named ?scope ?b ?title)]"
  |> assert_rows [[scalar 10; Result_entity 1]; [scalar 10; Result_entity 3]; [scalar 11; Result_entity 2]];
  expect_bounded reads

let source_database () =
  let db, reads = fixture () in
  let rule_set = named in
  q_sources_string ~inputs:[Arg_rules rule_set; Arg_collection [scalar 10; scalar 11]]
    (empty_db ()) ["other", Db_source db]
    "[:find ?scope ?b :in $ $other % [?scope ...] :where ($other named ?scope ?b \"Alice\")]"
  |> assert_rows [[scalar 10; Result_entity 1]; [scalar 10; Result_entity 3];
                  [scalar 11; Result_entity 1]; [scalar 11; Result_entity 3]];
  expect_bounded reads

let mixed_attribute_values () =
  let db = init_db ~schema:["friend", {indexed with value_type = Some RefType}; "age", indexed]
    [datom ~e:1 ~a:"friend" ~v:(Ref 2) ();
     datom ~e:3 ~a:"age" ~v:(Int64 2L) ();
     datom ~e:4 ~a:"friend" ~v:(Ref 3) ()] in
  let attrs = Arg_collection [Result_value (Keyword "age"); Result_value (Keyword "friend")] in
  q_string ~inputs:[Arg_scalar (scalar 2); attrs] db
    "[:find ?x :in $ ?v [?a ...] :where [?x ?a ?v]]"
  |> assert_rows [[Result_entity 1]; [Result_entity 3]]

let transaction_pattern () =
  let db, reads = fixture () in
  let rule_set = rules "[[(named-tx ?scope ?b ?title ?tx ?op) [?b :name ?title ?tx ?op] [(identity ?scope) ?scope]]]" in
  let rows = run ~rule_set ~inputs:[Arg_collection [scalar 10; scalar 11]] db
    "[:find ?scope ?b ?op :in $ % [?scope ...] :where (named-tx ?scope ?b \"Alice\" ?tx ?op)]" in
  assert_rows [[scalar 10; Result_entity 1; Result_value (Keyword "db/add")];
               [scalar 10; Result_entity 3; Result_value (Keyword "db/add")];
               [scalar 11; Result_entity 1; Result_value (Keyword "db/add")];
               [scalar 11; Result_entity 3; Result_value (Keyword "db/add")]] rows;
  expect_bounded reads

let nonindexed_pattern () =
  let db, _ = fixture () in
  let rule_set = rules "[[(plain ?scope ?b ?title) [?b :plain ?title] [(identity ?scope) ?scope]]]" in
  run ~rule_set ~inputs:[Arg_collection [scalar 10; scalar 11]] db
    "[:find ?scope ?b :in $ % [?scope ...] :where (plain ?scope ?b \"Alice\")]"
  |> assert_rows [[scalar 10; Result_entity 1]; [scalar 11; Result_entity 1]]

let dynamic_attribute () =
  let db, reads = fixture () in
  let rule_set = rules "[[(dynamic ?scope ?b ?attr ?title) [?b ?attr ?title] [(identity ?scope) ?scope]]]" in
  run ~rule_set ~inputs:[Arg_collection [scalar 10; scalar 11]] db
    "[:find ?scope ?b :in $ % [?scope ...] :where (dynamic ?scope ?b :name \"Alice\")]"
  |> assert_rows [[scalar 10; Result_entity 1]; [scalar 10; Result_entity 3];
                  [scalar 11; Result_entity 1]; [scalar 11; Result_entity 3]];
  expect_bounded reads

let alias_fixture ?(indexed_alias = true) () =
  let db = init_db ~schema:[
    "db/ident", {indexed with unique = Some Identity};
    "alias", {indexed with indexed = indexed_alias};
    "member", {indexed with cardinality = Many; value_type = Some RefType}]
    ([datom ~e:1 ~a:"db/ident" ~v:(Keyword "target") ();
      datom ~e:2 ~a:"alias" ~v:(Keyword "target") ();
      datom ~e:3 ~a:"alias" ~v:(Ref 1) ()]
     @ List.init 10_000 (fun i -> datom ~e:(100 + i) ~a:"alias" ~v:(Keyword ("other" ^ string_of_int i)) ())
     @ List.init 10_000 (fun i -> datom ~e:(100 + i) ~a:"member" ~v:(Ref 1) ())) in
  let storage = memory_storage () in
  ignore (store ~storage db);
  let reads = ref 0 in
  let counted = {storage with storage_restore = (fun addr -> incr reads; storage.storage_restore addr)} in
  let db = Option.get (restore counted) in
  reads := 0;
  db, reads

let alias_rules = rules "[[(aliased ?scope ?b ?value) [?b :alias ?value] [(identity ?scope) ?scope]]]"

let alias_value_ranges () =
  let db, reads = alias_fixture () in
  run ~rule_set:alias_rules ~inputs:[Arg_collection [scalar 10; scalar 11]] db
    "[:find ?scope ?b :in $ % [?scope ...] :where (aliased ?scope ?b :target)]"
  |> assert_rows [[scalar 10; Result_entity 2]; [scalar 11; Result_entity 2]];
  expect_bounded reads

let bound_entity_alias () =
  List.iter (fun indexed_alias ->
    let db, reads = alias_fixture ~indexed_alias () in
    run ~rule_set:alias_rules ~inputs:[Arg_scalar (Result_entity 2)] db
      "[:find ?b :in $ % ?b :where (aliased 10 ?b :target)]"
    |> assert_rows [[Result_entity 2]];
    expect_bounded reads) [true; false]

let bound_ref_entity () =
  let db, reads = alias_fixture () in
  let rule_set = rules "[[(member ?b ?person) [?b :member ?person]]]" in
  run ~rule_set ~inputs:[Arg_scalar (Result_entity 100)] db
    "[:find ?b :in $ % ?b :where (member ?b :target)]"
  |> assert_rows [[Result_entity 100]];
  expect_bounded reads

let missing_bound_ref_entity () =
  let db, reads = alias_fixture () in
  let rule_set = rules "[[(member ?b ?person) [?b :member ?person]]]" in
  run ~rule_set ~inputs:[Arg_scalar (Result_entity 2)] db
    "[:find ?b :in $ % ?b :where (member ?b :target)]"
  |> assert_rows [];
  expect_bounded reads

let filtered_alias_range () =
  let db, reads = alias_fixture () in
  let db = filter db (fun _ datom -> datom.e <> 2) in
  run ~rule_set:alias_rules ~inputs:[Arg_collection [scalar 10; scalar 11]] db
    "[:find ?scope ?b :in $ % [?scope ...] :where (aliased ?scope ?b :target)]"
  |> assert_rows [];
  expect_bounded reads

let nonindexed_alias_values () =
  let db, _ = alias_fixture ~indexed_alias:false () in
  run ~rule_set:alias_rules ~inputs:[Arg_collection [scalar 10; scalar 11]] db
    "[:find ?scope ?b :in $ % [?scope ...] :where (aliased ?scope ?b :target)]"
  |> assert_rows [[scalar 10; Result_entity 2]; [scalar 11; Result_entity 2]]

let collection_rule_continuations_keep_bulk_context () =
  let count = 1_000 in
  let db = init_db ~schema:["member", {indexed with cardinality = Many; value_type = Some RefType};
                           "extends", {indexed with cardinality = Many; value_type = Some RefType}]
    (datom ~e:11 ~a:"extends" ~v:(Ref 10) () ::
     datom ~e:12 ~a:"extends" ~v:(Ref 11) () ::
     List.init count (fun index -> datom ~e:(100 + index) ~a:"member" ~v:(Ref (10 + index mod 3)) ())) in
  let rule_set = rules "[[(tagged ?b ?tags) [(identity ?tags) [?tag ...]] [?b :member ?tc]
      (or [(= ?tag ?tc)] (inherits ?tag ?tc))]
    [(inherits ?p ?c) [?c :extends ?p]]
    [(inherits ?p ?c) [?t :extends ?p] (inherits ?t ?c)]]" in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let rows = run ~rule_set db "[:find ?b :in $ % :where (tagged ?b #{10 11 12})]" in
  let allocated = Gc.allocated_bytes () -. before in
  if List.length rows <> count then failf "expected %d members, got %d" count (List.length rows);
  Printf.printf "collection allocations: %.0f bytes\n%!" allocated;
  (* The per-row continuation allocated 37 MB for this fixture. Allow
     headroom above the batched path while rejecting the repeated expansion. *)
  if allocated > 16_000_000. then
    failf "collection rule continuations must avoid expanding every subsequent clause per row: %.0f bytes" allocated

let bound_entity_rule_continuations_keep_bulk_context () =
  let count = 1_000 in
  let db = init_db ~schema:["member", {indexed with value_type = Some RefType}; "name", indexed]
    (datom ~e:10 ~a:"name" ~v:(String "Alice") () ::
     List.init count (fun index -> datom ~e:(100 + index) ~a:"member" ~v:(Ref 10) ())) in
  let rule_set = rules "[[(member-name ?b ?label) [?b :member ?p] (named ?p ?label)]
    [(named ?p ?label) [?p :name ?label]]]" in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let rows = run ~rule_set db
    "[:find ?b :in $ % :where [?b :member _] (member-name ?b \"Alice\")]" in
  let allocated = Gc.allocated_bytes () -. before in
  if List.length rows <> count then failf "expected %d members, got %d" count (List.length rows);
  Printf.printf "bound entity allocations: %.0f bytes\n%!" allocated;
  (* The previous bound-entity fallback allocated over 20 MB. *)
  if allocated > 8_800_000. then
    failf "bound entity rule continuations must preserve bulk evaluation: %.0f bytes" allocated

let derived_attribute_uses_current_bindings scopes () =
  let db = init_db ~schema:["kind", indexed; "db/ident", indexed; "member", indexed]
    (datom ~e:1 ~a:"kind" ~v:(Keyword "property") () ::
     datom ~e:1 ~a:"db/ident" ~v:(Keyword "member") () ::
     datom ~e:2 ~a:"member" ~v:(String "Alice") () ::
     List.init 10_000 (fun index -> datom ~e:(100 + index) ~a:"unrelated" ~v:(String "other") ())) in
  let storage = memory_storage () in
  ignore (store ~storage db);
  let reads = ref 0 in
  let counted = {storage with storage_restore = (fun addr -> incr reads; storage.storage_restore addr)} in
  let db = Option.get (restore counted) in
  reads := 0;
  let rule_set = rules "[[(member-value ?scope ?b ?v)
    [?property :kind :property] [?property :db/ident ?attr] [?b ?attr ?v]
    [(identity ?scope) ?scope]]]" in
  run ~rule_set ~inputs:[Arg_collection (List.map scalar scopes)] db
    "[:find ?scope ?b :in $ % [?scope ...] :where (member-value ?scope ?b \"Alice\")]"
  |> assert_rows (List.map (fun scope -> [scalar scope; Result_entity 2]) scopes);
  expect_bounded reads

let bulk_closure_preserves_scope_and_sources () =
  let db = init_db ~schema:["extends", {indexed with value_type = Some RefType}]
    [datom ~e:2 ~a:"extends" ~v:(Ref 1) ();
     datom ~e:3 ~a:"extends" ~v:(Ref 2) ();
     datom ~e:1 ~a:"extends" ~v:(Ref 3) ();
     datom ~e:5 ~a:"extends" ~v:(Ref 4) ()] in
  let rule_set = rules "[[(inherits ?p ?c) [?c :extends ?p]]
    [(inherits ?p ?c) [?t :extends ?p] (inherits ?t ?c)]]" in
  let input = Arg_relation [[scalar 10; Result_entity 1]; [scalar 11; Result_entity 1];
                            [scalar 12; Result_entity 4]] in
  let expected = List.concat_map (fun (scope, children) ->
    List.map (fun child -> [scalar scope; Result_entity child]) children)
    [10, [1; 2; 3]; 11, [1; 2; 3]; 12, [5]] in
  run ~rule_set ~inputs:[input] db
    "[:find ?scope ?c :in $ % [[?scope ?p]] :where (inherits ?p ?c)]"
  |> assert_rows expected;
  q_sources_string ~inputs:[Arg_rules rule_set; input]
    (empty_db ()) ["other", Db_source db]
    "[:find ?scope ?c :in $ $other % [[?scope ?p]] :where ($other inherits ?p ?c)]"
  |> assert_rows expected

let native_concat_map_avoids_repeated_list_copies () =
  let input = List.init 10_000 Fun.id in
  let calls = ref 0 in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let output = List.concat_map (fun value -> incr calls; [value]) input in
  let allocated = Gc.allocated_bytes () -. before in
  if output <> input || !calls <> List.length input then
    failf "concat_map must preserve mapping order and calls";
  if Sys.backend_type = Native && allocated > 550_000. then
    failf "native concat_map must not copy every mapped singleton twice: %.0f bytes" allocated;
  let large = List.init 100_000 Fun.id in
  if List.concat_map (fun value -> if value mod 10_000 = 0 then [value; value + 1] else []) large
     <> List.concat_map (fun value -> [value; value + 1]) (List.init 10 (fun n -> n * 10_000)) then
    failf "concat_map must preserve large sparse collections"

let overlapping_bound_aliases_preserve_rows () =
  let db = init_db ~schema:["db/ident", {indexed with unique = Some Identity};
                           "member", {indexed with value_type = Some RefType}]
    [datom ~e:1 ~a:"db/ident" ~v:(Keyword "target") ();
     datom ~e:2 ~a:"member" ~v:(Ref 1) ()] in
  let rule_set = rules "[[(member-value ?scope ?b ?value) [?b :member ?value]]]" in
  let input = Arg_relation [[scalar 10; Result_value (Ref 1)];
                            [scalar 11; Result_entity 1];
                            [scalar 12; Result_value (Keyword "target")]] in
  run ~rule_set ~inputs:[input] db
    "[:find ?scope ?b :in $ % [[?scope ?value]] :where (member-value ?scope ?b ?value)]"
  |> assert_rows [[scalar 10; Result_entity 2]; [scalar 11; Result_entity 2]];
  run ~rule_set ~inputs:[input] db
    "[:find (count ?b) :with ?scope :in $ % [[?scope ?value]] :where (member-value ?scope ?b ?value)]"
  |> assert_rows [[scalar 2]]

let varying_nonindexed_values_scan_once () =
  let db = init_db ~schema:["plain", {indexed with indexed = false}]
    (List.init 10_000 (fun index -> datom ~e:(100 + index) ~a:"plain" ~v:(String (string_of_int index)) ())) in
  let rule_set = rules "[[(named ?scope ?b ?title) [?b :plain ?title]]]" in
  let inputs = Arg_relation (List.init 20 (fun index -> [scalar index; text (string_of_int index)])) in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let rows = run ~rule_set ~inputs:[inputs] db
    "[:find ?scope ?b :in $ % [[?scope ?title]] :where (named ?scope ?b ?title)]" in
  let allocated = Gc.allocated_bytes () -. before in
  assert_rows (List.init 20 (fun index -> [scalar index; Result_entity (100 + index)])) rows;
  if allocated > 16_000_000. then
    failf "varying nonindexed values must share one scan: %.0f bytes" allocated

let attribute_comparison_preserves_keyword_order_without_allocation () =
  let attrs = ["name"; ""; "a"; "a/b"; "a.b/c"; "a/b/c"; "a/bb";
    "block/tags"; "block/title"; "logseq.property/built-in?";
    "logseq.property.class/extends"; "/a"; "a/"; "a//b"] in
  List.iter (fun left -> List.iter (fun right ->
    let expected = compare (Util.split_keyword left) (Util.split_keyword right) in
    let actual = Util.compare_datom Aevt (datom ~e:1 ~a:left ~v:Nil ()) (datom ~e:1 ~a:right ~v:Nil ()) in
    if compare expected 0 <> compare actual 0 then
      failf "attribute ordering differs for %S and %S" left right) attrs) attrs;
  let left = datom ~e:1 ~a:"logseq.property/built-in?" ~v:Nil () in
  let right = datom ~e:1 ~a:"logseq.property.class/extends" ~v:Nil () in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  for _ = 1 to 10_000 do
    if Util.compare_datom Aevt left right >= 0 then
      failf "keyword namespace order changed"
  done;
  let allocated = Gc.allocated_bytes () -. before in
  if Sys.backend_type = Native && allocated > 1024. then
    failf "repeated attribute comparisons must avoid cache lookup allocations: %.0f bytes" allocated

let batched_predicates_share_match_context () =
  let count = 5000 in
  let input = Arg_relation (List.init count (fun i -> [Result_entity (i + 1); scalar 1])) in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let rows = q_string ~inputs:[input] (empty_db ())
    "[:find ?e :in $ [[?e ?kind]] :where (or [(= ?kind 1)] [(= ?kind 2)]) [(missing? $ ?e :hidden)]]" in
  let allocated = Gc.allocated_bytes () -. before in
  if List.length rows <> count then failf "expected %d predicate rows, got %d" count (List.length rows);
  Printf.printf "predicate allocations: %.0f bytes\n%!" allocated;
  if allocated > 20_000_000. then
    failf "batched predicate evaluation must share its match context: %.0f bytes" allocated


let bound_value_prefix_keeps_bulk_context () =
  let db, _ = fixture () in
  let count = 1000 in
  let rule_set = rules "[[(named-scope ?scope ?value) [?b :name ?value] (keep ?scope)]
    [(keep ?scope) [(identity ?scope) ?scope]]]" in
  let input = Arg_relation (List.init count (fun i -> [scalar i; text "Alice"])) in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let rows = run ~rule_set ~inputs:[input] db
    "[:find ?scope :in $ % [[?scope ?value]] :where (named-scope ?scope ?value)]" in
  let allocated = Gc.allocated_bytes () -. before in
  assert_rows (List.init count (fun i -> [scalar i])) rows;
  Printf.printf "bound value prefix allocations: %.0f bytes\n%!" allocated;
  if allocated > 13_000_000. then
    failf "a bound value prefix must probe once before its rule continuation: %.0f bytes" allocated

let attribute_bindings_remain_keyword_values () =
  let db = init_db ~schema:["db/ident", {indexed with unique = Some Identity}]
    [datom ~e:1 ~a:"db/ident" ~v:(Keyword "wanted") ();
     datom ~e:2 ~a:"db/ident" ~v:(Keyword "other") ()] in
  let rule_set = rules "[[(identified ?scope ?prop) [?e :db/ident ?prop] (keep ?scope)]
    [(keep ?scope) [(identity ?scope) ?scope]]]" in
  List.iter (fun rows ->
    run ~rule_set ~inputs:[Arg_relation rows] db
      "[:find ?scope :in $ % [[?scope ?prop]] :where (identified ?scope ?prop)]"
    |> assert_rows [[scalar 1]])
    [[[scalar 1; Result_attr "wanted"]];
     [[scalar 1; Result_attr "wanted"]; [scalar 2; Result_attr "missing"]]];
  run ~rule_set ~inputs:[Arg_relation [[scalar 2; Result_attr "missing"]]] db
    "[:find ?scope :in $ % [[?scope ?prop]] :where (identified ?scope ?prop)]"
  |> assert_rows []

let closure_suffix_waits_for_parent () =
  let db = init_db ~schema:["extends", {indexed with value_type = Some RefType}]
    [datom ~e:2 ~a:"extends" ~v:(Ref 1) ();
     datom ~e:2 ~a:"keep" ~v:(Bool true) ()] in
  let rule_set = rules "[[(inherits ?p ?c) [?c :extends ?p]]
    [(inherits ?p ?c) [?t :extends ?p] (inherits ?t ?c)]]" in
  run ~rule_set db "[:find ?p ?c :in $ % :where (inherits ?p ?c) [?c :keep true] [(< ?p 10)]]"
  |> assert_rows [[Result_entity 1; Result_entity 2]]

let selective_clause_preserves_first_binding () =
  let schema = ["uid", {indexed with unique = Some Identity}] in
  let rule_set = rules {|[[(broad ?v) [?e :saved ?v]]
                           [(wrapper ?y) (broad ?y)]
                           [(keep ?id) [?id :uid "Ada"]]
                           [(alias ?n) (keep ?n)]]|} in
  List.iter (fun value ->
    let db = init_db ~schema
      [datom ~e:1 ~a:"saved" ~v:value (); datom ~e:2 ~a:"uid" ~v:(String "Ada") ()] in
    List.iter (fun query ->
      run ~rule_set db query |> assert_rows [[Result_value value]])
      ["[:find ?x :in $ % :where (broad ?x) (keep ?x)]"
      ;"[:find ?x :in $ % :where (wrapper ?x) (alias ?x)]"
      ;"[:find ?x :in $ % :where (broad ?x) (or (keep ?x) (alias ?x))]"
      ;{|[:find ?x :in $ % :where (broad ?x) [?x :uid "Ada"]]|}])
    [Vector [Keyword "uid"; String "Ada"]; Int64 2L]

let selective_clause_preserves_negation () =
  let db = init_db
    [datom ~e:1 ~a:"name" ~v:(String "A") ();
     datom ~e:1 ~a:"ban" ~v:(String "red") ();
     datom ~e:1 ~a:"color" ~v:(String "blue") ();
     datom ~e:100 ~a:"chosen" ~v:(String "blue") ()] in
  let rule_set = rules "[[(broad ?e ?v) [?e :name ?s] (not [?e :ban ?v]) [?e :color ?v]]
    [(wrapper ?e ?v) (broad ?e ?v)] [(keep ?v) [100 :chosen ?v]]]" in
  List.iter (fun query -> run ~rule_set db query |> assert_rows [])
    ["[:find ?e ?v :in $ % :where (broad ?e ?v) (keep ?v)]";
     "[:find ?e ?v :in $ % :where (wrapper ?e ?v) [100 :chosen ?v]]"]

let selective_clause_preserves_errors () =
  let db = init_db
    [datom ~e:1 ~a:"n" ~v:(Int64 0L) ();
     datom ~e:2 ~a:"n" ~v:(Int64 1L) ();
     datom ~e:2 ~a:"keep" ~v:(Bool true) ()] in
  List.iter (fun (expr, expected) ->
    let rule_set = rules ("[[(broad ?e ?r) [?e :n ?n] [(" ^ expr ^ ") ?r]]
      [(wrapper ?e ?r) (broad ?e ?r)] [(keep ?e) [?e :keep true]]
      [(none ?e) [?e :keep false]]]") in
    List.iter (fun query ->
      match run ~rule_set db query with
      | exception exn when exn = expected -> ()
      | _ -> failf "%s skipped %s" query expr)
      ["[:find ?e ?r :in $ % :where (broad ?e ?r) (keep ?e)]";
       "[:find ?e ?r :in $ % :where (wrapper ?e ?r) [?e :keep true]]";
       "[:find ?e ?r :in $ % :where (wrapper ?e ?r) (none ?e)]"])
    ["rand-int ?n", Invalid_argument "rand-int bound must be positive";
     "quot 1 ?n", Division_by_zero]

let selective_clause_ignores_unrelated_vectors () =
  let db = init_db
    [datom ~e:1 ~a:"n" ~v:(Int64 1L) ();
     datom ~e:1 ~a:"keep" ~v:(Bool true) ();
     datom ~e:2 ~a:"unrelated" ~v:(Vector [Keyword "a"; Keyword "b"; Keyword "c"]) ()] in
  let rule_set = rules "[[(broad ?e) (all ?e)] [(all ?e) [?e :n ?v]] [(keep ?e) [?e :keep true]]]" in
  List.iter (fun query -> run ~rule_set db query |> assert_rows [[Result_entity 1]])
    ["[:find ?e :in $ % :where (broad ?e) (keep ?e)]";
     "[:find ?e :in $ % :where (broad ?e) [?e :keep true]]"]

let selective_rule_and_or_reorder_before_broad_rule () =
  let ref_many = { indexed with cardinality = Many; value_type = Some RefType } in
  let ref_one = { indexed with cardinality = One; value_type = Some RefType } in
  let ident = { indexed with unique = Some Identity } in
  let schema =
    [ "db/ident", ident
    ; "block/tags", ref_many
    ; "block/refs", ref_many
    ; "block/parent", ref_one
    ; "block/status", indexed
    ]
  in
  let task_class = 10 in
  let page0 = 10001 in
  let page1 = 10002 in
  let datoms = ref [ datom ~e:task_class ~a:"db/ident" ~v:(Keyword "class/Task") () ] in
  let add d = datoms := d :: !datoms in
  for i = 0 to 599 do
    let parent_e = 1000 + (i * 2) in
    let child_e = parent_e + 1 in
    let status = match i mod 3 with 0 -> "TODO" | 1 -> "DOING" | _ -> "DONE" in
    add (datom ~e:parent_e ~a:"block/tags" ~v:(Ref task_class) ());
    add (datom ~e:parent_e ~a:"block/status" ~v:(String status) ());
    add (datom ~e:child_e ~a:"block/tags" ~v:(Ref task_class) ());
    add (datom ~e:child_e ~a:"block/status" ~v:(String status) ());
    add (datom ~e:child_e ~a:"block/parent" ~v:(Ref parent_e) ());
    if i < 6 then add (datom ~e:parent_e ~a:"block/refs" ~v:(Ref page0) ());
    if i >= 6 && i < 12 then add (datom ~e:parent_e ~a:"block/refs" ~v:(Ref page1) ())
  done;
  let db = init_db ~schema !datoms in
  let rule_set =
    rules
      "[[(parent ?p ?c) [?c :block/parent ?p]]
        [(parent ?p ?c) [?t :block/parent ?p] (parent ?t ?c)]
        [(self-ref ?b ?r) [?b :block/refs ?r]]
        [(has-ref ?b ?r) [?b :block/refs ?r]]
        [(has-ref ?b ?r) (parent ?p ?b) [?p :block/refs ?r]]
        [(page-ref ?b ?r) (has-ref ?b ?r)]
        [(task ?b ?statuses)
         [?tc :db/ident :class/Task]
         [?b :block/tags ?tc]
         [?b :block/status ?val]
         [(str ?val) ?val-str]
         [(clojure.string/lower-case ?val-str) ?val-lower]
         (or [(contains? ?statuses ?val)]
             [(contains? ?statuses ?val-lower)])]]"
  in
  let measure_query qs =
    Gc.full_major ();
    let before = Gc.allocated_bytes () in
    let rows = run ~rule_set db qs in
    let allocated = Gc.allocated_bytes () -. before in
    rows, allocated
  in
  let rows_page_first, alloc_page_first =
    measure_query "[:find ?b :in $ % :where (page-ref ?b 10001) (task ?b #{\"todo\" \"doing\"})]"
  in
  let rows_task_first, alloc_task_first =
    measure_query "[:find ?b :in $ % :where (task ?b #{\"todo\" \"doing\"}) (page-ref ?b 10001)]"
  in
  assert_rows rows_page_first rows_task_first;
  if List.length rows_task_first <> 8 then
    failf "expected 8 task+page-ref rows, got %d" (List.length rows_task_first);
  if alloc_task_first > 2_500_000. then
    failf
      "selective rule after broad rule must reorder before broad rule: %.0f bytes (page-first %.0f)"
      alloc_task_first
      alloc_page_first;
  let rows_or_first, alloc_or_first =
    measure_query
      "[:find ?b :in $ % :where (or (self-ref ?b 10001) (self-ref ?b 10002)) (task ?b #{\"todo\"})]"
  in
  let rows_task_or, alloc_task_or =
    measure_query
      "[:find ?b :in $ % :where (task ?b #{\"todo\"}) (or (self-ref ?b 10001) (self-ref ?b 10002))]"
  in
  assert_rows rows_or_first rows_task_or;
  if List.length rows_task_or <> 4 then
    failf "expected 4 task+or rows, got %d" (List.length rows_task_or);
  if alloc_task_or > 2_500_000. then
    failf
      "selective or after broad rule must reorder before broad rule: %.0f bytes (or-first %.0f)"
      alloc_task_or
      alloc_or_first;
  (* Transitive closure rule with selective suffix pattern inside has-ref *)
  let rows_page_ref, alloc_page_ref =
    measure_query "[:find ?b :in $ % :where (page-ref ?b 10001)]"
  in
  if List.length rows_page_ref <> 12 then
    failf "expected 12 page-ref rows, got %d" (List.length rows_page_ref);
  if alloc_page_ref > 2_000_000. then
    failf "page-ref closure must use selective suffix pattern: %.0f bytes" alloc_page_ref;
  (* Transitive closure merge with partial outer bindings (child bound, parent unbound) *)
  let bound_children =
    Arg_collection (List.init 400 (fun i -> Result_entity (1000 + (i * 2) + 1)))
  in
  Gc.full_major ();
  let before_closure = Gc.allocated_bytes () in
  let closure_rows =
    run
      ~rule_set
      ~inputs:[ bound_children ]
      db
      "[:find ?p ?b :in $ % [?b ...] :where (parent ?p ?b)]"
  in
  let alloc_closure = Gc.allocated_bytes () -. before_closure in
  if List.length closure_rows <> 400 then
    failf "expected 400 closure parent rows, got %d" (List.length closure_rows);
  if alloc_closure > 4_000_000. then
    failf "partial-bound closure merge must hash on bound vars: %.0f bytes" alloc_closure

let dynamic_attribute_bound_entity_probes_eavt () =
  let ident = { indexed with unique = Some Identity } in
  let ref_one = { indexed with value_type = Some RefType } in
  let schema = [ "db/ident", ident; "item/kind", ref_one; "item/noise", { indexed with indexed = false } ] in
  let datoms = ref [ datom ~e:1 ~a:"db/ident" ~v:(Keyword "item/val") () ] in
  for i = 0 to 4999 do
    datoms := datom ~e:(100 + i) ~a:"item/noise" ~v:(Int64 (Int64.of_int i)) () :: !datoms
  done;
  for i = 0 to 49 do
    let e = 10_000 + i in
    datoms := datom ~e ~a:"item/kind" ~v:(Ref 1) () :: !datoms;
    datoms := datom ~e ~a:"item/val" ~v:(Int64 (Int64.of_int i)) () :: !datoms
  done;
  let db = init_db ~schema !datoms in
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let rows =
    q_string
      db
      "[:find ?b ?v :where [?b :item/kind 1] [?pe :db/ident :item/val] [?pe :db/ident ?p] [?b ?p ?v]]"
  in
  let allocated = Gc.allocated_bytes () -. before in
  if List.length rows <> 50 then failf "expected 50 dynamic-attr rows, got %d" (List.length rows);
  if allocated > 1_500_000. then
    failf "dynamic attribute with bound entity and attr must probe EAVT: %.0f bytes" allocated

let () =
  let failed = ref false in
  List.iter (fun (name, test) ->
    try test (); Printf.printf "PASS %s\n%!" name
    with exn -> failed := true; Printf.eprintf "FAIL %s: %s\n%!" name (Printexc.to_string exn))
    ["closure waits for parent", closure_suffix_waits_for_parent;
     "selective clauses preserve first bindings", selective_clause_preserves_first_binding;
     "selective clauses preserve negation", selective_clause_preserves_negation;
     "selective clauses preserve errors", selective_clause_preserves_errors;
     "selective clauses ignore unrelated vectors", selective_clause_ignores_unrelated_vectors;
     "selective rule/or reorders before broad rule", selective_rule_and_or_reorder_before_broad_rule;
     "dynamic attribute bound entity probes EAVT", dynamic_attribute_bound_entity_probes_eavt;
     "attribute bindings remain keyword values", attribute_bindings_remain_keyword_values;
     "bound value prefixes keep bulk context", bound_value_prefix_keeps_bulk_context;
     "batched predicates share context", batched_predicates_share_match_context;
     "attribute comparison avoids allocations", attribute_comparison_preserves_keyword_order_without_allocation;
     "matching rows", matching_rows; "missing rows", missing_rows;
     "varying bound values", varying_values; "source database", source_database;
     "mixed reference and numeric attributes", mixed_attribute_values;
     "transaction and operation columns", transaction_pattern;
     "nonindexed values", nonindexed_pattern; "dynamic attributes", dynamic_attribute;
     "indexed keyword aliases use bounded ranges", alias_value_ranges;
     "bound literal entity checks remain indexed", bound_entity_alias;
     "bound ref entities avoid shared value scans", bound_ref_entity;
     "missing bound ref entities avoid shared value scans", missing_bound_ref_entity;
     "filtered aliases retain source predicates", filtered_alias_range;
     "nonindexed aliases retain value semantics", nonindexed_alias_values;
     "collection rules preserve bulk continuation", collection_rule_continuations_keep_bulk_context;
     "bound entity rules preserve bulk continuation", bound_entity_rule_continuations_keep_bulk_context;
     "derived attributes use current bindings", derived_attribute_uses_current_bindings [10; 11];
     "single-row derived attributes use current bindings", derived_attribute_uses_current_bindings [10];
     "bulk closures preserve scope and sources", bulk_closure_preserves_scope_and_sources;
     "native concat_map avoids repeated copies", native_concat_map_avoids_repeated_list_copies;
     "overlapping aliases preserve rows", overlapping_bound_aliases_preserve_rows;
     "varying nonindexed values scan once", varying_nonindexed_values_scan_once];
  if !failed then exit 1
