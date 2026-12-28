open Datascript

let failf fmt = Printf.ksprintf failwith fmt

let indexed_attr =
  { cardinality = One
  ; unique = None
  ; indexed = true
  ; is_component = false
  ; no_history = false
  ; doc = None
  ; value_type = None
  ; tuple_attrs = None
  ; tuple_types = None
  }

let ref_attr = { indexed_attr with value_type = Some RefType; indexed = false }
let int n = Int64 (Int64.of_int n)
let int_result n = Result_value (int n)


let debug_value = function
  | Int64 value -> Int64.to_string value
  | Ref value -> "ref:" ^ string_of_int value
  | String value -> Printf.sprintf "%S" value
  | Keyword value -> ":" ^ value
  | _ -> "other"

let debug_result = function
  | Result_entity entity_id -> "entity:" ^ string_of_int entity_id
  | Result_attr attr -> "attr:" ^ attr
  | Result_value value -> "value:" ^ debug_value value
  | Result_db _ -> "db"
  | Result_pull _ -> "pull"

let debug_rows rows =
  rows
  |> List.map (fun row -> "[" ^ String.concat " " (List.map debug_result row) ^ "]")
  |> String.concat "; "

let assert_rows label expected actual =
  if List.sort compare expected <> List.sort compare actual then
    failf "%s: expected %s, got %s" label (debug_rows expected) (debug_rows actual)

let test_indexed_range_respects_constant_entity () =
  let db =
    init_db
      ~schema:[ "age", indexed_attr ]
      [ datom ~e:2 ~a:"age" ~v:(int 11) ()
      ; datom ~e:7 ~a:"age" ~v:(int 11) ()
      ; datom ~e:8 ~a:"age" ~v:(int 37) ()
      ]
  in
  assert_rows
    "indexed range fast path must apply the constant entity constraint"
    []
    (q_string db "[:find ?v :where [8 :age ?v] [(<= ?v 16)]]");
  assert_rows
    "indexed range fast path keeps rows matching the constant entity"
    [ [ int_result 11 ] ]
    (q_string db "[:find ?v :where [7 :age ?v] [(<= ?v 16)]]")

let test_aggregate_projection_set_semantics () =
  let db =
    init_db
      [ datom ~e:1 ~a:"score" ~v:(int 4) ()
      ; datom ~e:2 ~a:"score" ~v:(int 4) ()
      ; datom ~e:3 ~a:"score" ~v:(int 5) ()
      ]
  in
  assert_rows
    "count without :with aggregates the deduplicated find projection"
    [ [ int_result 2 ] ]
    (q_string db "[:find (count ?v) :where [?e :score ?v]]");
  assert_rows
    "sum without :with aggregates the deduplicated find projection"
    [ [ int_result 9 ] ]
    (q_string db "[:find (sum ?v) :where [?e :score ?v]]");
  assert_rows
    ":with retains duplicate source rows before aggregation"
    [ [ int_result 3 ] ]
    (q_string db "[:find (count ?v) :with ?e :where [?e :score ?v]]");
  assert_rows
    ":with retains duplicate source rows before sum"
    [ [ int_result 13 ] ]
    (q_string db "[:find (sum ?v) :with ?e :where [?e :score ?v]]")


let test_grouped_aggregate_projection_set_semantics () =
  let db =
    init_db
      [ datom ~e:1 ~a:"score" ~v:(int 4) ()
      ; datom ~e:1 ~a:"tag" ~v:(Keyword "a") ()
      ; datom ~e:1 ~a:"tag" ~v:(Keyword "b") ()
      ]
  in
  assert_rows
    "grouped count without :with deduplicates the find projection"
    [ [ Result_entity 1; int_result 1 ] ]
    (q_string db "[:find ?e (count ?v) :where [?e :score ?v] [?e :tag ?t]]");
  assert_rows
    "grouped count with :with retains rows distinguished by the with var"
    [ [ Result_entity 1; int_result 2 ] ]
    (q_string db "[:find ?e (count ?v) :with ?t :where [?e :score ?v] [?e :tag ?t]]")

let test_repeated_var_in_pattern_binds_last_position_only () =
  let db =
    init_db
      [ datom ~e:1 ~a:"friend" ~v:(int 2) ()
      ; datom ~e:3 ~a:"friend" ~v:(int 2) ()
      ]
  in
  assert_rows
    "upstream repeated variables in one pattern bind only their last position"
    [ [ int_result 2 ] ]
    (q_string db "[:find ?e :where [?e :friend ?e]]");
  let ref_db =
    init_db
      ~schema:[ "friend", ref_attr ]
      [ datom ~e:1 ~a:"friend" ~v:(Ref 2) ()
      ; datom ~e:3 ~a:"friend" ~v:(Ref 2) ()
      ]
  in
  assert_rows
    "repeated-variable last-position semantics also apply to ref values"
    [ [ Result_entity 2 ] ]
    (q_string ref_db "[:find ?e :where [?e :friend ?e]]");
  assert_rows
    "ground must not constrain an earlier occurrence of the same variable"
    [ [ int_result 2 ] ]
    (q_string db "[:find ?e :where [(ground 2) ?e] [?e :friend ?e]]");
  assert_rows
    "a repeated reference variable matches its final position after ground"
    [ [ int_result 2 ] ]
    (q_string ref_db "[:find ?e :where [(ground 2) ?e] [?e :friend ?e]]");
  assert_rows
    "the last position still has to match"
    []
    (q_string db "[:find ?e :where [(ground 1) ?e] [?e :friend ?e]]");
  let inputs = [ Arg_scalar (int_result 2) ] in
  List.iter
    (fun pattern ->
       assert_rows ("prebound repeated variable in " ^ pattern)
         [ [ int_result 2 ] ]
         (q_string ~inputs db ("[:find ?e :in $ ?e :where " ^ pattern ^ "]")))
    [ "[?e :friend ?e]"; "[?e :friend ?e _]"; "[$ ?e :friend ?e _ _]" ];
  assert_rows "prebound repeated variable inside not" []
    (q_string ~inputs db "[:find ?e :in $ ?e :where (not [?e :friend ?e])]");
  let tag name = Result_value (Keyword name) in
  let joined first =
    let inputs = [ Arg_relation [ [ int_result first; tag "a" ]; [ int_result 2; tag "b" ] ] ] in
    q_string ~inputs ref_db "[:find ?tag :in $ [[?e ?tag]] :where [?e :friend ?e]]"
  in
  assert_rows "common value in a relation" [ [ tag "a" ]; [ tag "b" ] ] (joined 2);
  assert_rows "varying values in a relation" [ [ tag "b" ] ] (joined 1);
  assert_rows "attribute is the last occurrence" [ [ tag "friend" ] ]
    (q_string db "[:find ?a :where [(ground :friend) ?a] [?a ?a 2]]");
  assert_rows "transaction is the last occurrence" [ [ int_result tx0 ] ]
    (q_string db "[:find ?t :where [(ground 536870912) ?t] [?t :friend _ ?t]]")

let test_transaction_and_operation_constraints () =
  let db = init_db ~schema:[ "edge", ref_attr ] [ datom ~e:4 ~a:"edge" ~v:(Ref 4) () ] in
  let query pattern = q_string db ("[:find ?e :where " ^ pattern ^ "]") in
  let tx = string_of_int tx0 in
  assert_rows "wrong literal transaction" [] (query "[?e :edge _ 42]");
  assert_rows "correct literal transaction" [ [ Result_entity 4 ] ] (query ("[?e :edge _ " ^ tx ^ "]"));
  assert_rows "transaction outside the native integer range" [] (query "[?e :edge _ 9223372036854775807]");
  assert_rows "unresolved keyword in transaction position" [] (query "[?e :edge _ :missing]");
  assert_rows "entity and attribute index probe with wrong transaction" []
    (q_string db "[:find ?v :where [4 :edge ?v 42]]");
  List.iter
    (fun input ->
       List.iter
         (fun pattern ->
            assert_rows ("bound transaction in " ^ pattern) []
              (q_string ~inputs:[ Arg_scalar input ] db ("[:find ?x :in $ ?x :where " ^ pattern ^ "]")))
         [ "[?x :edge ?x ?x]"; "[_ :edge _ ?x]"; "[$ ?x :edge ?x ?x]" ])
    [ Result_entity 4; int_result 4 ];
  List.iter
    (fun input ->
       assert_rows "a bound transaction keeps its input type" [ [ input ] ]
         (q_string ~inputs:[ Arg_scalar input ] db "[:find ?x :in $ ?x :where [?x :edge ?x ?x]]"))
    [ Result_entity tx0; int_result tx0 ];
  assert_rows "rule result in transaction position" []
    (q_string db "[:find ?x :where (r ?x ?x) [?x :edge ?x ?x] :rules [(r ?a ?b) [?a :edge ?b]]]");
  assert_rows "operation must match when the attribute is unbound" []
    (q_string db "[:find ?a :where [4 ?a _ _ :db/retract]]");
  assert_rows "the asserted operation still matches" [ [ Result_attr "edge" ] ]
    (q_string db "[:find ?a :where [4 ?a _ _ :db/add]]")

let test_reverse_pull_uses_reverse_key () =
  let db =
    empty_db ~schema:[ "friend", ref_attr ] ()
    |> db_with
         [ Entity
             { db_id = Some (Entity_id 1)
             ; attrs = [ "name", One_value (String "alice"); "friend", One_value (Int64 2L) ]
             }
         ; Entity
             { db_id = Some (Entity_id 2)
             ; attrs = [ "name", One_value (String "bob"); "friend", One_value (Int64 1L) ]
             }
         ]
  in
  let rows = q_string db "[:find (pull ?e [:name {:_friend [:name]}]) :where [?e :name ?n]]" in
  let has_reverse_key =
    List.exists
      (function
        | [ Result_pull pulled ] -> List.exists (fun (key, _) -> key = Keyword "_friend") pulled.pulled_attrs
        | _ -> false)
      rows
  in
  if not has_reverse_key then failwith "reverse pull result must expose the reverse key :_friend";
  let has_forward_key =
    List.exists
      (function
        | [ Result_pull pulled ] -> List.exists (fun (key, _) -> key = Keyword "friend") pulled.pulled_attrs
        | _ -> false)
      rows
  in
  if has_forward_key then failwith "reverse pull result must not expose the forward key :friend"

let () =
  test_indexed_range_respects_constant_entity ();
  test_aggregate_projection_set_semantics ();
  test_grouped_aggregate_projection_set_semantics ();
  test_repeated_var_in_pattern_binds_last_position_only ();
  test_transaction_and_operation_constraints ();
  test_reverse_pull_uses_reverse_key ();
  print_endline "fix_wave2_query ok"
