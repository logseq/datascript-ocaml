(* Regression tests for S2: SQLite storage round-trip must preserve the
   Float type tag of integral float values. The transit JSON reader
   normalizes integral floats into integers, so restore reconstructs the
   Float tag for number-typed attributes (same schema-guided pattern as
   Ref/Instant/Tuple). *)

open Datascript

let failf fmt = Printf.ksprintf failwith fmt

let schema_attr ?(cardinality = One) ?unique ?(indexed = false) ?value_type () =
  { cardinality
  ; unique
  ; indexed
  ; is_component = false
  ; no_history = false
  ; doc = None
  ; value_type
  ; tuple_attrs = None
  ; tuple_types = None
  }

let number_attr = schema_attr ~indexed:true ~value_type:NumberType ()
let untyped_attr = schema_attr ~indexed:true ()

let schema =
  [ "person/age", number_attr
  ; "person/tag", schema_attr ~cardinality:Many ~indexed:true ()
  ]

let cleanup path =
  List.iter
    (fun suffix ->
      let candidate = path ^ suffix in
      if Sys.file_exists candidate then Sys.remove candidate)
    [ ""; "-wal"; "-shm"; "-journal" ]

let with_sqlite_storage label f =
  let path = Filename.concat (Filename.get_temp_dir_name ()) ("datascript-fix-s2-" ^ label ^ ".sqlite") in
  cleanup path;
  Fun.protect
    ~finally:(fun () -> cleanup path)
    (fun () ->
      let session = Datascript_sqlite.open_session path in
      f (Datascript_sqlite.storage session))

let value_of restored e a =
  match List.of_seq (datoms restored Eavt ~e ~a ()) with
  | [ datom ] -> datom.v
  | datoms -> failf "expected exactly one datom for %s, got %d" a (List.length datoms)

let expect_float label expected value =
  match value with
  | Float actual when Float.equal actual expected -> ()
  | Float actual -> failf "%s: expected Float %g, got Float %g" label expected actual
  | Int64 actual -> failf "%s: expected Float %g, got Int64 %Ld (type tag corrupted)" label expected actual
  | _ -> failf "%s: expected Float %g, got unexpected constructor" label expected

let seed_compacted age_value =
  Add (Entity_id 1, "person/age", age_value)
  :: List.init 32 (fun index -> Add (Entity_id 1, "person/tag", Int64 (Int64.of_int index)))

let roundtrip_via_sqlite label ~schema tx =
  with_sqlite_storage label (fun storage ->
    let conn = create_conn ~schema ~storage () in
    ignore (transact_conn conn tx);
    (* the live conn reads compacted nodes back through storage already *)
    let live_age = value_of (conn_db conn) 1 "person/age" in
    (match live_age with
     | Float _ -> ()
     | _ -> failf "%s: live sqlite conn lost the Float tag before restore" label);
    match restore storage with
    | Some restored -> restored
    | None -> failwith "sqlite storage should restore the db")

let test_integral_float_compacted () =
  let restored = roundtrip_via_sqlite "int-compacted" ~schema (seed_compacted (Float (-17.0))) in
  expect_float "integral float in compacted node" (-17.0) (value_of restored 1 "person/age")

let test_integral_float_tail () =
  let restored = roundtrip_via_sqlite "int-tail" ~schema [ Add (Entity_id 1, "person/age", Float (-17.0)) ] in
  expect_float "integral float in inline tail" (-17.0) (value_of restored 1 "person/age")

let test_positive_integral_float () =
  let restored = roundtrip_via_sqlite "pos-int" ~schema (seed_compacted (Float 42.0)) in
  expect_float "positive integral float" 42.0 (value_of restored 1 "person/age")

let test_float_zero () =
  let restored = roundtrip_via_sqlite "zero" ~schema (seed_compacted (Float 0.0)) in
  expect_float "float zero compacted" 0.0 (value_of restored 1 "person/age");
  let restored = roundtrip_via_sqlite "zero-tail" ~schema [ Add (Entity_id 1, "person/age", Float 0.0) ] in
  expect_float "float zero inline tail" 0.0 (value_of restored 1 "person/age")

let test_negative_float_zero () =
  let restored = roundtrip_via_sqlite "negzero" ~schema (seed_compacted (Float (-0.0))) in
  (match value_of restored 1 "person/age" with
   | Float actual when Float.equal actual 0.0 -> ()
   | _ -> failf "negative float zero: unexpected corruption")

let test_large_integral_float () =
  let restored = roundtrip_via_sqlite "large15" ~schema (seed_compacted (Float 1e15)) in
  expect_float "large integral float 1e15 compacted" 1e15 (value_of restored 1 "person/age");
  let restored = roundtrip_via_sqlite "large18" ~schema [ Add (Entity_id 1, "person/age", Float 1e18) ] in
  expect_float "large integral float 1e18 inline tail" 1e18 (value_of restored 1 "person/age")

let test_non_integral_float_control () =
  let restored = roundtrip_via_sqlite "nonint" ~schema (seed_compacted (Float (-17.5))) in
  expect_float "non-integral float control" (-17.5) (value_of restored 1 "person/age")

let test_untyped_int64_unaffected () =
  let restored =
    roundtrip_via_sqlite "untyped-int" ~schema:(schema @ [ "person/score", untyped_attr ])
      (Add (Entity_id 1, "person/score", Int64 5L) :: seed_compacted (Float (-17.0)))
  in
  (match value_of restored 1 "person/score" with
   | Int64 5L -> ()
   | _ -> failf "untyped Int64 must survive restore unchanged");
  expect_float "number attr float still reconstructed" (-17.0) (value_of restored 1 "person/age")

let test_tags_survive_compaction () =
  let restored = roundtrip_via_sqlite "tags" ~schema (seed_compacted (Float (-17.0))) in
  let tags =
    datoms restored Eavt ~e:1 ~a:"person/tag" ()
    |> List.of_seq
    |> List.filter_map (fun d -> match d.v with Int64 value -> Some value | _ -> None)
  in
  if List.length tags <> 32 then failf "expected 32 tag datoms, got %d" (List.length tags)

let () =
  test_integral_float_compacted ();
  test_integral_float_tail ();
  test_positive_integral_float ();
  test_float_zero ();
  test_negative_float_zero ();
  test_large_integral_float ();
  test_non_integral_float_control ();
  test_untyped_int64_unaffected ();
  test_tags_survive_compaction ();
  print_endline "fix_wave2_storage ok"
