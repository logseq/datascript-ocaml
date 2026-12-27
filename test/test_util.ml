open Datascript

let failf fmt = Printf.ksprintf failwith fmt

let datoms_seq = datoms

let datoms db index ?e ?a ?v ?tx () =
  datoms_seq db index ?e ?a ?v ?tx () |> List.of_seq

let assert_equal_value message expected actual =
  if not (Db.value_equal expected actual) then failf "%s" message

let assert_equal_triples message expected actual =
  let actual = List.map (fun d -> d.e, d.a, d.v) actual in
  if actual <> expected then failf "%s" message

let indexed =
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

let test_util__value_semantics () =
  let nested =
    Map
      [ Keyword "b", Vector [ String "x"; String "y" ]
      ; Keyword "a", Set [ Int64 2L; Int64 1L; Int64 1L ]
      ]
  in
  let normalized =
    Map
      [ Keyword "a", Set [ Int64 1L; Int64 2L ]
      ; Keyword "b", Vector [ String "x"; String "y" ]
      ]
  in
  assert_equal_value
    "Util.normalize_value normalizes unordered values without losing vector shape"
    normalized
    (Util.normalize_value nested);
  if Util.compare_value (Vector [ Int64 1L; Int64 2L ]) (List [ Int64 1L; Int64 2L ]) = 0 then
    failf "vectors and lists must remain distinct values"

let test_util__keyword_order_matches_upstream () =
  let normal = Map [ Keyword "id", String "robot_face"; Keyword "type", Keyword "emoji" ] in
  let inverted = Map [ Keyword "id", String "robot_face"; Keyword "emoji", Keyword "type" ] in
  let tabler =
    Map
      [ Keyword "color", String "inherit"
      ; Keyword "id", String "ListNumbers"
      ; Keyword "name", String "ListNumbers"
      ; Keyword "type", Keyword "tabler-icon"
      ]
  in
  let inverted_tabler =
    Map
      [ Keyword "color", String "inherit"
      ; Keyword "id", String "ListNumbers"
      ; Keyword "name", String "ListNumbers"
      ; Keyword "tabler-icon", Keyword "type"
      ]
  in
  let filters = Map [ Keyword "or?", Bool false; Keyword "filters", Vector [] ] in
  let status_filters = Map [ Keyword "or?", Bool false; Keyword "logseq.property/status", Vector [] ] in
  let filter_uuid = Uuid "00000002-1827-5820-8200-000000000000" in
  let nested_filters =
    Map
      [ Keyword "or?", Bool false
      ; Keyword "filters"
        , Vector
            [ Vector
                [ Keyword "logseq.property/status"
                ; Keyword "block/created-at"
                ; Vector [ String "~:is-not"; Vector [ filter_uuid ] ]
                ]
            ]
      ]
  in
  let nested_status_filters =
    Map
      [ Keyword "or?", Bool false
      ; Keyword "logseq.property/status"
        , Vector
            [ Vector
                [ Keyword "is-not"
                ; Keyword "filters"
                ; Vector [ String "^9"; Vector [ filter_uuid ] ]
                ]
            ]
      ]
  in
  if Util.compare_value normal inverted >= 0 then
    failf "map value ordering should match upstream DataScript value-compare";
  if Util.compare_value (Util.normalize_value normal) (Util.normalize_value inverted) >= 0 then
    failf "normalized map value ordering should match upstream DataScript value-compare";
  if Util.compare_value (Util.normalize_value tabler) (Util.normalize_value inverted_tabler) >= 0 then
    failf "normalized tabler map value ordering should match upstream DataScript value-compare";
  if Util.compare_value (Util.normalize_value filters) (Util.normalize_value status_filters) >= 0 then
    failf "normalized filter map value ordering should match upstream DataScript value-compare";
  if Util.compare_value (Util.normalize_value nested_filters) (Util.normalize_value nested_status_filters) >= 0 then
    failf "normalized nested filter map value ordering should match upstream DataScript value-compare"

let test_util__vector_values_in_db () =
  let vector = Vector [ Int64 1L; Map [ Keyword "tags", Vector [ Keyword "a"; Keyword "b" ] ] ] in
  let db =
    empty_db ~schema:[ "shape", indexed ] ()
    |> db_with [ Add (Entity_id 1, "shape", vector) ]
  in
  assert_equal_triples
    "vector values can be stored and looked up exactly"
    [ 1, "shape", vector ]
    (datoms db Avet ~a:"shape" ~v:vector ());
  assert_equal_triples
    "list values do not match vector values with the same members"
    []
    (datoms db Avet ~a:"shape" ~v:(List [ Int64 1L; Map [ Keyword "tags", Vector [ Keyword "a"; Keyword "b" ] ] ]) ())

let test_util__uuid_canonicalize () =
  let check expected input =
    if Util.uuid_canonicalize input <> expected then
      failf "uuid_canonicalize %S -> %S, want %S" input
        (Util.uuid_canonicalize input) expected
  in
  (* transit-js UUIDfromString("cli-sync-stress-user") — the case that
     produced ghost block/uuid duplicates *)
  check "0c00000c-000e-0000-0000-000000000000" "cli-sync-stress-user";
  (* identity on canonical uuid strings *)
  check "3b8e1234-5678-4a9b-8c1d-2e3f4a5b6c7d" "3b8e1234-5678-4a9b-8c1d-2e3f4a5b6c7d";
  (* uppercase hex parses the same as lowercase *)
  check "0c00000c-000e-0000-0000-000000000000" "CLI-SYNC-STRESS-USER";
  (* dashes are stripped before pairing, not positional *)
  check "0c00000c-000e-0000-0000-000000000000" "cli-syn-cstress-user";
  (* short input zero-pads the tail *)
  check "ab000000-0000-0000-0000-000000000000" "ab";
  (* extra leading chars shift the parse, matching substring windows *)
  check "aabbccdd-eeff-0011-2233-445566778899" "aabbccddeeff00112233445566778899aabb";
  Gc.full_major ();
  let before = Gc.allocated_bytes () in
  let total = ref 0 in
  for _ = 1 to 100 do
    total := !total + String.length
      (Sys.opaque_identity (Util.uuid_canonicalize "3b8e1234-5678-4a9b-8c1d-2e3f4a5b6c7d"))
  done;
  let allocated = (Gc.allocated_bytes () -. before) /. 100. in
  if !total <> 3600 then failf "uuid canonicalization loop length mismatch: %d" !total;
  Printf.printf "uuid canonicalize allocations: %.0f bytes/call\n%!" allocated;
  if allocated > 256. then
    failf "uuid canonicalize should scan bytes without sequence/list intermediates: %.0f bytes/call" allocated

let test_util__civil_calendar () =
  List.iter
    (fun (ms, expected) ->
       let actual = Util.string_of_instant_millis ms in
       if actual <> expected then failf "%Ld ms: expected %s, got %s" ms expected actual)
    [ 5097600000L, "1970-03-01T00:00:00.000Z"
    ; 5270400000L, "1970-03-03T00:00:00.000Z"
    ; -2203891200000L, "1900-03-01T00:00:00.000Z"
    ; -1L, "1969-12-31T23:59:59.999Z"
    ; 951782400000L, "2000-02-29T00:00:00.000Z"
    ; 4107542400000L, "2100-03-01T00:00:00.000Z"
    ];
  (* Enumerate one Gregorian cycle independently of the era calculation. *)
  let days = ref (-62091L) in
  for year = 1800 to 2199 do
    let leap = year mod 4 = 0 && (year mod 100 <> 0 || year mod 400 = 0) in
    let months = [|31; (if leap then 29 else 28); 31; 30; 31; 30; 31; 31; 30; 31; 30; 31|] in
    for month = 1 to 12 do
      for day = 1 to months.(month - 1) do
        if Util.civil_from_days !days <> (year, month, day) then
          failf "day %Ld should be %04d-%02d-%02d" !days year month day;
        days := Int64.succ !days
      done
    done
  done

let () =
  test_util__civil_calendar ();
  test_util__value_semantics ();
  test_util__keyword_order_matches_upstream ();
  test_util__vector_values_in_db ();
  test_util__uuid_canonicalize ()
