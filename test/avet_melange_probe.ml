open Datascript

let attr ?(cardinality = One) ?unique ?(indexed = false) ?value_type () =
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

let schema =
  [ "db/ident", attr ~unique:Identity ()
  ; "block/uuid", attr ~unique:Identity ()
  ; "block/parent", attr ~indexed:true ~value_type:RefType ()
  ; "block/order", attr ~indexed:true ()
  ; "block/page", attr ~indexed:true ~value_type:RefType ()
  ; "block/refs", attr ~cardinality:Many ~value_type:RefType ()
  ; "block/tags", attr ~cardinality:Many ~value_type:RefType ()
  ; "block/created-at", attr ~indexed:true ()
  ; "block/updated-at", attr ~indexed:true ()
  ; "block/name", attr ~indexed:true ()
  ; "block/title", attr ~indexed:true ()
  ]

let seed = ref 0

let next bits =
  seed := (!seed * 1103515245 + 12345) land 0x7fffffff;
  !seed land ((1 lsl bits) - 1)

let random_hex digits =
  String.init digits (fun _ ->
    let value = next 4 in
    Char.chr (if value < 10 then Char.code '0' + value else Char.code 'a' + value - 10))

let random_uuid () =
  random_hex 8 ^ "-" ^ random_hex 4 ^ "-4" ^ random_hex 3 ^ "-" ^ random_hex 4 ^ "-" ^ random_hex 12

let one v = One_value v
let now = Int64.of_int 1700000000
let ref_uuid uuid = Ref_to (Lookup_ref ("block/uuid", Uuid uuid))

let victim = "a5ad0d5f-1111-4111-8111-111111111111"

(* run one trial with a given int seed; return true if victim lookup missing *)
let trial trial_seed with_refs use_storage =
  seed := trial_seed;
  let conn = if use_storage then create_conn ~schema ~storage:(memory_storage ()) () else create_conn ~schema () in
  let page_uuid = random_uuid () in
  ignore
    (transact_conn conn
       [ Entity
           { db_id = Some (Temp_id page_uuid)
           ; attrs =
               [ "block/uuid", one (Uuid page_uuid)
               ; "block/title", one (String "P")
               ; "block/name", one (String "p")
               ; "block/created-at", one (Int64 now)
               ; "block/updated-at", one (Int64 now)
               ]
           } ]);
  (* actor entity with invalid short uuid, like semantic authored_ops *)
  ignore
    (transact_conn conn
       [ Entity
           { db_id = Some (Temp_id "actor-u1")
           ; attrs =
               [ "block/uuid", one (Uuid "u1")
               ; "block/title", one (String "u1")
               ; "block/name", one (String "u1")
               ; "block/created-at", one (Int64 now)
               ; "block/updated-at", one (Int64 now)
               ]
           } ]);
  let others = List.init 3 (fun _ -> random_uuid ()) in
  let all = others @ [ victim ] in
  List.iteri
    (fun i uuid ->
      let attrs =
        [ "block/uuid", one (Uuid uuid)
        ; "block/title", one (String "b")
        ; "block/order", one (String (Printf.sprintf "a%d" i))
        ; "block/created-at", one (Int64 now)
        ; "block/updated-at", one (Int64 now)
        ]
        @ if with_refs then [ "block/page", one (ref_uuid page_uuid); "block/parent", one (ref_uuid page_uuid) ] else []
      in
      ignore (transact_conn conn [ Entity { db_id = Some (Temp_id uuid); attrs } ]))
    all;
  match entid (conn_db conn) "block/uuid" (Uuid victim) with
  | Some _ -> false
  | None -> true

let () =
  let mode = if Array.length Sys.argv > 1 then Sys.argv.(1) else "refs" in
  let with_refs = mode <> "norefs" in
  let use_storage = mode = "storage" in
  let total = 200 in
  let mutable_count = ref 0 in
  let first_seeds = ref [] in
  for t = 1 to total do
    if trial (t * 7919 + 13) with_refs use_storage then begin
      incr mutable_count;
      if List.length !first_seeds < 5 then first_seeds := t :: !first_seeds
    end
  done;
  Printf.printf "mode %s: victim missing in %d/%d trials, seeds %s\n"
    mode !mutable_count total (String.concat "," (List.map string_of_int (List.rev !first_seeds)))
