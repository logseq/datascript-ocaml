(* Exact replay of the corrupted insertion sequence captured from db-sync-server probe. *)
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
  ; "block/tags", attr ~indexed:true ~value_type:RefType ()
  ; "block/page", attr ~indexed:true ~value_type:RefType ()
  ; "block/parent", attr ~indexed:true ~value_type:RefType ()
  ; "logseq.property/created-by-ref", attr ~indexed:true ~value_type:RefType ()
  ; "block/order", attr ~indexed:true ()
  ; "block/created-at", attr ~indexed:true ()
  ; "block/updated-at", attr ~indexed:true ()
  ; "block/name", attr ~indexed:true ()
  ; "block/title", attr ~indexed:true ()
  ]

type row = { e : int; a : string; v : value }

let rows : row array = [|
  { e = 1; a = "db/ident"; v = Keyword "logseq.class/Page" };
  { e = 1; a = "block/uuid"; v = Uuid "00000002-0000-4000-8000-000000000002" };
  { e = 1; a = "block/title"; v = String "Page" };
  { e = 1; a = "logseq.property/created-by-ref"; v = Ref 2 };
  { e = 2; a = "block/uuid"; v = Uuid "u1" };
  { e = 2; a = "block/tags"; v = Ref 1 };
  { e = 2; a = "block/created-at"; v = Int64 1796906210148L };
  { e = 2; a = "block/updated-at"; v = Int64 1796906210148L };
  { e = 2; a = "block/title"; v = String "u1" };
  { e = 2; a = "block/name"; v = String "u1" };
  { e = 2; a = "logseq.property.user/name"; v = String "u1" };
  { e = 2; a = "logseq.property.user/email"; v = String "u1@example.com" };
  { e = 3; a = "block/uuid"; v = Uuid "b8db08fc-4ee4-493f-aa42-ba81e0cb7f66" };
  { e = 3; a = "block/title"; v = String "P" };
  { e = 3; a = "block/name"; v = String "p" };
  { e = 3; a = "block/created-at"; v = Int64 1700000000L };
  { e = 3; a = "block/updated-at"; v = Int64 1700000000L };
  { e = 3; a = "block/tags"; v = Ref 1 };
  { e = 3; a = "logseq.property/created-by-ref"; v = Ref 2 };
  { e = 4; a = "block/uuid"; v = Uuid "765585e1-512b-4833-a2c3-81d0c8428233" };
  { e = 4; a = "block/title"; v = String "b" };
  { e = 4; a = "block/order"; v = String "a0" };
  { e = 4; a = "block/created-at"; v = Int64 1796906210165L };
  { e = 4; a = "block/updated-at"; v = Int64 1796906210165L };
  { e = 4; a = "block/page"; v = Ref 3 };
  { e = 4; a = "block/parent"; v = Ref 3 };
  { e = 4; a = "logseq.property/created-by-ref"; v = Ref 2 };
  { e = 5; a = "block/uuid"; v = Uuid "66f657a9-7fe5-47ba-80d8-7cd1e6fd215e" };
  { e = 5; a = "block/title"; v = String "b" };
  { e = 5; a = "block/order"; v = String "a1" };
  { e = 5; a = "block/created-at"; v = Int64 1796906210171L };
  { e = 5; a = "block/updated-at"; v = Int64 1796906210171L };
  { e = 5; a = "block/page"; v = Ref 3 };
  { e = 5; a = "block/parent"; v = Ref 3 };
  { e = 5; a = "logseq.property/created-by-ref"; v = Ref 2 };
  { e = 6; a = "block/uuid"; v = Uuid "8c779e6e-fc8d-4063-9e8c-e4434d11c45b" };
  { e = 6; a = "block/title"; v = String "b" };
  { e = 6; a = "block/order"; v = String "a2" };
  { e = 6; a = "block/created-at"; v = Int64 1796906210178L };
  { e = 6; a = "block/updated-at"; v = Int64 1796906210178L };
  { e = 6; a = "block/page"; v = Ref 3 };
  { e = 6; a = "block/parent"; v = Ref 3 };
  { e = 6; a = "logseq.property/created-by-ref"; v = Ref 7 };
  { e = 7; a = "block/uuid"; v = Uuid "u1" };
  { e = 7; a = "block/tags"; v = Ref 1 };
  { e = 7; a = "block/created-at"; v = Int64 1796906210178L };
  { e = 7; a = "block/updated-at"; v = Int64 1796906210178L };
  { e = 7; a = "block/title"; v = String "u1" };
  { e = 7; a = "block/name"; v = String "u1" };
  { e = 7; a = "logseq.property.user/name"; v = String "u1" };
  { e = 7; a = "logseq.property.user/email"; v = String "u1@example.com" };
  { e = 8; a = "block/uuid"; v = Uuid "a5ad0d5f-1111-4111-8111-111111111111" };
  { e = 8; a = "block/title"; v = String "b" };
  { e = 8; a = "block/order"; v = String "a3" };
  { e = 8; a = "block/created-at"; v = Int64 1796906210183L };
  { e = 8; a = "block/updated-at"; v = Int64 1796906210183L };
  { e = 8; a = "block/page"; v = Ref 3 };
  { e = 8; a = "block/parent"; v = Ref 3 };
  { e = 8; a = "logseq.property/created-by-ref"; v = Ref 7 };
|]

let uuids =
  [| "00000002-0000-4000-8000-000000000002"; "u1"; "b8db08fc-4ee4-493f-aa42-ba81e0cb7f66"
   ; "765585e1-512b-4833-a2c3-81d0c8428233"; "66f657a9-7fe5-47ba-80d8-7cd1e6fd215e"
   ; "8c779e6e-fc8d-4063-9e8c-e4434d11c45b"; "a5ad0d5f-1111-4111-8111-111111111111" |]

let check db label =
  Array.iter
    (fun uuid ->
      let found = match entid db "block/uuid" (Uuid uuid) with Some _ -> true | None -> false in
      let in_avet =
        datoms db Avet ~a:"block/uuid" ()
        |> Seq.filter (fun (d : datom) -> d.v = Uuid uuid)
        |> List.of_seq |> List.length
      in
      if (not found) && in_avet > 0 then
        Printf.printf "%s: CORRUPT %s (in avet but entid fails)\n%!" label uuid)
    uuids

let () =
  let conn = create_conn ~schema ~storage:(memory_storage ()) () in
  (* insert rows one at a time, mapping explicit eids through tempids *)
  let max_steps = Array.length rows in
  let mode = if Array.length Sys.argv > 2 then Sys.argv.(2) else "all" in
  let steps = if mode = "all" then max_steps else int_of_string mode in
  for i = 0 to steps - 1 do
    let r = rows.(i) in
    let ops = [ Entity { db_id = Some (Temp_id (string_of_int r.e)); attrs = [ r.a, One_value r.v ] } ] in
    (try ignore (transact_conn conn ops)
     with e -> Printf.printf "step %d tx error %s\n%!" i (Printexc.to_string e));
    check (conn_db conn) (Printf.sprintf "after step %d (%d %s)" i r.e r.a)
  done;
  Printf.printf "done %d steps\n%!" steps
