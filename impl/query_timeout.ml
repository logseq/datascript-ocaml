open Datascript_types

(* A cached query carries only the duration. Nested executions share the
   earliest deadline, including calls made from user-supplied functions. *)
type deadline = { expires : float; mutable ticks : int }

let current, set_current = Platform.thread_local ()

let check_deadline deadline =
  if Platform.now_seconds () >= deadline.expires then
    raise (Query_timeout "Query and/or pull expression took too long to run.")

let check () = Option.iter check_deadline (current ())

(* Amortize clock reads across rows in tight loops. *)
let tick deadline =
  deadline.ticks <- (deadline.ticks + 1) land 255;
  if deadline.ticks = 0 then check_deadline deadline

let poll () = Option.iter tick (current ())

let scan rows =
  match current () with
  | None -> rows
  | Some _ -> Seq.map (fun row -> poll (); row) rows

let fold f =
  match current () with
  | None -> f
  | Some deadline -> fun acc row -> tick deadline; f acc row

let checked deadline execute query =
  check_deadline deadline;
  let result = execute query in
  check_deadline deadline;
  result

let with_query query execute =
  let parent = current () in
  let is_timeout = function Input_timeout_ms _ -> true | _ -> false in
  match List.find_opt is_timeout query.inputs with
  | Some (Input_timeout_ms ms) ->
    if ms <= 0L then invalid_arg "Unsupported timeout format";
    let expires = Platform.now_seconds () +. Int64.to_float ms /. 1000. in
    let inputs = List.filter (fun input -> not (is_timeout input)) query.inputs in
    let query = { query with inputs } in
    (match parent with
     | Some outer when outer.expires <= expires -> checked outer execute query
     | _ ->
       let deadline = { expires; ticks = 0 } in
       set_current (Some deadline);
       (* Fun.protect relies on backtrace primitives unavailable in Melange. *)
       match checked deadline execute query with
       | result -> set_current parent; result
       | exception exn -> set_current parent; raise exn)
  | _ ->
    match parent with
    | None -> execute query
    | Some deadline -> checked deadline execute query
