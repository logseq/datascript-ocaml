open Js_of_ocaml

type regex = Regexp.regexp

let now_seconds () =
  let now_ms = Js.Unsafe.meth_call Js.date "now" [||] in
  Js.to_float now_ms /. 1000.0

let file_storage _dir =
  invalid_arg "file_storage is not supported on js_of_ocaml"

let compile_regex = Regexp.regexp

let validate_regex pattern = ignore (compile_regex pattern)

let replace_regex ~first_only regex value replacement =
  if first_only then Regexp.replace_first regex value replacement
  else Regexp.global_replace regex value replacement

let regex_find regex value =
  match Regexp.search_forward regex value 0 with
  | Some (_, result) -> Some (Regexp.matched_string result)
  | None -> None

let regex_matches regex value =
  match Regexp.string_match regex value 0 with
  | Some result when String.length (Regexp.matched_string result) = String.length value ->
    Some value
  | Some _ | None -> None

let regex_seq regex value =
  let rec collect index acc =
    if index > String.length value then List.rev acc
    else
      match Regexp.search_forward regex value index with
      | None -> List.rev acc
      | Some (start, result) ->
        let matched = Regexp.matched_string result in
        let stop = start + String.length matched in
        let next_index = if stop <= start then start + 1 else stop in
        collect next_index (matched :: acc)
  in
  collect 0 []

let split_regex regex value = Regexp.split regex value

let split_regex_limited regex value limit =
  if limit = 1 then [ value ]
  else if limit <= 0 then Regexp.split regex value
  else Regexp.bounded_split regex value limit
let strong_index_node_cache = false

let thread_local () =
  let value = ref None in
  (fun () -> !value), (fun v -> value := v)

let weak_snapshot snapshot =
  let slot = Weak.create 1 in
  Weak.set slot 0 (Some snapshot);
  fun () -> Weak.get slot 0

let set_gc_identity _ _ = ()
let gc_identity _ = None

let collect_snapshots () = ()

let with_storage_lock f = f ()

let register_writer _ _ = ()
let new_writer _ = None
