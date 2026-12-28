type regex = Str.regexp

open Datascript_types

let now_seconds = Unix.gettimeofday

let ensure_storage_dir dir =
  if Sys.file_exists dir then begin
    if not (Sys.is_directory dir) then
      invalid_arg ("storage path is not a directory: " ^ dir)
  end
  else Sys.mkdir dir 0o755

let hex_digit value =
  Char.chr (if value < 10 then Char.code '0' + value else Char.code 'a' + value - 10)

let hex_value = function
  | '0' .. '9' as ch -> Char.code ch - Char.code '0'
  | 'a' .. 'f' as ch -> Char.code ch - Char.code 'a' + 10
  | 'A' .. 'F' as ch -> Char.code ch - Char.code 'A' + 10
  | ch -> invalid_arg ("invalid storage address hex digit: " ^ String.make 1 ch)

let encode_storage_address address =
  String.init
    (String.length address * 2)
    (fun index ->
      let code = Char.code address.[index / 2] in
      if index mod 2 = 0 then hex_digit (code lsr 4) else hex_digit (code land 0x0f))

let decode_storage_address encoded =
  if String.length encoded mod 2 <> 0 then
    invalid_arg ("invalid storage address filename: " ^ encoded);
  String.init
    (String.length encoded / 2)
    (fun index ->
      let high = hex_value encoded.[index * 2] in
      let low = hex_value encoded.[index * 2 + 1] in
      Char.chr ((high lsl 4) lor low))

let storage_payload_path dir address =
  Filename.concat dir (encode_storage_address address ^ ".bin")

(* Keep the last readable version until every channel has successfully
   flushed and closed. All renames stay on the store's filesystem. *)
let write_payloads dir entries =
  let staging = Filename.temp_dir ~temp_dir:dir ".datascript-" ".tmp" in
  let keep_backups = ref false in
  let cleanup () =
    if not !keep_backups then
      try
        Array.iter (fun name -> Sys.remove (Filename.concat staging name)) (Sys.readdir staging);
        Unix.rmdir staging
      with Sys_error _ | Unix.Unix_error _ -> ()
  in
  let preserve_mode path (old : Unix.stats) =
    let fresh = Unix.stat path in
    if old.st_uid <> fresh.st_uid || old.st_gid <> fresh.st_gid then
      Unix.chown path old.st_uid old.st_gid;
    Unix.chmod path (old.st_perm land 0o777)
  in
  let save_previous path backup info =
    try Unix.link path backup with
    | Unix.Unix_error ((Unix.EOPNOTSUPP | Unix.ENOSYS | Unix.EPERM | Unix.EMLINK), _, _) ->
      (* Some writable filesystems do not support hard links. Copy in
         bounded chunks and finish the backup before publishing anything. *)
      In_channel.with_open_bin path (fun source ->
        Out_channel.with_open_bin backup (fun dest ->
          let buf = Bytes.create 65536 in
          let rec copy () =
            let n = input source buf 0 (Bytes.length buf) in
            if n > 0 then (output dest buf 0 n; copy ())
          in
          copy ();
          flush dest));
      preserve_mode backup info
  in
  let stage i (address, payload) =
    let path = storage_payload_path dir address in
    let temp = Filename.concat staging (string_of_int i) in
    let previous =
      match Unix.lstat path with
      | exception Unix.Unix_error (Unix.ENOENT, _, _) -> None
      | ({ st_kind = Unix.S_REG; _ } as info) ->
        (* A writable directory alone must not permit replacing a read-only file. *)
        close_out (open_out_gen [Open_wronly; Open_binary] 0 path);
        Some info
      | _ -> raise (Sys_error (path ^ ": expected a regular storage file"))
    in
    let channel = open_out_gen [Open_wronly; Open_creat; Open_excl; Open_binary] 0o666 temp in
    Fun.protect ~finally:(fun () -> close_out_noerr channel) (fun () ->
      Marshal.to_channel channel payload [];
      close_out channel);
    Option.iter (preserve_mode temp) previous;
    let backup =
      match previous, entries with
      | Some info, _ :: _ :: _ ->
        let backup = temp ^ ".old" in
        save_previous path backup info;
        Some backup
      | _ -> None
    in
    temp, path, backup
  in
  Fun.protect ~finally:cleanup (fun () ->
    (* Directory enumeration during cleanup requires owner read access
       even if the process umask removed it during creation. *)
    let mode = (Unix.stat staging).st_perm in
    if mode land 0o700 <> 0o700 then
      Unix.chmod staging ((mode land 0o2000) lor 0o700);
    let staged = List.mapi stage entries in
    let published = ref [] in
    try
      List.iter (fun (temp, path, backup) ->
        let next = (path, backup) :: !published in
        Unix.rename temp path;
        published := next) staged
    with exn ->
      (* Roll back in reverse order. Leave backups for recovery if the
         filesystem also refuses a rollback operation. *)
      List.iter (fun (path, backup) ->
        try
          match backup with
          | Some copy -> Unix.rename copy path
          | None -> if Sys.file_exists path then Sys.remove path
        with Sys_error _ | Unix.Unix_error _ -> keep_backups := true) !published;
      raise exn)

let file_storage dir =
  ensure_storage_dir dir;
  let read_payload address =
    let path = storage_payload_path dir address in
    if not (Sys.file_exists path) then None
    else
      let channel = open_in_bin path in
      Fun.protect
        ~finally:(fun () -> close_in_noerr channel)
        (fun () -> Some (Marshal.from_channel channel : storage_payload))
  in
  let list_addresses () =
    Sys.readdir dir
    |> Array.to_list
    |> List.filter_map (fun filename ->
      if filename = ".bin" then Some ""
      else if Filename.extension filename = ".bin" then
        let base = Filename.remove_extension filename in
        Some (decode_storage_address base)
      else
        None)
    |> List.sort_uniq compare
  in
  let delete addresses =
    List.iter
      (fun address ->
        let path = storage_payload_path dir address in
        if Sys.file_exists path then Sys.remove path)
      addresses
  in
  { storage_store = (function [] -> () | entries -> write_payloads dir entries)
  ; storage_restore = read_payload
  ; storage_list_addresses = list_addresses
  ; storage_delete = delete
  }

let str_pattern_of_pattern pattern =
  let buffer = Buffer.create (String.length pattern) in
  (* Str counts every group, including groups introduced for (?:...). *)
  let groups = ref 0 in
  let captures = Array.init 10 Fun.id in
  let capture_count = ref 0 in
  let add_escaped = function
    | '1' .. '9' as ch ->
      let n = Char.code ch - Char.code '0' in
      Buffer.add_char buffer '\\';
      Buffer.add_string buffer (string_of_int captures.(n))
    | ('|' | '(' | ')') as ch -> Buffer.add_char buffer ch
    | 'd' -> Buffer.add_string buffer "[0-9]"
    | 'D' -> Buffer.add_string buffer "[^0-9]"
    | 's' -> Buffer.add_string buffer "[ \t\n\r\012]"
    | 'S' -> Buffer.add_string buffer "[^ \t\n\r\012]"
    | 'w' -> Buffer.add_string buffer "[A-Za-z0-9_]"
    | 'W' -> Buffer.add_string buffer "[^A-Za-z0-9_]"
    | ch ->
      Buffer.add_char buffer '\\';
      Buffer.add_char buffer ch
  in
  let rec loop index in_char_class escaped =
    if index >= String.length pattern then ()
    else
      let ch = pattern.[index] in
      if escaped then (
        if in_char_class then (
          Buffer.add_char buffer '\\';
          Buffer.add_char buffer ch)
        else add_escaped ch;
        loop (index + 1) in_char_class false)
      else
        match ch with
        | '\\' -> loop (index + 1) in_char_class true
        (* Str uses escaped alternation and grouping outside character classes. *)
        | ('|' | ')') when not in_char_class ->
          Buffer.add_char buffer '\\';
          Buffer.add_char buffer ch;
          loop (index + 1) false false
        | '(' when not in_char_class ->
          Buffer.add_string buffer "\\(";
          incr groups;
          if index + 2 < String.length pattern
             && pattern.[index + 1] = '?' && pattern.[index + 2] = ':' then
            loop (index + 3) false false
          else (
            incr capture_count;
            if !capture_count < Array.length captures then captures.(!capture_count) <- !groups;
            loop (index + 1) false false)
        | '[' ->
          Buffer.add_char buffer ch;
          loop (index + 1) true false
        | ']' ->
          Buffer.add_char buffer ch;
          loop (index + 1) false false
        | _ ->
          Buffer.add_char buffer ch;
          loop (index + 1) in_char_class false
  in
  loop 0 false false;
  Buffer.contents buffer

(* Validate JavaScript syntax before translation so errors refer to the
   original pattern and follow V8's message format. *)
let validate_regex pattern =
  let invalid reason =
    invalid_arg
      (Printf.sprintf "Invalid regular expression: /%s/: %s" pattern reason)
  in
  let rec loop index in_char_class depth repeatable was_quantifier escaped =
    if index >= String.length pattern then begin
      if escaped then invalid "\\ at end of pattern"
      else if in_char_class then invalid "Unterminated character class"
      else if depth > 0 then invalid "Unterminated group"
    end
    else
      match pattern.[index] with
      | _ when escaped ->
        loop (index + 1) in_char_class depth true false false
      | '\\' ->
        loop (index + 1) in_char_class depth repeatable was_quantifier true
      | ']' when in_char_class ->
        loop (index + 1) false depth true was_quantifier false
      | _ when in_char_class ->
        loop (index + 1) in_char_class depth repeatable was_quantifier false
      | '[' -> loop (index + 1) true depth false false false
      | '(' -> loop (index + 1) in_char_class (depth + 1) false false false
      | ')' ->
        if depth = 0 then invalid "Unmatched ')'";
        loop (index + 1) in_char_class (depth - 1) true false false
      | '|' -> loop (index + 1) in_char_class depth false false false
      | '*' | '+' ->
        if not repeatable then invalid "Nothing to repeat";
        loop (index + 1) in_char_class depth false true false
      | '?' ->
        if repeatable || was_quantifier then
          loop (index + 1) in_char_class depth false true false
        (* "(?:" / "(?=" / "(?!" / "(?<" introduce group kinds, not repeats *)
        else if index > 0 && pattern.[index - 1] = '(' then
          loop (index + 1) in_char_class depth false false false
        else invalid "Nothing to repeat"
      | _ -> loop (index + 1) in_char_class depth true false false
  in
  loop 0 false 0 false false false

let compile_regex pattern =
  validate_regex pattern;
  Str.regexp (str_pattern_of_pattern pattern)

let replace_regex ~first_only regex value replacement =
  if first_only then Str.replace_first regex replacement value
  else Str.global_replace regex replacement value

let regex_find regex value =
  try
    ignore (Str.search_forward regex value 0);
    Some (Str.matched_string value)
  with
  | Not_found -> None

let regex_matches regex value =
  if Str.string_match regex value 0 && Str.match_end () = String.length value then Some value
  else None

let regex_seq regex value =
  let rec collect index acc =
    if index > String.length value then List.rev acc
    else
      match Str.search_forward regex value index with
      | start ->
        let matched = Str.matched_string value in
        let stop = Str.match_end () in
        let next_index = if stop <= start then start + 1 else stop in
        collect next_index (matched :: acc)
      | exception Not_found -> List.rev acc
  in
  collect 0 []

let split_regex regex value = Str.split regex value

let split_regex_limited regex value limit =
  if limit = 1 then [ value ]
  else if limit <= 0 then Str.split regex value
  else Str.bounded_split regex value limit
(* Let restored index nodes be collected after scans and transactions. *)
let strong_index_node_cache = true

let thread_local () =
  (* System threads share their domain. Publish immutable snapshots so that
     a thread switch during an update cannot discard another binding. *)
  let key = Domain.DLS.new_key (fun () -> Atomic.make []) in
  let get () =
    match Atomic.get (Domain.DLS.get key) with
    | [] -> None
    | values -> List.assoc_opt (Thread.id (Thread.self ())) values
  in
  let set value =
    let slot = Domain.DLS.get key in
    let id = Thread.id (Thread.self ()) in
    let rec update () =
      let previous = Atomic.get slot in
      let others = List.remove_assoc id previous in
      let next = match value with Some v -> (id, v) :: others | None -> others in
      if not (Atomic.compare_and_set slot previous next) then update ()
    in
    update ()
  in
  get, set

let weak_snapshot snapshot =
  let slot = Weak.create 1 in
  Weak.set slot 0 (Some snapshot);
  fun () -> Weak.get slot 0

let collect_snapshots = Gc.full_major

let storage_lock = Mutex.create ()
let with_storage_lock f = Mutex.protect storage_lock f
