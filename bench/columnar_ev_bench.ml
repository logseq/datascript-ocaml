open Datascript

(* Experimental columnar EV storage benchmark.
   This is a storage prototype, not a feature-complete DataScript replacement:
   one EV table per attribute, entity-ordered blocks, typed value columns, and
   optional persistent reverse indexes. The datascript-engine measurements use
   the current in-tree engine; they are not a PSS baseline. *)

type scalar =
  | SInt of int
  | SFloat of float
  | SString of string
  | SBool of bool
  | SRef of int

type column_kind =
  | TInt
  | TFloat
  | TString
  | TBool
  | TRef

type column_schema =
  { cattr : attr
  ; ckind : column_kind
  ; cindexed : bool
  }

type payload =
  | PInts of int array
  | PFloats of float array
  | PBools of bytes
  | PStrings of string array
  | PDictStrings of bytes * string array

type ev_block =
  { ids : int array
  ; payload : payload
  }

module ScalarMap = Map.Make (struct
  type t = scalar

  let compare = Stdlib.compare
end)

type ev_table =
  { kind : column_kind
  ; block_size : int
  ; blocks : ev_block list
  ; rows : int
  ; reverse : int list ScalarMap.t option
  }

type columnar_db = { tables : (attr * ev_table) list }

let table_rows table = table.rows
let block_len block = Array.length block.ids
let block_first block = block.ids.(0)
let block_last block = block.ids.(Array.length block.ids - 1)

let scalar_of_value = function
  | Int64 x -> SInt (Int64.to_int x)
  | Float x -> SFloat x
  | String x | Uuid x | Keyword x | Symbol x -> SString x
  | Bool x -> SBool x
  | Ref x -> SRef x
  | _ -> invalid_arg "unsupported columnar value"

let payload_at payload index =
  match payload with
  | PInts values -> SInt values.(index)
  | PFloats values -> SFloat values.(index)
  | PBools values -> SBool (Bytes.get values index = '\001')
  | PStrings values -> SString values.(index)
  | PDictStrings (codes, dict) -> SString dict.(Char.code (Bytes.get codes index))

let payload_at_ref kind payload index =
  match kind, payload_at payload index with
  | TRef, SInt e -> SRef e
  | _, value -> value

let pack_payload kind rows start len =
  match kind with
  | TInt | TRef ->
    let values = Array.make len 0 in
    for i = 0 to len - 1 do
      match snd rows.(start + i) with
      | SInt x -> values.(i) <- x
      | SRef x -> values.(i) <- x
      | _ -> invalid_arg "integer column received a non-integer value"
    done;
    PInts values
  | TFloat ->
    let values = Array.make len 0. in
    for i = 0 to len - 1 do
      match snd rows.(start + i) with
      | SFloat x -> values.(i) <- x
      | _ -> invalid_arg "float column received a non-float value"
    done;
    PFloats values
  | TBool ->
    let values = Bytes.make len '\000' in
    for i = 0 to len - 1 do
      match snd rows.(start + i) with
      | SBool x -> Bytes.set values i (if x then '\001' else '\000')
      | _ -> invalid_arg "boolean column received a non-boolean value"
    done;
    PBools values
  | TString ->
    let distinct = Hashtbl.create (min 1024 len) in
    let dictionary_rev = ref [] in
    for i = 0 to len - 1 do
      match snd rows.(start + i) with
      | SString x ->
        if not (Hashtbl.mem distinct x) then (
          Hashtbl.add distinct x (List.length !dictionary_rev);
          dictionary_rev := x :: !dictionary_rev)
      | _ -> invalid_arg "string column received a non-string value"
    done;
    let dictionary = Array.of_list (List.rev !dictionary_rev) in
    if Array.length dictionary = len then
      let values = Array.make len "" in
      for i = 0 to len - 1 do
        match snd rows.(start + i) with
        | SString x -> values.(i) <- x
        | _ -> invalid_arg "string column received a non-string value"
      done;
      PStrings values
    else if Array.length dictionary <= 256 then (
      let codes = Bytes.make len '\000' in
      for i = 0 to len - 1 do
        match snd rows.(start + i) with
        | SString x -> Bytes.set codes i (Char.chr (Hashtbl.find distinct x))
        | _ -> invalid_arg "string column received a non-string value"
      done;
      PDictStrings (codes, dictionary))
    else
      let values = Array.make len "" in
      for i = 0 to len - 1 do
        match snd rows.(start + i) with
        | SString x -> values.(i) <- x
        | _ -> invalid_arg "string column received a non-string value"
      done;
      PStrings values

let pack_block kind rows start len =
  let ids = Array.make len 0 in
  for i = 0 to len - 1 do
    ids.(i) <- fst rows.(start + i)
  done;
  { ids; payload = pack_payload kind rows start len }

let compare_scalars left right = Stdlib.compare left right

let sort_dedupe_rows rows =
  Array.sort
    (fun (le, lv) (re, rv) ->
      let by_e = compare le re in
      if by_e <> 0 then by_e else compare_scalars lv rv)
    rows;
  let write = ref 0 in
  for read = 0 to Array.length rows - 1 do
    let row = rows.(read) in
    if read = 0 || row <> rows.(read - 1) then (
      rows.(!write) <- row;
      incr write)
  done;
  Array.sub rows 0 !write

let add_reverse_entry reverse value e =
  let existing = Option.value ~default:[] (ScalarMap.find_opt value reverse) in
  ScalarMap.add value (e :: existing) reverse

let build_reverse rows =
  Array.fold_left
    (fun reverse (e, value) -> add_reverse_entry reverse value e)
    ScalarMap.empty rows

let table_of_rows kind block_size indexed rows =
  let rows = sort_dedupe_rows rows in
  let rec pack_blocks start acc =
    if start >= Array.length rows then List.rev acc
    else
      let len = min block_size (Array.length rows - start) in
      pack_blocks (start + len) (pack_block kind rows start len :: acc)
  in
  { kind
  ; block_size
  ; blocks = pack_blocks 0 []
  ; rows = Array.length rows
  ; reverse = (if indexed then Some (build_reverse rows) else None)
  }

let block_rows kind block =
  Array.init (block_len block) (fun i -> (block.ids.(i), payload_at_ref kind block.payload i))

let binary_position ids e =
  let low = ref 0 in
  let high = ref (Array.length ids) in
  while !low < !high do
    let mid = (!low + !high) / 2 in
    if ids.(mid) < e then low := mid + 1 else high := mid
  done;
  !low

let remove_once e values =
  let rec loop prefix = function
    | [] -> List.rev prefix
    | x :: rest when x = e -> List.rev_append prefix rest
    | x :: rest -> loop (x :: prefix) rest
  in
  loop [] values

let reverse_remove reverse value e =
  match ScalarMap.find_opt value reverse with
  | None -> reverse
  | Some values ->
    (match remove_once e values with
     | [] -> ScalarMap.remove value reverse
     | values -> ScalarMap.add value values reverse)

let reverse_add reverse value e = add_reverse_entry reverse value e

let update_reverse reverse old_value new_value e =
  if old_value = Some new_value then reverse
  else
  match reverse with
  | None -> None
  | Some reverse ->
    let reverse =
      match old_value with
      | Some old_value when old_value <> new_value -> reverse_remove reverse old_value e
      | _ -> reverse
    in
    Some (reverse_add reverse new_value e)

let repack_updated_block kind block_size rows =
  if Array.length rows <= block_size then [ pack_block kind rows 0 (Array.length rows) ]
  else
    let left_len = Array.length rows / 2 in
    [ pack_block kind rows 0 left_len
    ; pack_block kind rows left_len (Array.length rows - left_len)
    ]

let splice_blocks blocks first_old new_blocks =
  let rec loop prefix remaining =
    match remaining with
    | [] -> invalid_arg "columnar block not found"
    | block :: rest when block == first_old -> List.rev_append prefix (new_blocks @ rest)
    | block :: rest -> loop (block :: prefix) rest
  in
  loop [] blocks

let copy_with array position value =
  let copy = Array.copy array in
  copy.(position) <- value;
  copy

let insert_array array position value =
  let len = Array.length array in
  let out = Array.make (len + 1) value in
  Array.blit array 0 out 0 position;
  if position < len then Array.blit array position out (position + 1) (len - position);
  out

let insert_bytes bytes position byte =
  let len = Bytes.length bytes in
  let out = Bytes.make (len + 1) byte in
  Bytes.blit bytes 0 out 0 position;
  if position < len then Bytes.blit bytes position out (position + 1) (len - position);
  out

let dictionary_code dictionary value =
  let rec loop index =
    if index >= Array.length dictionary then None
    else if dictionary.(index) = value then Some index
    else loop (index + 1)
  in
  loop 0

let int_of_int_value = function
  | SInt x | SRef x -> Some x
  | _ -> None

let payload_replace payload position value =
  match payload, value with
  | PInts values, (SInt _ | SRef _) ->
    (match int_of_int_value value with
     | Some x -> Some (PInts (copy_with values position x))
     | None -> None)
  | PFloats values, SFloat x -> Some (PFloats (copy_with values position x))
  | PBools values, SBool x -> Some (PBools (Bytes.copy values |> fun copy -> Bytes.set copy position (if x then '\001' else '\000'); copy))
  | PStrings values, SString x -> Some (PStrings (copy_with values position x))
  | PDictStrings (codes, dictionary), SString x ->
    (match dictionary_code dictionary x with
     | Some code ->
       let copy = Bytes.copy codes in
       Bytes.set copy position (Char.chr code);
       Some (PDictStrings (copy, dictionary))
     | None -> None)
  | _ -> None

let payload_insert payload position value =
  match payload, value with
  | PInts values, (SInt _ | SRef _) ->
    (match int_of_int_value value with
     | Some x -> Some (PInts (insert_array values position x))
     | None -> None)
  | PFloats values, SFloat x -> Some (PFloats (insert_array values position x))
  | PBools values, SBool x -> Some (PBools (insert_bytes values position (if x then '\001' else '\000')))
  | PStrings values, SString x -> Some (PStrings (insert_array values position x))
  | PDictStrings (codes, dictionary), SString x ->
    (match dictionary_code dictionary x with
     | Some code -> Some (PDictStrings (insert_bytes codes position (Char.chr code), dictionary))
     | None -> None)
  | _ -> None

let upsert_table table e value =
  let rec choose = function
    | [] -> None
    | [ block ] -> Some block
    | block1 :: block2 :: _ when e < block_first block2 -> Some block1
    | _ :: rest -> choose rest
  in
  let target =
    match table.blocks with
    | [] -> None
    | first :: _ when e < block_first first -> Some first
    | _ -> choose table.blocks
  in
  match target with
  | None ->
    let rows = [| e, value |] in
    { table with
      blocks = [ pack_block table.kind rows 0 1 ]
    ; rows = 1
    ; reverse = update_reverse table.reverse None value e
    }
  | Some block ->
    let position = binary_position block.ids e in
    let exists = position < block_len block && block.ids.(position) = e in
    let old_value = if exists then Some (payload_at_ref table.kind block.payload position) else None in
    let direct_block =
      if exists then
        match payload_replace block.payload position value with
        | Some payload -> Some { block with payload }
        | None -> None
      else if block_len block < table.block_size then
        match payload_insert block.payload position value with
        | Some payload -> Some { ids = insert_array block.ids position e; payload }
        | None -> None
      else None
    in
    let new_blocks =
      match direct_block with
      | Some block -> [ block ]
      | None ->
        let rows = block_rows table.kind block in
        let rows =
          if exists then (
            rows.(position) <- (e, value);
            rows)
          else
            let out = Array.make (Array.length rows + 1) (e, value) in
            Array.blit rows 0 out 0 position;
            if position < Array.length rows then
              Array.blit rows position out (position + 1) (Array.length rows - position);
            out
        in
        repack_updated_block table.kind table.block_size rows
    in
    { table with
      blocks = splice_blocks table.blocks block new_blocks
    ; rows = table.rows + (if exists then 0 else 1)
    ; reverse = update_reverse table.reverse old_value value e
    }

let lookup_in_block kind block e =
  let position = binary_position block.ids e in
  if position < block_len block && block.ids.(position) = e then
    Some (payload_at_ref kind block.payload position)
  else None

let rec lookup_block kind blocks e =
  match blocks with
  | [] -> None
  | block :: rest ->
    if e < block_first block then None
    else if e <= block_last block then lookup_in_block kind block e
    else lookup_block kind rest e

let table_lookup table e = lookup_block table.kind table.blocks e

let table_exact_ids table value =
  match table.reverse with
  | Some reverse -> Option.value ~default:[] (ScalarMap.find_opt value reverse)
  | None ->
    List.fold_left
      (fun acc block ->
        let found = ref acc in
        for i = 0 to block_len block - 1 do
          if payload_at_ref table.kind block.payload i = value then found := block.ids.(i) :: !found
        done;
        !found)
      [] table.blocks

let columnar_load schema rows_by_attr =
  { tables =
      List.map
        (fun spec ->
          let rows = Option.value ~default:[||] (Hashtbl.find_opt rows_by_attr spec.cattr) in
          spec.cattr, table_of_rows spec.ckind 512 spec.cindexed rows)
        schema
  }

let stage_columnar_tx schema tx =
  let rows_by_attr = Hashtbl.create 16 in
  let tempids = Hashtbl.create 1024 in
  let next_eid = ref 0 in
  let resolve_or_alloc = function
    | Temp_id id ->
      (match Hashtbl.find_opt tempids id with
       | Some e -> e
       | None ->
         incr next_eid;
         Hashtbl.add tempids id !next_eid;
         !next_eid)
    | Entity_id e -> e
    | Ident _ | CurrentTx | Lookup_ref _ -> invalid_arg "unsupported initial-load entity reference"
  in
  List.iter
    (function
      | Entity entity ->
        (match entity.db_id with
         | Some entity_ref -> ignore (resolve_or_alloc entity_ref)
         | None -> invalid_arg "entity map requires db/id")
      | _ -> ())
    tx;
  let add_row attr e value =
    let rows = Option.value ~default:[] (Hashtbl.find_opt rows_by_attr attr) in
    Hashtbl.replace rows_by_attr attr ((e, scalar_of_value value) :: rows)
  in
  let rec resolve_value = function
    | Ref_to entity_ref -> Ref (resolve_or_alloc entity_ref)
    | value -> value
  and add_tx_value e attr = function
    | One_value value -> add_row attr e (resolve_value value)
    | Many_values values -> List.iter (fun value -> add_row attr e (resolve_value value)) values
    | One_entity _ | Many_entities _ -> invalid_arg "nested entity maps are not supported by this prototype"
  in
  List.iter
    (function
      | Entity entity ->
        let e =
          match entity.db_id with
          | Some entity_ref -> resolve_or_alloc entity_ref
          | None -> invalid_arg "entity map requires db/id"
        in
        List.iter (fun (attr, tx_value) -> add_tx_value e attr tx_value) entity.attrs
      | Add (entity_ref, attr, value) -> add_row attr (resolve_or_alloc entity_ref) (resolve_value value)
      | _ -> invalid_arg "unsupported initial-load operation")
    tx;
  let arrays_by_attr = Hashtbl.create 16 in
  Hashtbl.iter (fun attr rows -> Hashtbl.add arrays_by_attr attr (Array.of_list (List.rev rows))) rows_by_attr;
  columnar_load schema arrays_by_attr

let columnar_set db attr e value =
  let rec loop prefix = function
    | [] -> invalid_arg ("unknown columnar attribute: " ^ attr)
    | (name, table) :: rest when name = attr ->
      List.rev_append prefix ((name, upsert_table table e value) :: rest)
    | entry :: rest -> loop (entry :: prefix) rest
  in
  { tables = loop [] db.tables }

let columnar_apply_tx _schema db tx =
  let tempids = Hashtbl.create 8 in
  let next_eid = ref (1 + List.fold_left (fun acc (_, table) ->
      List.fold_left (fun acc block -> max acc (block_last block)) acc table.blocks) 0 db.tables) in
  let resolve = function
    | Entity_id e -> e
    | Temp_id id ->
      (match Hashtbl.find_opt tempids id with
       | Some e -> e
       | None ->
         let e = !next_eid in
         incr next_eid;
         Hashtbl.add tempids id e;
         e)
    | Lookup_ref (attr, value) ->
      let table = List.assoc attr db.tables in
      (match table_exact_ids table (scalar_of_value value) with
       | e :: _ -> e
       | [] -> invalid_arg "lookup-ref not found")
    | Ident _ | CurrentTx -> invalid_arg "unsupported entity reference"
  in
  List.fold_left
    (fun db op ->
      match op with
      | Add (entity_ref, attr, value) ->
        columnar_set db attr (resolve entity_ref) (scalar_of_value value)
      | Entity entity ->
        let e =
          match entity.db_id with
          | Some entity_ref -> resolve entity_ref
          | None -> invalid_arg "entity map requires db/id"
        in
        List.fold_left
          (fun db (attr, tx_value) ->
            match tx_value with
            | One_value value -> columnar_set db attr e (scalar_of_value value)
            | Many_values values ->
              List.fold_left (fun db value -> columnar_set db attr e (scalar_of_value value)) db values
            | One_entity _ | Many_entities _ -> invalid_arg "nested entity maps are not supported")
          db entity.attrs
      | _ -> invalid_arg "unsupported columnar transaction operation")
    db tx

let columnar_row_count db =
  List.fold_left (fun total (_, table) -> total + table_rows table) 0 db.tables

let columnar_pull db e =
  List.filter_map
    (fun (attr, table) ->
      match table_lookup table e with
      | Some value -> Some (attr, value)
      | None -> None)
    db.tables

let count_float_where table threshold =
  let count = ref 0 in
  List.iter
    (fun block ->
      match block.payload with
      | PFloats values ->
        for i = 0 to Array.length values - 1 do
          if values.(i) >= threshold then incr count
        done
      | _ -> invalid_arg "not a float column")
    table.blocks;
  !count

let count_string_prefix table prefix =
  let prefix_len = String.length prefix in
  let matches s = String.length s >= prefix_len && String.sub s 0 prefix_len = prefix in
  let count = ref 0 in
  List.iter
    (fun block ->
      match block.payload with
      | PStrings values ->
        for i = 0 to Array.length values - 1 do
          if matches values.(i) then incr count
        done
      | PDictStrings (codes, dictionary) ->
        let good = Array.map matches dictionary in
        for i = 0 to Bytes.length codes - 1 do
          if good.(Char.code (Bytes.get codes i)) then incr count
        done
      | _ -> invalid_arg "not a string column")
    table.blocks;
  !count

(* Binary block encoding. IDs and references use fixed uint32 little-endian,
   mirroring the re-frame2-dataflow typed buffers rather than delta-compressing
   them; strings use length-prefixed UTF-8 bytes. *)
let add_uvarint buffer value =
  let rec loop value =
    let byte = value land 0x7f in
    let rest = value lsr 7 in
    if rest = 0 then Buffer.add_char buffer (Char.chr byte)
    else (
      Buffer.add_char buffer (Char.chr (byte lor 0x80));
      loop rest)
  in
  loop value

let add_fixed32 buffer value =
  for shift = 0 to 3 do
    Buffer.add_char buffer (Char.chr ((value lsr (shift * 8)) land 0xff))
  done

let add_fixed64 buffer value =
  for shift = 0 to 7 do
    Buffer.add_char buffer (Char.chr Int64.(to_int (logand (shift_right value (shift * 8)) 0xffL)))
  done

let add_string buffer value =
  add_uvarint buffer (String.length value);
  Buffer.add_string buffer value

let encode_block block =
  let buffer = Buffer.create (256 + (block_len block * 8)) in
  let n = block_len block in
  add_uvarint buffer n;
  Array.iter (add_fixed32 buffer) block.ids;
  (match block.payload with
   | PInts values ->
     Buffer.add_char buffer 'i';
     Array.iter (fun x -> add_fixed64 buffer (Int64.of_int x)) values
   | PFloats values ->
     Buffer.add_char buffer 'f';
     Array.iter (fun x -> add_fixed64 buffer (Int64.bits_of_float x)) values
   | PBools values ->
     Buffer.add_char buffer 'b';
     Buffer.add_bytes buffer values
   | PStrings values ->
     Buffer.add_char buffer 's';
     Array.iter (add_string buffer) values
   | PDictStrings (codes, dictionary) ->
     Buffer.add_char buffer 'd';
     add_uvarint buffer (Array.length dictionary);
     Array.iter (add_string buffer) dictionary;
     Buffer.add_bytes buffer codes);
  Buffer.contents buffer

type cursor = { bytes : string; mutable position : int }

let cursor_byte cursor =
  if cursor.position >= String.length cursor.bytes then invalid_arg "truncated columnar block";
  let byte = Char.code cursor.bytes.[cursor.position] in
  cursor.position <- cursor.position + 1;
  byte

let read_uvarint cursor =
  let rec loop shift value =
    let byte = cursor_byte cursor in
    let value = value lor ((byte land 0x7f) lsl shift) in
    if byte land 0x80 = 0 then value else loop (shift + 7) value
  in
  loop 0 0

let read_fixed32 cursor =
  let value = ref 0 in
  for shift = 0 to 3 do
    value := !value lor (cursor_byte cursor lsl (shift * 8))
  done;
  !value

let read_fixed64 cursor =
  let value = ref 0L in
  for shift = 0 to 7 do
    value := Int64.(logor !value (shift_left (of_int (cursor_byte cursor)) (shift * 8)))
  done;
  !value

let read_string cursor =
  let len = read_uvarint cursor in
  if cursor.position + len > String.length cursor.bytes then invalid_arg "truncated columnar string";
  let value = String.sub cursor.bytes cursor.position len in
  cursor.position <- cursor.position + len;
  value

let decode_block bytes =
  let cursor = { bytes; position = 0 } in
  let n = read_uvarint cursor in
  let ids = Array.init n (fun _ -> read_fixed32 cursor) in
  let payload =
    match Char.chr (cursor_byte cursor) with
    | 'i' -> PInts (Array.init n (fun _ -> Int64.to_int (read_fixed64 cursor)))
    | 'f' -> PFloats (Array.init n (fun _ -> Int64.float_of_bits (read_fixed64 cursor)))
    | 'b' ->
      let values = Bytes.make n '\000' in
      for i = 0 to n - 1 do
        Bytes.set values i (Char.chr (cursor_byte cursor))
      done;
      PBools values
    | 's' -> PStrings (Array.init n (fun _ -> read_string cursor))
    | 'd' ->
      let dict_len = read_uvarint cursor in
      let dictionary = Array.init dict_len (fun _ -> read_string cursor) in
      let codes = Bytes.make n '\000' in
      for i = 0 to n - 1 do
        Bytes.set codes i (Char.chr (cursor_byte cursor))
      done;
      PDictStrings (codes, dictionary)
    | tag -> invalid_arg (Printf.sprintf "unknown columnar payload tag %C" tag)
  in
  if cursor.position <> String.length bytes then invalid_arg "trailing bytes in columnar block";
  { ids; payload }

let sqlite_check rc =
  if not (Sqlite3.Rc.is_success rc) then
    failwith ("SQLite error: " ^ Sqlite3.Rc.to_string rc)

let sqlite_exec db sql = sqlite_check (Sqlite3.exec db sql)

let kind_code = function
  | TInt -> 1
  | TFloat -> 2
  | TString -> 3
  | TBool -> 4
  | TRef -> 5

let kind_of_code = function
  | 1 -> TInt
  | 2 -> TFloat
  | 3 -> TString
  | 4 -> TBool
  | 5 -> TRef
  | code -> invalid_arg ("unknown column kind " ^ string_of_int code)

let columnar_sqlite_save db path =
  if Sys.file_exists path then Sys.remove path;
  let sqlite = Sqlite3.db_open path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close sqlite))
    (fun () ->
      sqlite_exec sqlite "create table schema_meta (attr text primary key, kind integer not null, indexed integer not null, block_size integer not null);";
      sqlite_exec sqlite "create table blocks (attr text not null, block_index integer not null, first_e integer not null, rows integer not null, payload blob not null, primary key (attr, block_index)) without rowid;";
      sqlite_exec sqlite "begin immediate transaction;";
      let schema_stmt =
        Sqlite3.prepare sqlite "insert into schema_meta (attr, kind, indexed, block_size) values (?, ?, ?, ?);"
      in
      let block_stmt =
        Sqlite3.prepare sqlite "insert into blocks (attr, block_index, first_e, rows, payload) values (?, ?, ?, ?, ?);"
      in
      List.iter
        (fun (attr, table) ->
          sqlite_check (Sqlite3.reset schema_stmt);
          sqlite_check (Sqlite3.clear_bindings schema_stmt);
          sqlite_check (Sqlite3.bind_text schema_stmt 1 attr);
          sqlite_check (Sqlite3.bind_int schema_stmt 2 (kind_code table.kind));
          sqlite_check (Sqlite3.bind_int schema_stmt 3 (if table.reverse = None then 0 else 1));
          sqlite_check (Sqlite3.bind_int schema_stmt 4 table.block_size);
          sqlite_check (Sqlite3.step schema_stmt);
          List.iteri
            (fun block_index block ->
              sqlite_check (Sqlite3.reset block_stmt);
              sqlite_check (Sqlite3.clear_bindings block_stmt);
              sqlite_check (Sqlite3.bind_text block_stmt 1 attr);
              sqlite_check (Sqlite3.bind_int block_stmt 2 block_index);
              sqlite_check (Sqlite3.bind_int block_stmt 3 (block_first block));
              sqlite_check (Sqlite3.bind_int block_stmt 4 (block_len block));
              sqlite_check (Sqlite3.bind_blob block_stmt 5 (encode_block block));
              sqlite_check (Sqlite3.step block_stmt))
            table.blocks)
        db.tables;
      ignore (Sqlite3.finalize schema_stmt);
      ignore (Sqlite3.finalize block_stmt);
      sqlite_exec sqlite "commit transaction;")

let sqlite_rows path table =
  let sqlite = Sqlite3.db_open path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close sqlite))
    (fun () ->
      let stmt = Sqlite3.prepare sqlite ("select count(*) from " ^ table ^ ";") in
      let result =
        match Sqlite3.step stmt with
        | Sqlite3.Rc.ROW -> Sqlite3.column_int stmt 0
        | rc -> failwith ("SQLite count failed: " ^ Sqlite3.Rc.to_string rc)
      in
      ignore (Sqlite3.finalize stmt);
      result)

let table_from_blocks kind block_size indexed blocks rows =
  let reverse =
    if indexed then (
      let row_array = Array.make rows (0, SInt 0) in
      let offset = ref 0 in
      List.iter
        (fun block ->
          for i = 0 to block_len block - 1 do
            row_array.(!offset) <- (block.ids.(i), payload_at_ref kind block.payload i);
            incr offset
          done)
        blocks;
      Some (build_reverse row_array))
    else None
  in
  { kind; block_size; blocks; rows; reverse }

let columnar_sqlite_restore path =
  let sqlite = Sqlite3.db_open path in
  Fun.protect
    ~finally:(fun () -> ignore (Sqlite3.db_close sqlite))
    (fun () ->
      let meta_stmt =
        Sqlite3.prepare sqlite "select attr, kind, indexed, block_size from schema_meta order by attr;"
      in
      let rec read_meta acc =
        match Sqlite3.step meta_stmt with
        | Sqlite3.Rc.ROW ->
          read_meta
            (( Sqlite3.column_text meta_stmt 0
             , kind_of_code (Sqlite3.column_int meta_stmt 1)
             , Sqlite3.column_int meta_stmt 2 <> 0
             , Sqlite3.column_int meta_stmt 3 )
            :: acc)
        | Sqlite3.Rc.DONE -> List.rev acc
        | rc -> failwith ("SQLite schema read failed: " ^ Sqlite3.Rc.to_string rc)
      in
      let metas = read_meta [] in
      ignore (Sqlite3.finalize meta_stmt);
      let tables =
        List.map
          (fun (attr, kind, indexed, block_size) ->
            let stmt =
              Sqlite3.prepare sqlite "select payload from blocks where attr = ? order by block_index;"
            in
            sqlite_check (Sqlite3.bind_text stmt 1 attr);
            let rec read_blocks acc rows =
              match Sqlite3.step stmt with
              | Sqlite3.Rc.ROW ->
                let block = decode_block (Sqlite3.column_blob stmt 0) in
                read_blocks (block :: acc) (rows + block_len block)
              | Sqlite3.Rc.DONE -> (List.rev acc, rows)
              | rc -> failwith ("SQLite block read failed: " ^ Sqlite3.Rc.to_string rc)
            in
            let blocks, rows = read_blocks [] 0 in
            ignore (Sqlite3.finalize stmt);
            (attr, table_from_blocks kind block_size indexed blocks rows))
          metas
      in
      { tables })

let remove_tree path =
  if Sys.file_exists path then
    ignore (Sys.command ("rm -rf -- " ^ Filename.quote path))

let lmdb_key_value_count db =
  List.fold_left (fun count (_, table) -> count + List.length table.blocks) (List.length db.tables) db.tables

let columnar_lmdb_save db dir =
  remove_tree dir;
  Unix.mkdir dir 0o755;
  let env = Lmdb.Env.create Lmdb.Rw ~map_size:1_073_741_824 dir in
  Fun.protect
    ~finally:(fun () -> Lmdb.Env.close env)
    (fun () ->
      let map = Lmdb.Map.create Lmdb.Map.Nodup ~key:Lmdb.Conv.string ~value:Lmdb.Conv.string env in
      ignore
        (Lmdb.Txn.go Lmdb.Rw env (fun txn ->
             List.iter
               (fun (attr, table) ->
                 let meta = Printf.sprintf "%d;%d;%d" (kind_code table.kind) (if table.reverse = None then 0 else 1) table.block_size in
                 Lmdb.Map.set ~txn map ("s/" ^ attr) meta;
                 List.iteri
                   (fun block_index block ->
                     let key = Printf.sprintf "b/%s/%08d" attr block_index in
                     Lmdb.Map.set ~txn map key (encode_block block))
                   table.blocks)
               db.tables));
      Lmdb.Env.sync ~force:true env)

let columnar_lmdb_restore dir =
  let env = Lmdb.Env.create Lmdb.Ro ~map_size:1_073_741_824 dir in
  Fun.protect
    ~finally:(fun () -> Lmdb.Env.close env)
    (fun () ->
      let map = Lmdb.Map.open_existing Lmdb.Map.Nodup ~key:Lmdb.Conv.string ~value:Lmdb.Conv.string env in
      let next = Lmdb.Map.to_dispenser map in
      let rec drain acc =
        match next () with
        | Some entry -> drain (entry :: acc)
        | None -> List.rev acc
      in
      let entries = drain [] in
      let schema = Hashtbl.create 8 in
      let blocks_by_attr = Hashtbl.create 8 in
      List.iter
        (fun (key, value) ->
          if String.length key > 2 && String.sub key 0 2 = "s/" then
            let attr = String.sub key 2 (String.length key - 2) in
            (match String.split_on_char ';' value with
             | [ kind; indexed; block_size ] ->
               Hashtbl.add schema attr (kind_of_code (int_of_string kind), int_of_string indexed <> 0, int_of_string block_size)
             | _ -> invalid_arg "invalid LMDB schema entry")
          else if String.length key > 2 && String.sub key 0 2 = "b/" then
            let rest = String.sub key 2 (String.length key - 2) in
            match String.rindex_opt rest '/' with
            | Some slash ->
              let attr = String.sub rest 0 slash in
              let blocks = Option.value ~default:[] (Hashtbl.find_opt blocks_by_attr attr) in
              Hashtbl.replace blocks_by_attr attr (decode_block value :: blocks)
            | None -> invalid_arg "invalid LMDB block key"
          else invalid_arg "unknown LMDB key")
        entries;
      let tables =
        Hashtbl.fold
          (fun attr (kind, indexed, block_size) acc ->
            let blocks =
              Option.value ~default:[] (Hashtbl.find_opt blocks_by_attr attr)
              |> List.rev
            in
            let rows = List.fold_left (fun total block -> total + block_len block) 0 blocks in
            (attr, table_from_blocks kind block_size indexed blocks rows) :: acc)
          schema []
      in
      { tables })

let columnar_lmdb_file dir = Filename.concat dir "data.mdb"

(* Benchmark data matches persistent_sqlite.ml: five cardinality-one attributes
   per block entity. *)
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

let unique_identity = { indexed with unique = Some Identity }

let datascript_schema =
  [ "block/id", unique_identity
  ; "block/journal-day", indexed
  ; "block/content", indexed
  ; "block/order", indexed
  ; "block/collapsed", indexed
  ]

let columnar_schema =
  [ { cattr = "block/id"; ckind = TString; cindexed = true }
  ; { cattr = "block/journal-day"; ckind = TString; cindexed = false }
  ; { cattr = "block/content"; ckind = TString; cindexed = false }
  ; { cattr = "block/order"; ckind = TFloat; cindexed = false }
  ; { cattr = "block/collapsed"; ckind = TBool; cindexed = false }
  ]

let block_tx count =
  List.init count (fun index ->
      let i = index + 1 in
      Entity
        { db_id = Some (Temp_id (Printf.sprintf "block-%05d" i))
        ; attrs =
            [ "block/id", One_value (String (Printf.sprintf "block-%05d" i))
            ; "block/journal-day", One_value (String "2026-06-27")
            ; "block/content", One_value (String (Printf.sprintf "Block %05d" i))
            ; "block/order", One_value (Float (Float.of_int i))
            ; "block/collapsed", One_value (Bool false)
            ]
        })

let add_block_tx id order =
  [ Entity
      { db_id = Some (Temp_id id)
      ; attrs =
          [ "block/id", One_value (String id)
          ; "block/journal-day", One_value (String "2026-06-27")
          ; "block/content", One_value (String id)
          ; "block/order", One_value (Float order)
          ; "block/collapsed", One_value (Bool false)
          ]
      }
  ]

let update_content_tx id content =
  [ Add (Lookup_ref ("block/id", String id), "block/content", String content) ]

let now_ms () = Unix.gettimeofday () *. 1000.

let time_once label f =
  let start = now_ms () in
  let result = f () in
  Printf.printf "%s\t%.3f\n%!" label (now_ms () -. start);
  result

let blackhole = ref 0
let consume x =
  blackhole := (!blackhole + x) land 0x3fffffff;
  x

let median values =
  let sorted = List.sort Float.compare values in
  List.nth sorted (List.length sorted / 2)

let bench_repeated_batch label samples iterations f =
  ignore (f ());
  let timings =
    List.init samples (fun _ ->
        let start = now_ms () in
        for _ = 1 to iterations do
          ignore (f ())
        done;
        (now_ms () -. start) /. Float.of_int iterations)
  in
  Printf.printf "%s\t%.5f\n%!" label (median timings)

let expect_equal label left right =
  if left <> right then
    failwith (Printf.sprintf "%s mismatch: engine=%d columnar=%d" label left right)

let seq_count seq = Seq.fold_left (fun count _ -> count + 1) 0 seq

let datascript_count_order db threshold =
  datoms db Avet ~a:"block/order" ()
  |> Seq.fold_left
       (fun count datom ->
         match datom.v with
         | Float value when value >= threshold -> count + 1
         | _ -> count)
       0

let datascript_count_prefix db prefix =
  let prefix_len = String.length prefix in
  datoms db Avet ~a:"block/content" ()
  |> Seq.fold_left
       (fun count datom ->
         match datom.v with
         | String value when String.length value >= prefix_len && String.sub value 0 prefix_len = prefix -> count + 1
         | _ -> count)
       0

let datascript_exact_count db value =
  seq_count (datoms db Avet ~a:"block/id" ~v:(String value) ())

let datascript_pull_width db e =
  match entity db (Entity_id e) with
  | Some ent -> List.length (entity_attrs ent)
  | None -> 0

let sqlite_count_kvs path = sqlite_rows path "kvs"
let sqlite_count_columnar_blocks path = sqlite_rows path "blocks"

let file_size path = if Sys.file_exists path then (Unix.stat path).st_size else 0
let remove_if_exists path = if Sys.file_exists path then Sys.remove path

let run_size size =
  Printf.printf "size\t%d\n%!" size;
  let tx = block_tx size in
  let ds_db =
    time_once "engine-memory-build" (fun () -> db_with tx (empty_db ~schema:datascript_schema ()))
  in
  let col_db =
    time_once "columnar-memory-build" (fun () -> stage_columnar_tx columnar_schema tx)
  in
  Printf.printf "engine-datoms\t%d\n%!" (seq_count (datoms ds_db Eavt ()));
  Printf.printf "columnar-rows\t%d\n%!" (columnar_row_count col_db);

  let ds_db =
    time_once "engine-add-one" (fun () -> db_with (add_block_tx "block-new" (Float.of_int (size + 1))) ds_db)
  in
  let col_db =
    time_once "columnar-add-one" (fun () -> columnar_apply_tx columnar_schema col_db (add_block_tx "block-new" (Float.of_int (size + 1))))
  in
  let update_id = if size > 0 then "block-00001" else "block-new" in
  let ds_db =
    time_once "engine-update-one" (fun () -> db_with (update_content_tx update_id "Edited") ds_db)
  in
  let col_db =
    time_once "columnar-update-one" (fun () -> columnar_apply_tx columnar_schema col_db (update_content_tx update_id "Edited"))
  in

  let threshold = Float.of_int (size / 2) in
  let order_count_engine = datascript_count_order ds_db threshold in
  let order_count_col = count_float_where (List.assoc "block/order" col_db.tables) threshold in
  expect_equal "order scan count" order_count_engine order_count_col;
  let exact_count_engine = datascript_exact_count ds_db "block-00042" in
  let exact_count_col = List.length (table_exact_ids (List.assoc "block/id" col_db.tables) (SString "block-00042")) in
  expect_equal "exact id count" exact_count_engine exact_count_col;
  let prefix_count_engine = datascript_count_prefix ds_db "Block 007" in
  let prefix_count_col = count_string_prefix (List.assoc "block/content" col_db.tables) "Block 007" in
  expect_equal "content prefix count" prefix_count_engine prefix_count_col;
  let pull_e = max 1 (size / 2) in
  expect_equal "pull width" (datascript_pull_width ds_db pull_e) (List.length (columnar_pull col_db pull_e));
  bench_repeated_batch "engine-scan-order-count" 7 20 (fun () -> consume (datascript_count_order ds_db threshold));
  bench_repeated_batch "columnar-scan-order-count" 7 20 (fun () ->
      consume (count_float_where (List.assoc "block/order" col_db.tables) threshold));
  bench_repeated_batch "engine-exact-id" 7 1000 (fun () -> consume (datascript_exact_count ds_db "block-00042"));
  bench_repeated_batch "columnar-exact-id" 7 1000 (fun () ->
      consume (List.length (table_exact_ids (List.assoc "block/id" col_db.tables) (SString "block-00042"))));
  bench_repeated_batch "engine-prefix-content" 7 20 (fun () -> consume (datascript_count_prefix ds_db "Block 007"));
  bench_repeated_batch "columnar-prefix-content" 7 20 (fun () ->
      consume (count_string_prefix (List.assoc "block/content" col_db.tables) "Block 007"));
  bench_repeated_batch "engine-pull-entity" 7 1000 (fun () -> consume (datascript_pull_width ds_db pull_e));
  bench_repeated_batch "columnar-pull-entity" 7 1000 (fun () -> consume (List.length (columnar_pull col_db pull_e)));

  let engine_path = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "columnar-engine-%d-%d.sqlite3" (Unix.getpid ()) size) in
  let col_path = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "columnar-ev-%d-%d.sqlite3" (Unix.getpid ()) size) in
  let lmdb_dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "columnar-ev-%d-%d-lmdb" (Unix.getpid ()) size) in
  remove_if_exists engine_path;
  remove_if_exists col_path;
  remove_tree lmdb_dir;
  let session = Datascript_sqlite.open_session engine_path in
  Fun.protect
    ~finally:(fun () ->
      Datascript_sqlite.close session;
      remove_if_exists engine_path;
      remove_if_exists col_path;
      remove_tree lmdb_dir)
    (fun () ->
      let storage = Datascript_sqlite.storage session in
      let stored_ds = time_once "engine-sqlite-store" (fun () -> store ~storage ds_db) in
      ignore stored_ds;
      Printf.printf "engine-sqlite-kvs-rows\t%d\n%!" (sqlite_count_kvs engine_path);
      Printf.printf "engine-sqlite-file-bytes\t%d\n%!" (file_size engine_path);
      time_once "columnar-sqlite-store" (fun () -> columnar_sqlite_save col_db col_path);
      Printf.printf "columnar-sqlite-block-rows\t%d\n%!" (sqlite_count_columnar_blocks col_path);
      Printf.printf "columnar-sqlite-file-bytes\t%d\n%!" (file_size col_path);
      let engine_restored_rows =
        time_once "engine-sqlite-restore" (fun () ->
            match restore storage with
            | Some restored -> consume (seq_count (datoms restored Eavt ()))
            | None -> failwith "engine restore failed")
      in
      let columnar_restored_rows =
        time_once "columnar-sqlite-restore" (fun () ->
            let restored = columnar_sqlite_restore col_path in
            consume (columnar_row_count restored))
      in
      expect_equal "restored row count" engine_restored_rows columnar_restored_rows;
      time_once "columnar-lmdb-store" (fun () -> columnar_lmdb_save col_db lmdb_dir);
      Printf.printf "columnar-lmdb-kv-rows\t%d\n%!" (lmdb_key_value_count col_db);
      Printf.printf "columnar-lmdb-file-bytes\t%d\n%!" (file_size (columnar_lmdb_file lmdb_dir));
      let lmdb_restored_rows =
        time_once "columnar-lmdb-restore" (fun () ->
            let restored = columnar_lmdb_restore lmdb_dir in
            consume (columnar_row_count restored))
      in
      expect_equal "LMDB restored row count" engine_restored_rows lmdb_restored_rows)

let parse_sizes () =
  let rec loop sizes = function
    | [] -> List.rev sizes
    | "--size" :: size :: rest -> loop (int_of_string size :: sizes) rest
    | "--sizes" :: value :: rest ->
      let parsed =
        value
        |> String.split_on_char ','
        |> List.filter (fun value -> String.length value > 0)
        |> List.map int_of_string
      in
      loop (List.rev_append parsed sizes) rest
    | arg :: _ -> invalid_arg ("unknown benchmark argument: " ^ arg)
  in
  match loop [] (Sys.argv |> Array.to_list |> List.tl) with
  | [] -> [ 1000; 5000 ]
  | sizes -> sizes

let () = List.iter run_size (parse_sizes ())
