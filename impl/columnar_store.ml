open Datascript_types

let default_block_size = 256

let insert_array array position value =
  let len = Array.length array in
  let out = Array.make (len + 1) value in
  Array.blit array 0 out 0 position;
  if position < len then Array.blit array position out (position + 1) (len - position);
  out

let remove_array array position =
  let len = Array.length array in
  if len = 1 then [||]
  else
    let out = Array.make (len - 1) array.(0) in
    Array.blit array 0 out 0 position;
    if position + 1 < len then Array.blit array (position + 1) out position (len - position - 1);
    out

let splice_array array position remove_count insert =
  let len = Array.length array in
  let insert_len = Array.length insert in
  let out_len = len - remove_count + insert_len in
  if out_len = 0 then [||]
  else
    let seed =
      if len > 0 then array.(0)
      else if insert_len > 0 then insert.(0)
      else invalid_arg "splice_array: empty result"
    in
    let out = Array.make out_len seed in
    Array.blit array 0 out 0 position;
    Array.blit insert 0 out position insert_len;
    let tail_position = position + remove_count in
    let tail_len = len - tail_position in
    if tail_len > 0 then Array.blit array tail_position out (position + insert_len) tail_len;
    out

let starts_of_blocks length_of blocks =
  let out = Array.make (Array.length blocks) 0 in
  let start = ref 0 in
  Array.iteri
    (fun index block ->
      out.(index) <- !start;
      start := !start + length_of block)
    blocks;
  out

let force_ev_block block =
  match block.cev_load with
  | None -> ()
  | Some load ->
    let loaded = load () in
    block.cev_entities <- loaded.cev_entities;
    block.cev_values <- loaded.cev_values;
    block.cev_txs <- loaded.cev_txs;
    block.cev_added <- loaded.cev_added;
    block.cev_load <- None

let force_av_block block =
  match block.cav_load with
  | None -> ()
  | Some load ->
    let loaded = load () in
    block.cav_values <- loaded.cav_values;
    block.cav_entities <- loaded.cav_entities;
    block.cav_txs <- loaded.cav_txs;
    block.cav_added <- loaded.cav_added;
    block.cav_load <- None

let ev_len block = block.cev_rows
let av_len block = block.cav_rows
let ev_starts blocks = starts_of_blocks ev_len blocks
let av_starts blocks = starts_of_blocks av_len blocks

let compare_ev_key e1 v1 tx1 e2 v2 tx2 =
  let cmp = compare e1 e2 in
  if cmp <> 0 then cmp
  else
    let cmp = Util.compare_value v1 v2 in
    if cmp <> 0 then cmp else compare tx1 tx2

let compare_av_key v1 e1 tx1 v2 e2 tx2 =
  let cmp = Util.compare_value v1 v2 in
  if cmp <> 0 then cmp
  else
    let cmp = compare e1 e2 in
    if cmp <> 0 then cmp else compare tx1 tx2

let ev_key block index =
  force_ev_block block;
  block.cev_entities.(index), block.cev_values.(index), block.cev_txs.(index)

let av_key block index =
  force_av_block block;
  block.cav_values.(index), block.cav_entities.(index), block.cav_txs.(index)

let binary_position compare_key key length key_at =
  let low = ref 0 in
  let high = ref length in
  while !low < !high do
    let middle = (!low + !high) / 2 in
    if compare_key (key_at middle) key < 0 then low := middle + 1 else high := middle
  done;
  let position = !low in
  if position < length && compare_key (key_at position) key = 0 then `Found position else `Insert position

let find_ev_position block e v tx =
  binary_position
    (fun (e1, v1, tx1) (e2, v2, tx2) -> compare_ev_key e1 v1 tx1 e2 v2 tx2)
    (e, v, tx)
    (ev_len block)
    (ev_key block)

let find_av_position block v e tx =
  binary_position
    (fun (v1, e1, tx1) (v2, e2, tx2) -> compare_av_key v1 e1 tx1 v2 e2 tx2)
    (v, e, tx)
    (av_len block)
    (av_key block)

let make_ev_block entities values txs added =
  { cev_entities = entities
  ; cev_values = values
  ; cev_txs = txs
  ; cev_added = added
  ; cev_rows = Array.length entities
  ; cev_load = None
  ; cev_storage_address = None
  }

let make_av_block values entities txs added =
  { cav_values = values
  ; cav_entities = entities
  ; cav_txs = txs
  ; cav_added = added
  ; cav_rows = Array.length values
  ; cav_load = None
  ; cav_storage_address = None
  }

let lazy_ev_block rows address load =
  { cev_entities = [||]
  ; cev_values = [||]
  ; cev_txs = [||]
  ; cev_added = [||]
  ; cev_rows = rows
  ; cev_load = Some load
  ; cev_storage_address = Some address
  }

let lazy_av_block rows address load =
  { cav_values = [||]
  ; cav_entities = [||]
  ; cav_txs = [||]
  ; cav_added = [||]
  ; cav_rows = rows
  ; cav_load = Some load
  ; cav_storage_address = Some address
  }

let singleton_ev e v tx added = make_ev_block [| e |] [| v |] [| tx |] [| added |]
let singleton_av v e tx added = make_av_block [| v |] [| e |] [| tx |] [| added |]

let insert_ev_block block e v tx added =
  force_ev_block block;
  match find_ev_position block e v tx with
  | `Found _ -> block, false
  | `Insert position ->
    ( make_ev_block
        (insert_array block.cev_entities position e)
        (insert_array block.cev_values position v)
        (insert_array block.cev_txs position tx)
        (insert_array block.cev_added position added)
    , true )

let insert_av_block block v e tx added =
  force_av_block block;
  match find_av_position block v e tx with
  | `Found _ -> block, false
  | `Insert position ->
    ( make_av_block
        (insert_array block.cav_values position v)
        (insert_array block.cav_entities position e)
        (insert_array block.cav_txs position tx)
        (insert_array block.cav_added position added)
    , true )

let remove_ev_block block e v tx =
  force_ev_block block;
  match find_ev_position block e v tx with
  | `Insert _ -> block, false
  | `Found position ->
    ( make_ev_block
        (remove_array block.cev_entities position)
        (remove_array block.cev_values position)
        (remove_array block.cev_txs position)
        (remove_array block.cev_added position)
    , true )

let remove_av_block block v e tx =
  force_av_block block;
  match find_av_position block v e tx with
  | `Insert _ -> block, false
  | `Found position ->
    ( make_av_block
        (remove_array block.cav_values position)
        (remove_array block.cav_entities position)
        (remove_array block.cav_txs position)
        (remove_array block.cav_added position)
    , true )

let first_ev_key block = ev_key block 0
let first_av_key block = av_key block 0

let find_ev_block_for_insert blocks e v tx =
  let len = Array.length blocks in
  if len = 0 then 0
  else
    let low = ref 0 in
    let high = ref (len - 1) in
    let result = ref 0 in
    while !low <= !high do
      let middle = (!low + !high) / 2 in
      let e1, v1, tx1 = first_ev_key blocks.(middle) in
      if compare_ev_key e1 v1 tx1 e v tx <= 0 then begin
        result := middle;
        low := middle + 1
      end else
        high := middle - 1
    done;
    !result

let find_av_block_for_insert blocks v e tx =
  let len = Array.length blocks in
  if len = 0 then 0
  else
    let low = ref 0 in
    let high = ref (len - 1) in
    let result = ref 0 in
    while !low <= !high do
      let middle = (!low + !high) / 2 in
      let v1, e1, tx1 = first_av_key blocks.(middle) in
      if compare_av_key v1 e1 tx1 v e tx <= 0 then begin
        result := middle;
        low := middle + 1
      end else
        high := middle - 1
    done;
    !result

let insert_ev_blocks block_size blocks e v tx added =
  if Array.length blocks = 0 then [| singleton_ev e v tx added |], true
  else
    let index = find_ev_block_for_insert blocks e v tx in
    let block, inserted = insert_ev_block blocks.(index) e v tx added in
    if not inserted then blocks, false
    else
      let len = ev_len block in
      let pieces =
        if len <= block_size then [| block |]
        else
          let left_len = len / 2 in
          let right_len = len - left_len in
          [| make_ev_block
               (Array.sub block.cev_entities 0 left_len)
               (Array.sub block.cev_values 0 left_len)
               (Array.sub block.cev_txs 0 left_len)
               (Array.sub block.cev_added 0 left_len)
           ; make_ev_block
               (Array.sub block.cev_entities left_len right_len)
               (Array.sub block.cev_values left_len right_len)
               (Array.sub block.cev_txs left_len right_len)
               (Array.sub block.cev_added left_len right_len)
          |]
      in
      splice_array blocks index 1 pieces, true

let insert_av_blocks block_size blocks v e tx added =
  if Array.length blocks = 0 then [| singleton_av v e tx added |], true
  else
    let index = find_av_block_for_insert blocks v e tx in
    let block, inserted = insert_av_block blocks.(index) v e tx added in
    if not inserted then blocks, false
    else
      let len = av_len block in
      let pieces =
        if len <= block_size then [| block |]
        else
          let left_len = len / 2 in
          let right_len = len - left_len in
          [| make_av_block
               (Array.sub block.cav_values 0 left_len)
               (Array.sub block.cav_entities 0 left_len)
               (Array.sub block.cav_txs 0 left_len)
               (Array.sub block.cav_added 0 left_len)
           ; make_av_block
               (Array.sub block.cav_values left_len right_len)
               (Array.sub block.cav_entities left_len right_len)
               (Array.sub block.cav_txs left_len right_len)
               (Array.sub block.cav_added left_len right_len)
          |]
      in
      splice_array blocks index 1 pieces, true

let remove_ev_blocks blocks e v tx =
  if Array.length blocks = 0 then blocks, false
  else
    let index = find_ev_block_for_insert blocks e v tx in
    let block, removed = remove_ev_block blocks.(index) e v tx in
    if not removed then blocks, false
    else if ev_len block = 0 then splice_array blocks index 1 [||], true
    else splice_array blocks index 1 [| block |], true

let remove_av_blocks blocks v e tx =
  if Array.length blocks = 0 then blocks, false
  else
    let index = find_av_block_for_insert blocks v e tx in
    let block, removed = remove_av_block blocks.(index) v e tx in
    if not removed then blocks, false
    else if av_len block = 0 then splice_array blocks index 1 [||], true
    else splice_array blocks index 1 [| block |], true

let empty_table attr avet_accessible =
  { ct_attr = attr
  ; ct_ev_blocks = [||]
  ; ct_ev_starts = [||]
  ; ct_av_blocks = (if avet_accessible then Some [||] else None)
  ; ct_av_starts = (if avet_accessible then Some [||] else None)
  ; ct_rows = 0
  }

let refresh_table table =
  { table with
    ct_ev_starts = ev_starts table.ct_ev_blocks
  ; ct_av_starts = Option.map av_starts table.ct_av_blocks
  }

let table_av_row_count table =
  match table.ct_av_blocks, table.ct_av_starts with
  | Some blocks, Some starts when Array.length blocks > 0 ->
    let last = Array.length blocks - 1 in
    starts.(last) + av_len blocks.(last)
  | Some _, Some _ -> 0
  | _ -> invalid_arg "columnar table has no AV index"

let datoms_of_ev_blocks attr blocks =
  let acc = ref [] in
  Array.iter
    (fun block ->
      force_ev_block block;
      for row = ev_len block - 1 downto 0 do
        acc :=
          { e = block.cev_entities.(row)
          ; a = attr
          ; v = block.cev_values.(row)
          ; tx = block.cev_txs.(row)
          ; added = block.cev_added.(row)
          }
          :: !acc
      done)
    blocks;
  Array.of_list !acc

let av_blocks_from_ev_table table block_size =
  let datoms = datoms_of_ev_blocks table.ct_attr table.ct_ev_blocks in
  Array.sort (fun left right -> compare_av_key left.v left.e left.tx right.v right.e right.tx) datoms;
  let rows = Array.length datoms in
  Array.init ((rows + block_size - 1) / block_size) (fun block_index ->
    let start = block_index * block_size in
    let len = min block_size (rows - start) in
    make_av_block
      (Array.init len (fun index -> datoms.(start + index).v))
      (Array.init len (fun index -> datoms.(start + index).e))
      (Array.init len (fun index -> datoms.(start + index).tx))
      (Array.init len (fun index -> datoms.(start + index).added)))

let insert_table table avet_accessible block_size datom =
  let ev_blocks, inserted = insert_ev_blocks block_size table.ct_ev_blocks datom.e datom.v datom.tx datom.added in
  if not inserted then table, false
  else
    let av_blocks =
      match table.ct_av_blocks, avet_accessible with
      | Some blocks, _ -> fst (insert_av_blocks block_size blocks datom.v datom.e datom.tx datom.added)
      | None, true ->
        let existing = av_blocks_from_ev_table table block_size in
        fst (insert_av_blocks block_size existing datom.v datom.e datom.tx datom.added)
      | None, false -> [||]
    in
    let table =
      refresh_table
        { table with
          ct_ev_blocks = ev_blocks
        ; ct_av_blocks = (if avet_accessible || Option.is_some table.ct_av_blocks then Some av_blocks else None)
        ; ct_rows = table.ct_rows + 1
        }
    in
    table, true

let remove_table table datom =
  let ev_blocks, removed = remove_ev_blocks table.ct_ev_blocks datom.e datom.v datom.tx in
  if not removed then table, false
  else
    let av_blocks = Option.map (fun blocks -> fst (remove_av_blocks blocks datom.v datom.e datom.tx)) table.ct_av_blocks in
    let table =
      refresh_table
        { table with
          ct_ev_blocks = ev_blocks
        ; ct_av_blocks = av_blocks
        ; ct_rows = table.ct_rows - 1
        }
    in
    table, true

let find_table_attr tables attr =
  match List.find_opt (fun (existing, _) -> String.equal existing attr) tables with
  | Some (_, table) -> Some table
  | None -> None

let replace_table tables attr table =
  let rec loop prefix = function
    | [] ->
      if table.ct_rows = 0 then List.rev prefix
      else List.rev_append prefix [ attr, table ]
    | (existing, old) :: rest ->
      let cmp = Util.compare_attr existing attr in
      if cmp = 0 then
        let replacement = if table.ct_rows = 0 then [] else [ attr, table ] in
        List.rev_append prefix (replacement @ rest)
      else if cmp > 0 then
        let replacement = if table.ct_rows = 0 then [] else [ attr, table ] in
        List.rev_append prefix (replacement @ ((existing, old) :: rest))
      else loop ((existing, old) :: prefix) rest
  in
  loop [] tables

let ensure_av_indexes avet_accessible store =
  let changed = ref false in
  let tables =
    List.map
      (fun (attr, table) ->
        match avet_accessible attr, table.ct_av_blocks with
        | true, None ->
          changed := true;
          let av_blocks = av_blocks_from_ev_table table store.cs_block_size in
          attr, refresh_table { table with ct_av_blocks = Some av_blocks }
        | false, Some _ ->
          changed := true;
          attr, { table with ct_av_blocks = None; ct_av_starts = None }
        | _ -> attr, table)
      store.cs_tables
  in
  if !changed then { store with cs_tables = tables } else store

let add_datom_to_store avet_accessible store datom =
  let table =
    match find_table_attr store.cs_tables datom.a with
    | Some table -> table
    | None -> empty_table datom.a avet_accessible
  in
  let table, inserted = insert_table table avet_accessible store.cs_block_size datom in
  if not inserted then store, false
  else
    { store with
      cs_tables = replace_table store.cs_tables datom.a table
    ; cs_rows = store.cs_rows + 1
    }
    , true

let remove_datom_from_store store datom =
  match find_table_attr store.cs_tables datom.a with
  | None -> store, false
  | Some table ->
    let table, removed = remove_table table datom in
    if not removed then store, false
    else
      { store with
        cs_tables = replace_table store.cs_tables datom.a table
      ; cs_rows = store.cs_rows - 1
      }
      , true

let empty_store ?(block_size = default_block_size) () =
  if block_size < 2 then invalid_arg "columnar block size must be at least 2";
  { cs_tables = []; cs_rows = 0; cs_block_size = block_size }

let view store order = { ci_store = store; ci_order = order }
let store_of index = index.ci_store

let chunk_count rows block_size = (rows + block_size - 1) / block_size

let build_ev_blocks datoms block_size =
  let rows = Array.length datoms in
  Array.init (chunk_count rows block_size) (fun block_index ->
    let start = block_index * block_size in
    let len = min block_size (rows - start) in
    make_ev_block
      (Array.init len (fun i -> datoms.(start + i).e))
      (Array.init len (fun i -> datoms.(start + i).v))
      (Array.init len (fun i -> datoms.(start + i).tx))
      (Array.init len (fun i -> datoms.(start + i).added)))

let build_av_blocks datoms block_size =
  let rows = Array.length datoms in
  Array.init (chunk_count rows block_size) (fun block_index ->
    let start = block_index * block_size in
    let len = min block_size (rows - start) in
    make_av_block
      (Array.init len (fun i -> datoms.(start + i).v))
      (Array.init len (fun i -> datoms.(start + i).e))
      (Array.init len (fun i -> datoms.(start + i).tx))
      (Array.init len (fun i -> datoms.(start + i).added)))

let compare_datom_ev left right = compare_ev_key left.e left.v left.tx right.e right.v right.tx
let compare_datom_av left right = compare_av_key left.v left.e left.tx right.v right.e right.tx

let dedupe_sorted compare items =
  if Array.length items = 0 then items
  else
    let out = ref [ items.(0) ] in
    let count = ref 1 in
    for index = 1 to Array.length items - 1 do
      if compare items.(index - 1) items.(index) <> 0 then begin
        out := items.(index) :: !out;
        incr count
      end
    done;
    Array.of_list (List.rev !out)

let build_store ?(block_size = default_block_size) avet_accessible datoms =
  let sorted = Array.of_list datoms in
  Array.sort
    (fun left right ->
      let cmp = Util.compare_attr left.a right.a in
      if cmp <> 0 then cmp else compare_datom_ev left right)
    sorted;
  let rec groups index acc =
    if index >= Array.length sorted then List.rev acc
    else
      let attr = sorted.(index).a in
      let stop = ref (index + 1) in
      while !stop < Array.length sorted && String.equal sorted.(!stop).a attr do
        incr stop
      done;
      groups !stop ((attr, index, !stop) :: acc)
  in
  let tables =
    groups 0 []
    |> List.map (fun (attr, start, stop) ->
      let group = Array.sub sorted start (stop - start) in
      let group = dedupe_sorted compare_datom_ev group in
      let ev_blocks = build_ev_blocks group block_size in
      let av_blocks =
        if avet_accessible attr then begin
          Array.sort compare_datom_av group;
          Some (build_av_blocks group block_size)
        end else None
      in
      let table =
        refresh_table
          { ct_attr = attr
          ; ct_ev_blocks = ev_blocks
          ; ct_ev_starts = [||]
          ; ct_av_blocks = av_blocks
          ; ct_av_starts = None
          ; ct_rows = Array.length group
          }
      in
      attr, table)
  in
  { cs_tables = tables
  ; cs_rows = List.fold_left (fun count (_, table) -> count + table.ct_rows) 0 tables
  ; cs_block_size = block_size
  }

let build_index order ?(block_size = default_block_size) avet_accessible datoms =
  let datoms =
    match order with
    | Avet -> List.filter (fun datom -> avet_accessible datom.a) datoms
    | Eavt | Aevt -> datoms
  in
  view (build_store ~block_size avet_accessible datoms) order

let ev_row attr block index =
  force_ev_block block;
  { e = block.cev_entities.(index)
  ; a = attr
  ; v = block.cev_values.(index)
  ; tx = block.cev_txs.(index)
  ; added = block.cev_added.(index)
  }

let av_row attr block index =
  force_av_block block;
  { e = block.cav_entities.(index)
  ; a = attr
  ; v = block.cav_values.(index)
  ; tx = block.cav_txs.(index)
  ; added = block.cav_added.(index)
  }

let ev_rows_seq table =
  let rec block_seq block_index () =
    if block_index >= Array.length table.ct_ev_blocks then Seq.Nil
    else
      let block = table.ct_ev_blocks.(block_index) in
      let rec row_seq row_index () =
        if row_index >= ev_len block then block_seq (block_index + 1) ()
        else Seq.Cons (ev_row table.ct_attr block row_index, row_seq (row_index + 1))
      in
      row_seq 0 ()
  in
  block_seq 0

let rev_ev_rows_seq table =
  let rec block_seq block_index () =
    if block_index < 0 then Seq.Nil
    else
      let block = table.ct_ev_blocks.(block_index) in
      let rec row_seq row_index () =
        if row_index < 0 then block_seq (block_index - 1) ()
        else Seq.Cons (ev_row table.ct_attr block row_index, row_seq (row_index - 1))
      in
      row_seq (ev_len block - 1) ()
  in
  block_seq (Array.length table.ct_ev_blocks - 1)

let av_rows_seq table =
  match table.ct_av_blocks with
  | None -> Seq.empty
  | Some blocks ->
    let rec block_seq block_index () =
      if block_index >= Array.length blocks then Seq.Nil
      else
        let block = blocks.(block_index) in
        let rec row_seq row_index () =
          if row_index >= av_len block then block_seq (block_index + 1) ()
          else Seq.Cons (av_row table.ct_attr block row_index, row_seq (row_index + 1))
        in
        row_seq 0 ()
    in
    block_seq 0

let rev_av_rows_seq table =
  match table.ct_av_blocks with
  | None -> Seq.empty
  | Some blocks ->
    let rec block_seq block_index () =
      if block_index < 0 then Seq.Nil
      else
        let block = blocks.(block_index) in
        let rec row_seq row_index () =
          if row_index < 0 then block_seq (block_index - 1) ()
          else Seq.Cons (av_row table.ct_attr block row_index, row_seq (row_index - 1))
        in
        row_seq (av_len block - 1) ()
    in
    block_seq (Array.length blocks - 1)

type ev_cursor =
  { cursor_table : columnar_attr_table
  ; cursor_block : int
  ; cursor_row : int
  }

let cursor_current cursor =
  let blocks = cursor.cursor_table.ct_ev_blocks in
  if cursor.cursor_block >= Array.length blocks then None
  else
    let block = blocks.(cursor.cursor_block) in
    if cursor.cursor_row >= ev_len block then None
    else Some (ev_row cursor.cursor_table.ct_attr block cursor.cursor_row)

let cursor_next cursor =
  let blocks = cursor.cursor_table.ct_ev_blocks in
  let rec advance block_index row_index =
    if block_index >= Array.length blocks then None
    else
      let block = blocks.(block_index) in
      if row_index < ev_len block then Some { cursor with cursor_block = block_index; cursor_row = row_index }
      else advance (block_index + 1) 0
  in
  advance cursor.cursor_block (cursor.cursor_row + 1)

let rev_cursor_current cursor =
  let blocks = cursor.cursor_table.ct_ev_blocks in
  if cursor.cursor_block < 0 || cursor.cursor_block >= Array.length blocks then None
  else
    let block = blocks.(cursor.cursor_block) in
    if cursor.cursor_row < 0 || cursor.cursor_row >= ev_len block then None
    else Some (ev_row cursor.cursor_table.ct_attr block cursor.cursor_row)

let rev_cursor_next cursor =
  let blocks = cursor.cursor_table.ct_ev_blocks in
  let rec advance block_index row_index =
    if block_index < 0 then None
    else if row_index >= 0 then Some { cursor with cursor_block = block_index; cursor_row = row_index }
    else if block_index - 1 >= 0 then
      advance (block_index - 1) (ev_len blocks.(block_index - 1) - 1)
    else None
  in
  advance cursor.cursor_block (cursor.cursor_row - 1)

type merge_heap =
  | Heap_empty
  | Heap_node of (datom * ev_cursor) * merge_heap list

let heap_singleton item = Heap_node (item, [])

let heap_merge compare left right =
  match left, right with
  | Heap_empty, heap | heap, Heap_empty -> heap
  | Heap_node ((left_key, _) as left_item, left_children), Heap_node ((right_key, _) as right_item, right_children) ->
    if compare left_key right_key <= 0 then Heap_node (left_item, right :: left_children)
    else Heap_node (right_item, left :: right_children)

let heap_insert compare item heap = heap_merge compare (heap_singleton item) heap

let heap_merge_pairs compare children =
  let rec pair acc = function
    | first :: second :: rest -> pair (heap_merge compare first second :: acc) rest
    | remaining ->
      let last = match remaining with [heap] -> heap | _ -> Heap_empty in
      List.fold_left (fun right left -> heap_merge compare left right) last acc
  in
  pair [] children

let heap_pop compare = function
  | Heap_empty -> None
  | Heap_node (item, children) -> Some (item, heap_merge_pairs compare children)

let initial_eavt_heap compare store =
  List.fold_left
    (fun heap (_, table) ->
      let cursor = { cursor_table = table; cursor_block = 0; cursor_row = 0 } in
      match cursor_current cursor with
      | None -> heap
      | Some datom -> heap_insert compare (datom, cursor) heap)
    Heap_empty
    store.cs_tables

let initial_reverse_eavt_heap compare store =
  List.fold_left
    (fun heap (_, table) ->
      if Array.length table.ct_ev_blocks = 0 then heap
      else
        let last_block = Array.length table.ct_ev_blocks - 1 in
        let cursor =
          { cursor_table = table
          ; cursor_block = last_block
          ; cursor_row = ev_len table.ct_ev_blocks.(last_block) - 1
          }
        in
        match rev_cursor_current cursor with
        | None -> heap
        | Some datom -> heap_insert compare (datom, cursor) heap)
    Heap_empty
    store.cs_tables

let merged_reverse_eavt_seq compare store =
  let heap = initial_reverse_eavt_heap compare store in
  let rec step heap () =
    match heap_pop compare heap with
    | None -> Seq.Nil
    | Some ((datom, cursor), rest) ->
      let rest =
        match rev_cursor_next cursor with
        | None -> rest
        | Some next ->
          (match rev_cursor_current next with
           | None -> rest
           | Some next_datom -> heap_insert compare (next_datom, next) rest)
      in
      Seq.Cons (datom, step rest)
  in
  step heap

let merged_eavt_seq compare store =
  let heap = initial_eavt_heap compare store in
  let rec step heap () =
    match heap_pop compare heap with
    | None -> Seq.Nil
    | Some ((datom, cursor), rest) ->
      let rest =
        match cursor_next cursor with
        | None -> rest
        | Some next ->
          (match cursor_current next with
           | None -> rest
           | Some next_datom -> heap_insert compare (next_datom, next) rest)
      in
      Seq.Cons (datom, step rest)
  in
  step heap

let reverse_compare_datoms compare left right = compare right left

let seq_ordered index =
  let store = index.ci_store in
  match index.ci_order with
  | Aevt ->
    let rec tables_seq tables () =
      match tables with
      | [] -> Seq.Nil
      | (_, table) :: rest -> Seq.append (ev_rows_seq table) (tables_seq rest) ()
    in
    tables_seq store.cs_tables
  | Avet ->
    let rec tables_seq tables () =
      match tables with
      | [] -> Seq.Nil
      | (_, table) :: rest -> Seq.append (av_rows_seq table) (tables_seq rest) ()
    in
    tables_seq store.cs_tables
  | Eavt -> merged_eavt_seq (Util.compare_datom Eavt) store

let rseq_ordered index =
  let store = index.ci_store in
  match index.ci_order with
  | Aevt ->
    let rec tables_seq tables () =
      match tables with
      | [] -> Seq.Nil
      | (_, table) :: rest -> Seq.append (rev_ev_rows_seq table) (tables_seq rest) ()
    in
    tables_seq (List.rev store.cs_tables)
  | Avet ->
    let rec tables_seq tables () =
      match tables with
      | [] -> Seq.Nil
      | (_, table) :: rest -> Seq.append (rev_av_rows_seq table) (tables_seq rest) ()
    in
    tables_seq (List.rev store.cs_tables)
  | Eavt -> merged_reverse_eavt_seq (reverse_compare_datoms (Util.compare_datom Eavt)) store

let to_list index = List.of_seq (seq_ordered index)

let count index =
  match index.ci_order with
  | Eavt | Aevt -> index.ci_store.cs_rows
  | Avet ->
    List.fold_left
      (fun count (_, table) -> count + if Option.is_some table.ct_av_blocks then table.ct_rows else 0)
      0
      index.ci_store.cs_tables

let seq_slice lower upper cmp ordered =
  let started =
    match lower with
    | None -> ordered
    | Some bound -> Seq.drop_while (fun datom -> cmp datom bound < 0) ordered
  in
  match upper with
  | None -> started
  | Some bound -> Seq.take_while (fun datom -> cmp datom bound <= 0) started

let slice_seq ?from_ ?to_ ?(cmp = fun left right -> Util.compare_datom Eavt left right) index =
  seq_slice from_ to_ cmp (seq_ordered index)

let rslice_seq ?from_ ?to_ ?(cmp = fun left right -> Util.compare_datom Eavt left right) index =
  (* Match persistent-sorted-set's reverse-slice argument swap: the forward
     lower bound is [to_], while [from_] is the reverse iteration's upper end. *)
  seq_slice to_ from_ cmp (rseq_ordered index)

let slice ?from_ ?to_ ?cmp index = List.of_seq (slice_seq ?from_ ?to_ ?cmp index)
let rslice ?from_ ?to_ ?cmp index = List.of_seq (rslice_seq ?from_ ?to_ ?cmp index)
let seq = seq_ordered
let rseq = rseq_ordered
let to_seq value = value
let seq_to_list = List.of_seq
let seq_reverse values = List.rev (List.of_seq values) |> List.to_seq
let fold_seq f init values = Seq.fold_left f init values
let fold f init index = Seq.fold_left f init (seq_ordered index)

let lower_bound_int count key_at key =
  let low = ref 0 in
  let high = ref count in
  while !low < !high do
    let middle = (!low + !high) / 2 in
    if key_at middle < key then low := middle + 1 else high := middle
  done;
  !low

let upper_bound_int count key_at key =
  let low = ref 0 in
  let high = ref count in
  while !low < !high do
    let middle = (!low + !high) / 2 in
    if key_at middle <= key then low := middle + 1 else high := middle
  done;
  !low

let block_position starts row_count row_index =
  if row_count = 0 then 0, 0
  else
    let block_count = Array.length starts in
    let low = ref 0 in
    let high = ref (block_count - 1) in
    let result = ref 0 in
    while !low <= !high do
      let middle = (!low + !high) / 2 in
      if starts.(middle) <= row_index then begin
        result := middle;
        low := middle + 1
      end else
        high := middle - 1
    done;
    let block_index = !result in
    block_index, row_index - starts.(block_index)

let table_ev_row table row_index =
  let block_index, offset = block_position table.ct_ev_starts table.ct_rows row_index in
  ev_row table.ct_attr table.ct_ev_blocks.(block_index) offset

let table_av_row table row_index =
  match table.ct_av_blocks, table.ct_av_starts with
  | Some blocks, Some starts ->
    let block_index, offset = block_position starts (table_av_row_count table) row_index in
    av_row table.ct_attr blocks.(block_index) offset
  | _ -> invalid_arg "columnar table has no AV index"

let ev_entity_at table row_index =
  let block_index, offset = block_position table.ct_ev_starts table.ct_rows row_index in
  let block = table.ct_ev_blocks.(block_index) in
  force_ev_block block;
  block.cev_entities.(offset)

let av_value_at table row_index =
  match table.ct_av_blocks, table.ct_av_starts with
  | Some blocks, Some starts ->
    let block_index, offset = block_position starts (table_av_row_count table) row_index in
    let block = blocks.(block_index) in
    force_av_block block;
    block.cav_values.(offset)
  | _ -> invalid_arg "columnar table has no AV index"

let table_ev_entity_seq table entity_id =
  let first = lower_bound_int table.ct_rows (ev_entity_at table) entity_id in
  let stop = upper_bound_int table.ct_rows (ev_entity_at table) entity_id in
  let rec row_seq index () =
    if index >= stop then Seq.Nil else Seq.Cons (table_ev_row table index, row_seq (index + 1))
  in
  row_seq first

let table_av_value_seq table value =
  if table.ct_rows = 0 || Option.is_none table.ct_av_blocks then Seq.empty
  else
    let row_count = table_av_row_count table in
    let compare_at index value = Util.compare_value (av_value_at table index) value in
    let lower =
      let low = ref 0 in
      let high = ref row_count in
      while !low < !high do
        let middle = (!low + !high) / 2 in
        if compare_at middle value < 0 then low := middle + 1 else high := middle
      done;
      !low
    in
    let upper =
      let low = ref 0 in
      let high = ref row_count in
      while !low < !high do
        let middle = (!low + !high) / 2 in
        if compare_at middle value <= 0 then low := middle + 1 else high := middle
      done;
      !low
    in
    let rec row_seq index () =
      if index >= upper then Seq.Nil else Seq.Cons (table_av_row table index, row_seq (index + 1))
    in
    row_seq lower

let table_seq order table =
  match order with
  | Aevt | Eavt -> ev_rows_seq table
  | Avet -> av_rows_seq table

let concat_map_seq f items =
  let rec outer items () =
    match items with
    | [] -> Seq.Nil
    | item :: rest -> Seq.append (f item) (outer rest) ()
  in
  outer items

let compare_optional compare_item actual = function
  | Some expected -> compare_item actual expected
  | None -> 0

let first_nonzero4 first second third fourth =
  if first <> 0 then first
  else if second <> 0 then second
  else if third <> 0 then third
  else fourth

let compare_tx actual = function
  | Some expected -> compare actual expected
  | None -> 0

let compare_ev_row_eavt attr row e a v tx =
  first_nonzero4
    (compare_optional compare row.e e)
    (compare_optional Util.compare_attr attr a)
    (compare_optional Util.compare_value row.v v)
    (compare_tx row.tx tx)

let compare_ev_row_aevt attr row e a v tx =
  first_nonzero4
    (compare_optional Util.compare_attr attr a)
    (compare_optional compare row.e e)
    (compare_optional Util.compare_value row.v v)
    (compare_tx row.tx tx)

let compare_av_row_avet attr row e a v tx =
  first_nonzero4
    (compare_optional Util.compare_attr attr a)
    (compare_optional Util.compare_value row.v v)
    (compare_optional compare row.e e)
    (compare_tx row.tx tx)

let lower_row_position count row_at compare_row =
  let low = ref 0 in
  let high = ref count in
  while !low < !high do
    let middle = (!low + !high) / 2 in
    if compare_row (row_at middle) < 0 then low := middle + 1 else high := middle
  done;
  !low

let upper_row_count count row_at compare_row =
  let low = ref 0 in
  let high = ref count in
  while !low < !high do
    let middle = (!low + !high) / 2 in
    if compare_row (row_at middle) <= 0 then low := middle + 1 else high := middle
  done;
  !low

let ev_cursor_at_row table row_index =
  if row_index >= table.ct_rows then None
  else
    let block_index, offset = block_position table.ct_ev_starts table.ct_rows row_index in
    Some { cursor_table = table; cursor_block = block_index; cursor_row = offset }

let rec cursor_seq cursor () =
  match cursor_current cursor with
  | None -> Seq.Nil
  | Some datom ->
    Seq.Cons
      ( datom
      , match cursor_next cursor with
        | Some next -> cursor_seq next
        | None -> Seq.empty )

let table_ev_rows_from table row_index =
  match ev_cursor_at_row table row_index with
  | None -> Seq.empty
  | Some cursor -> cursor_seq cursor

let av_row_at table row_index = table_av_row table row_index

let table_av_rows_from table row_index =
  let row_count = table_av_row_count table in
  let rec row_seq index () =
    if index >= row_count then Seq.Nil else Seq.Cons (av_row_at table index, row_seq (index + 1))
  in
  row_seq row_index

let rev_ev_cursor_at_row table row_index =
  if row_index < 0 || row_index >= table.ct_rows then None
  else
    let block_index, offset = block_position table.ct_ev_starts table.ct_rows row_index in
    Some { cursor_table = table; cursor_block = block_index; cursor_row = offset }

let rec rev_cursor_seq cursor () =
  match rev_cursor_current cursor with
  | None -> Seq.Nil
  | Some datom ->
    Seq.Cons
      ( datom
      , match rev_cursor_next cursor with
        | Some next -> rev_cursor_seq next
        | None -> Seq.empty )

let table_rev_ev_rows_from table row_index =
  match rev_ev_cursor_at_row table row_index with
  | None -> Seq.empty
  | Some cursor -> rev_cursor_seq cursor

let table_rev_av_rows_from table row_index =
  let rec row_seq index () =
    if index < 0 then Seq.Nil else Seq.Cons (table_av_row table index, row_seq (index - 1))
  in
  row_seq row_index

(* OCaml does not permit forwarding optional arguments through a locally
   abstract row-accessor shape without noisy annotations, so keep the AEVT and
   AVET paths as small separate specializations. *)
let seek_aevt index e a v tx =
  let rec tables_seq tables () =
    match tables with
    | [] -> Seq.Nil
    | (_, table) :: rest ->
      let attr_cmp = match a with Some bound -> Util.compare_attr table.ct_attr bound | None -> 0 in
      if attr_cmp < 0 then tables_seq rest ()
      else
        let rows =
          if attr_cmp > 0 then ev_rows_seq table
          else
            let first =
              lower_row_position table.ct_rows (table_ev_row table) (fun row ->
                compare_ev_row_aevt table.ct_attr row e a v tx)
            in
            table_ev_rows_from table first
        in
        Seq.append rows (tables_seq rest) ()
  in
  tables_seq index.ci_store.cs_tables

let seek_avet index e a v tx =
  let rec tables_seq tables () =
    match tables with
    | [] -> Seq.Nil
    | (_, table) :: rest ->
      let attr_cmp = match a with Some bound -> Util.compare_attr table.ct_attr bound | None -> 0 in
      if attr_cmp < 0 then tables_seq rest ()
      else
        let rows =
          if attr_cmp > 0 then av_rows_seq table
          else if Option.is_some table.ct_av_blocks then
            let first =
              lower_row_position (table_av_row_count table) (table_av_row table) (fun row ->
                compare_av_row_avet table.ct_attr row e a v tx)
            in
            table_av_rows_from table first
          else Seq.empty
        in
        Seq.append rows (tables_seq rest) ()
  in
  tables_seq index.ci_store.cs_tables

let initial_eavt_seek_heap compare store e a v tx =
  List.fold_left
    (fun heap (_, table) ->
      let first =
        lower_row_position table.ct_rows (table_ev_row table) (fun row ->
          compare_ev_row_eavt table.ct_attr row e a v tx)
      in
      match ev_cursor_at_row table first with
      | None -> heap
      | Some cursor ->
        (match cursor_current cursor with
         | None -> heap
         | Some datom -> heap_insert compare (datom, cursor) heap))
    Heap_empty
    store.cs_tables

let merged_eavt_seek_seq compare store e a v tx =
  let heap = initial_eavt_seek_heap compare store e a v tx in
  let rec step heap () =
    match heap_pop compare heap with
    | None -> Seq.Nil
    | Some ((datom, cursor), rest) ->
      let rest =
        match cursor_next cursor with
        | None -> rest
        | Some next ->
          (match cursor_current next with
           | None -> rest
           | Some next_datom -> heap_insert compare (next_datom, next) rest)
      in
      Seq.Cons (datom, step rest)
  in
  step heap

let seek_prefix ?e ?a ?v ?tx index =
  match index.ci_order with
  | Aevt -> seek_aevt index e a v tx
  | Avet -> seek_avet index e a v tx
  | Eavt -> merged_eavt_seek_seq (Util.compare_datom Eavt) index.ci_store e a v tx

let rseek_aevt index e a v tx =
  let rec tables_seq tables () =
    match tables with
    | [] -> Seq.Nil
    | (_, table) :: rest ->
      let attr_cmp = match a with Some bound -> Util.compare_attr table.ct_attr bound | None -> 0 in
      if attr_cmp > 0 then tables_seq rest ()
      else
        let rows =
          if attr_cmp < 0 then table_rev_ev_rows_from table (table.ct_rows - 1)
          else
            let count =
              upper_row_count table.ct_rows (table_ev_row table) (fun row ->
                compare_ev_row_aevt table.ct_attr row e a v tx)
            in
            table_rev_ev_rows_from table (count - 1)
        in
        Seq.append rows (tables_seq rest) ()
  in
  tables_seq (List.rev index.ci_store.cs_tables)

let rseek_avet index e a v tx =
  let rec tables_seq tables () =
    match tables with
    | [] -> Seq.Nil
    | (_, table) :: rest ->
      let attr_cmp = match a with Some bound -> Util.compare_attr table.ct_attr bound | None -> 0 in
      if attr_cmp > 0 then tables_seq rest ()
      else
        let rows =
          if Option.is_none table.ct_av_blocks then Seq.empty
          else if attr_cmp < 0 then table_rev_av_rows_from table (table_av_row_count table - 1)
          else
            let count =
              upper_row_count (table_av_row_count table) (table_av_row table) (fun row ->
                compare_av_row_avet table.ct_attr row e a v tx)
            in
            table_rev_av_rows_from table (count - 1)
        in
        Seq.append rows (tables_seq rest) ()
  in
  tables_seq (List.rev index.ci_store.cs_tables)

let initial_reverse_eavt_seek_heap compare store e a v tx =
  List.fold_left
    (fun heap (_, table) ->
      let count =
        upper_row_count table.ct_rows (table_ev_row table) (fun row ->
          compare_ev_row_eavt table.ct_attr row e a v tx)
      in
      match rev_ev_cursor_at_row table (count - 1) with
      | None -> heap
      | Some cursor ->
        (match rev_cursor_current cursor with
         | None -> heap
         | Some datom -> heap_insert compare (datom, cursor) heap))
    Heap_empty
    store.cs_tables

let merged_reverse_eavt_seek_seq compare store e a v tx =
  let heap = initial_reverse_eavt_seek_heap compare store e a v tx in
  let rec step heap () =
    match heap_pop compare heap with
    | None -> Seq.Nil
    | Some ((datom, cursor), rest) ->
      let rest =
        match rev_cursor_next cursor with
        | None -> rest
        | Some next ->
          (match rev_cursor_current next with
           | None -> rest
           | Some next_datom -> heap_insert compare (next_datom, next) rest)
      in
      Seq.Cons (datom, step rest)
  in
  step heap

let rseek_prefix ?e ?a ?v ?tx index =
  match index.ci_order with
  | Aevt -> rseek_aevt index e a v tx
  | Avet -> rseek_avet index e a v tx
  | Eavt -> merged_reverse_eavt_seek_seq (reverse_compare_datoms (Util.compare_datom Eavt)) index.ci_store e a v tx

let base_scan index e a v =
  let store = index.ci_store in
  match index.ci_order, e, a with
  | Eavt, Some entity_id, Some attr ->
    (match find_table_attr store.cs_tables attr with
     | None -> Seq.empty
     | Some table -> table_ev_entity_seq table entity_id)
  | Eavt, Some entity_id, None ->
    store.cs_tables
    |> concat_map_seq (fun (_, table) -> table_ev_entity_seq table entity_id)
  | Aevt, _, Some attr ->
    (match find_table_attr store.cs_tables attr with
     | None -> Seq.empty
     | Some table ->
       (match e with
        | Some entity_id -> table_ev_entity_seq table entity_id
        | None -> ev_rows_seq table))
  | Avet, _, Some attr ->
    (match find_table_attr store.cs_tables attr with
     | None -> Seq.empty
     | Some table ->
       (match v with
        | Some value -> table_av_value_seq table value
        | None -> av_rows_seq table))
  | _ -> seq_ordered index

let value_matches left right = Util.compare_value left right = 0

let scan_prefix ?e ?a ?v ?tx index =
  base_scan index e a v
  |> Seq.filter (fun datom ->
    (match e with Some expected -> datom.e = expected | None -> true)
    && (match a with Some expected -> String.equal datom.a expected | None -> true)
    && (match v with Some expected -> value_matches datom.v expected | None -> true)
    && (match tx with Some expected -> datom.tx = expected | None -> true))

let scan_avet_range index attr start stop =
  match find_table_attr index.ci_store.cs_tables attr with
  | None -> Seq.empty
  | Some table when Option.is_none table.ct_av_blocks -> Seq.empty
  | Some table ->
    let row_count = table_av_row_count table in
    let lower_row =
      match start with
      | None -> 0
      | Some lower ->
        lower_row_position row_count (table_av_row table) (fun row ->
          Util.compare_value row.v lower)
    in
    let upper_row =
      match stop with
      | None -> row_count
      | Some upper ->
        upper_row_count row_count (table_av_row table) (fun row ->
          Util.compare_value row.v upper)
    in
    let rec rows index () =
      if index >= upper_row then Seq.Nil else Seq.Cons (table_av_row table index, rows (index + 1))
    in
    rows lower_row

let add_datom index datom =
  let existing_has_av =
    match find_table_attr index.ci_store.cs_tables datom.a with
    | Some table -> Option.is_some table.ct_av_blocks
    | None -> false
  in
  let avet_accessible = existing_has_av || index.ci_order = Avet in
  let store, _ = add_datom_to_store avet_accessible index.ci_store datom in
  { index with ci_store = store }

let remove_datom index datom =
  let store, _ = remove_datom_from_store index.ci_store datom in
  { index with ci_store = store }

let add = add_datom
let remove = remove_datom

let mem datom index =
  scan_prefix ~e:datom.e ~a:datom.a ~v:datom.v ~tx:datom.tx index
  |> Seq.exists (fun existing -> Util.compare_datom index.ci_order existing datom = 0)
