open Datascript_types

let rec list_equal_by equal left right =
  match left, right with
  | [], [] -> true
  | left :: left_rest, right :: right_rest ->
    equal left right && list_equal_by equal left_rest right_rest
  | [], _ :: _ | _ :: _, [] -> false

let int64_to_int value =
  if Int64.compare value (Int64.of_int min_int) >= 0
     && Int64.compare value (Int64.of_int max_int) <= 0
  then Some (Int64.to_int value)
  else None

let int64_to_int_exn label value =
  match int64_to_int value with
  | Some value -> value
  | None -> invalid_arg (label ^ ": int64 out of int range: " ^ Int64.to_string value)

(* days-from-civil inverse (Howard Hinnant's civil calendar algorithm) *)
let civil_from_days days =
  let days = Int64.add days 719468L in
  let era = Int64.div (if Int64.compare days 0L >= 0 then days else Int64.sub days 146096L) 146097L in
  let day_of_era = Int64.sub days (Int64.mul era 146097L) in
  let year_of_era =
    let four_years = Int64.div day_of_era 1460L in
    let centuries = Int64.div day_of_era 36524L in
    let last_day = Int64.div day_of_era 146096L in
    let adjusted = Int64.add (Int64.sub day_of_era four_years) centuries in
    Int64.div (Int64.sub adjusted last_day) 365L
  in
  let year = Int64.add year_of_era (Int64.mul era 400L) in
  let day_of_year =
    Int64.sub day_of_era
      (Int64.add (Int64.mul 365L year_of_era) (Int64.sub (Int64.div year_of_era 4L) (Int64.div year_of_era 100L)))
  in
  let month_prime = Int64.div (Int64.add (Int64.mul 5L day_of_year) 2L) 153L in
  let day = Int64.sub day_of_year (Int64.sub (Int64.div (Int64.add (Int64.mul 153L month_prime) 2L) 5L) 1L) in
  let month = if Int64.compare month_prime 10L < 0 then Int64.add month_prime 3L else Int64.sub month_prime 9L in
  let year = if Int64.compare month 2L <= 0 then Int64.add year 1L else year in
  Int64.to_int year, Int64.to_int month, Int64.to_int day

(* "YYYY-MM-DDTHH:MM:SS.mmmZ" — the canonical #inst literal form *)
let string_of_instant_millis millis =
  let days =
    let d = Int64.div millis 86400000L in
    (* floor division: shift down when millis is negative and not a whole day *)
    if Int64.compare millis 0L < 0 && Int64.rem millis 86400000L <> 0L then Int64.sub d 1L else d
  in
  let rem = Int64.sub millis (Int64.mul days 86400000L) in
  let year, month, day = civil_from_days days in
  let hour = Int64.to_int (Int64.div rem 3600000L) in
  let minute = Int64.to_int (Int64.div (Int64.rem rem 3600000L) 60000L) in
  let second = Int64.to_int (Int64.div (Int64.rem rem 60000L) 1000L) in
  let ms = Int64.to_int (Int64.rem rem 1000L) in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03dZ" year month day hour minute second ms

(* holes in a tuple are the same value as a present nil — upstream tuples are
   plain vectors and an absent component is simply nil. canonicalize before
   comparing so input positions carrying raw holes match stored tuples. *)
let canon_tuple_elements values =
  List.map (fun value -> match value with None -> Some Nil | Some _ -> value) values

(* Converting the integer first can collapse adjacent keys above 2^53.
   Compare in integer space, then use the float only to break a tie with
   a fractional value. Preserve Float.compare's ordering of NaN below
   all numbers and keep out-of-range values away from Int64.of_float. *)
let compare_int64_float integer number =
  if Float.is_nan number || number < -0x1p63 then 1
  else if number >= 0x1p63 then -1
  else
    let whole = Int64.of_float number in
    let order = Int64.compare integer whole in
    if order <> 0 then order else Float.compare (Int64.to_float whole) number

let rec entity_ref_equal left right =
  match left, right with
  | Entity_id left, Entity_id right -> left = right
  | Temp_id left, Temp_id right -> left = right
  | CurrentTx, CurrentTx -> true
  | Ident left, Ident right -> left = right
  | Lookup_ref (left_attr, left_value), Lookup_ref (right_attr, right_value) ->
    left_attr = right_attr && value_equal left_value right_value
  | _ -> false

and value_equal left right =
  match left, right with
  | Nil, Nil -> true
  | Int64 left, Int64 right -> Int64.equal left right
  | Float left, Float right ->
    (classify_float left = FP_nan && classify_float right = FP_nan) || left = right
  (* upstream cljs has a single number type (a double) covering plain numbers
     and entity ids alike, and both upstream's ordering and this port's
     compare_value already equate numeric values across these constructors.
     Equality must agree with that ordering: a stored Float 5.0 is the same
     value as an input Int64 5 or Ref 5 — otherwise a storage round trip,
     which canonicalizes integral numbers to Float, silently changes which
     values compare-and-set, retractions, and dedup match. *)
  | Int64 n, Float f | Float f, Int64 n -> compare_int64_float n f = 0
  | Ref left, Int64 right -> Int64.equal (Int64.of_int left) right
  | Int64 left, Ref right -> Int64.equal left (Int64.of_int right)
  | Ref id, Float f | Float f, Ref id -> compare_int64_float (Int64.of_int id) f = 0
  | String left, String right -> left = right
  | Symbol left, Symbol right -> left = right
  | Bool left, Bool right -> left = right
  | Keyword left, Keyword right -> left = right
  | Uuid left, Uuid right -> left = right
  | Instant left, Instant right -> left = right
  | Regex left, Regex right -> left = right
  | Ref left, Ref right -> left = right
  | List left, List right -> list_equal_by value_equal left right
  | Vector left, Vector right -> list_equal_by value_equal left right
  | Set left, Set right -> list_equal_by value_equal left right
  | Map left, Map right ->
    list_equal_by
      (fun (left_key, left_value) (right_key, right_value) ->
         value_equal left_key right_key && value_equal left_value right_value)
      left
      right
  | Tuple left, Tuple right ->
    (* a hole and a present nil are the same value upstream — there is no
       hole concept, an absent component is simply nil — so they compare
       and test equal. the db never stores raw holes (normalize_value
       canonicalizes them), but input positions like query patterns can. *)
    list_equal_by
      (fun left right ->
         match left, right with
         | None, None -> true
         | Some left, Some right -> value_equal left right
         | None, Some _ | Some _, None -> false)
      (canon_tuple_elements left)
      (canon_tuple_elements right)
  | TxRef, TxRef -> true
  | Ref_to left, Ref_to right -> entity_ref_equal left right
  | _ -> false

(* ClojureScript namespace/name split happens at the last '/', so
   (:ns a.b/c) = "a.b" and (:name a.b/c) = "c". *)
let split_keyword keyword =
  match String.rindex_opt keyword '/' with
  | None -> "", keyword
  | Some index ->
    let namespace = String.sub keyword 0 index in
    let name = String.sub keyword (index + 1) (String.length keyword - index - 1) in
    namespace, name

(* Upstream compares attr keywords with compare-keywords: no-namespace
   attrs sort first, otherwise (ns, name) pairwise.  Compare with a
   plain string sort here would order "logseq.property.class/extends"
   before "logseq.property/built-in?" ('.' < '/'), which both diverges
   from the runtime index order upstream and writes a leaf order the
   CLJS storage reader cannot binary-search.

   The (ns, name) pairwise order equals a byte compare on a normalized
   key: replace the last '/' by '\x00' (or prepend '\x00' when the attr
   has no '/').  '\x00' sorts below every byte in an attr and below '/',
   so a shorter ns that is a prefix of the other always loses to it, and
   a missing ns sorts first — exactly the pairwise order.  Keys are
   memoized by attr content since index comparators see the same small
   set of attrs over and over. *)
let rec last_slash_from s i =
  if i < 0 || String.unsafe_get s i = '/' then i
  else last_slash_from s (i - 1)

let last_slash_index s = last_slash_from s (String.length s - 1)

(* Exact same total order as comparing [attr_key left] vs [attr_key right]
   where an unnamespaced attr is ["\x00" ^ a] and a namespaced attr has its
   last ['/'] replaced with ['\x00'], with zero allocation and zero hash
   table lookups. *)
let rec compare_un_vs_ns_loop left right i_r len_l n_r limit k =
  if k >= limit then Int.compare len_l n_r
  else
    let cl = if k = 0 then '\x00' else String.unsafe_get left (k - 1) in
    let cr = if k = i_r then '\x00' else String.unsafe_get right k in
    if cl = cr then compare_un_vs_ns_loop left right i_r len_l n_r limit (k + 1)
    else Int.compare (Char.code cl) (Char.code cr)

let compare_un_vs_ns left right i_r =
  let len_l = String.length left + 1 in
  let n_r = String.length right in
  let limit = if len_l < n_r then len_l else n_r in
  compare_un_vs_ns_loop left right i_r len_l n_r limit 0

let rec compare_ns_vs_ns_loop left i_l right i_r n_l n_r limit k =
  if k >= limit then Int.compare n_l n_r
  else
    let cl = if k = i_l then '\x00' else String.unsafe_get left k in
    let cr = if k = i_r then '\x00' else String.unsafe_get right k in
    if cl = cr then compare_ns_vs_ns_loop left i_l right i_r n_l n_r limit (k + 1)
    else Int.compare (Char.code cl) (Char.code cr)

let compare_ns_vs_ns left i_l right i_r =
  let n_l = String.length left in
  let n_r = String.length right in
  let limit = if n_l < n_r then n_l else n_r in
  compare_ns_vs_ns_loop left i_l right i_r n_l n_r limit 0

let compare_attr left right =
  if left == right || String.equal left right then 0
  else
    let i_l = last_slash_index left in
    let i_r = last_slash_index right in
    if i_l < 0 then
      if i_r < 0 then String.compare left right
      else compare_un_vs_ns left right i_r
    else if i_r < 0 then
      -(compare_un_vs_ns right left i_l)
    else
      compare_ns_vs_ns left i_l right i_r

let rec compare_list_items_with compare_item left right =
  match left, right with
  | [], [] -> 0
  | left :: left_rest, right :: right_rest ->
    let comparison = compare_item left right in
    if comparison <> 0 then comparison else compare_list_items_with compare_item left_rest right_rest
  | [], _ | _, [] -> 0

let compare_list_with compare_item left right =
  let length_comparison = compare (List.length left) (List.length right) in
  if length_comparison <> 0 then length_comparison
  else compare_list_items_with compare_item left right

let compare_option_with compare_item left right =
  match left, right with
  | None, None -> 0
  | None, Some _ -> -1
  | Some _, None -> 1
  | Some left, Some right -> compare_item left right

let i32 value = Int32.of_int value
let i32_to_int value = Int32.to_int value
let i32_add left right = Int32.add left right
let i32_mul left right = Int32.mul left right
let i32_xor left right = Int32.logxor left right
let i32_shift_left value bits = Int32.shift_left value bits
let i32_shift_right value bits = Int32.shift_right value bits
let i32_shift_right_logical value bits = Int32.shift_right_logical value bits

let i32_rotate_left value bits =
  Int32.logor (Int32.shift_left value bits) (Int32.shift_right_logical value (32 - bits))

let int32_bits_mask = (1 lsl 32) - 1
let int32_sign_bit = 1 lsl 31
let int32_modulus = 1 lsl 32

let native_int32_arithmetic = Sys.backend_type = Native && Sys.word_size >= 64

(* Values here are the low 32 bits of an int32 stored in a native int. Even
   when intermediate multiplication overflows the native word, discarding all
   but the low 32 bits preserves the required modulo-2^32 result. *)
let u32 value = value land int32_bits_mask
let u32_add left right = (left + right) land int32_bits_mask
let u32_mul left right = (left * right) land int32_bits_mask
let u32_shift_left value bits = (value lsl bits) land int32_bits_mask

let u32_shift_right_logical value bits = value lsr bits

let u32_shift_right value bits =
  let signed =
    if value land int32_sign_bit = 0 then value else value - int32_modulus
  in
  (signed asr bits) land int32_bits_mask

let u32_rotate_left value bits =
  u32_shift_left value bits lor u32_shift_right_logical value (32 - bits)

let int32_signed_of_bits bits =
  if bits land int32_sign_bit = 0 then bits else bits - int32_modulus

let murmur3_mix_k1_native value =
  value
  |> fun value -> u32_mul value (-862048943)
  |> fun value -> u32_rotate_left value 15
  |> fun value -> u32_mul value 461845907

let murmur3_mix_h1_native hash value =
  let hash = hash lxor value in
  let hash = u32_rotate_left hash 13 in
  u32_add (u32_mul hash 5) (-430675100)

let murmur3_fmix_native hash length =
  hash lxor u32 length
  |> fun hash -> hash lxor u32_shift_right_logical hash 16
  |> fun hash -> u32_mul hash (-2048144789)
  |> fun hash -> hash lxor u32_shift_right_logical hash 13
  |> fun hash -> u32_mul hash (-1028477387)
  |> fun hash -> hash lxor u32_shift_right_logical hash 16

let murmur3_mix_k1 value =
  value
  |> fun value -> i32_mul value (i32 (-862048943))
  |> fun value -> i32_rotate_left value 15
  |> fun value -> i32_mul value (i32 461845907)

let murmur3_mix_h1 hash value =
  i32_xor hash value
  |> fun hash -> i32_rotate_left hash 13
  |> fun hash -> i32_add (i32_mul hash (i32 5)) (i32 (-430675100))

let murmur3_fmix hash length =
  i32_xor hash (i32 length)
  |> fun hash -> i32_xor hash (i32_shift_right_logical hash 16)
  |> fun hash -> i32_mul hash (i32 (-2048144789))
  |> fun hash -> i32_xor hash (i32_shift_right_logical hash 13)
  |> fun hash -> i32_mul hash (i32 (-1028477387))
  |> fun hash -> i32_xor hash (i32_shift_right_logical hash 16)

let murmur3_hash_int value =
  if value = 0 then 0
  else if native_int32_arithmetic then
    value
    |> u32
    |> murmur3_mix_k1_native
    |> murmur3_mix_h1_native 0
    |> fun hash -> murmur3_fmix_native hash 4
    |> int32_signed_of_bits
  else
    value
    |> i32
    |> murmur3_mix_k1
    |> murmur3_mix_h1 Int32.zero
    |> fun hash -> murmur3_fmix hash 4
    |> i32_to_int

let murmur3_hash_long value =
  if value = Int64.zero then 0
  else if native_int32_arithmetic then
    let low = Int64.to_int value |> u32 in
    let high = Int64.shift_right_logical value 32 |> Int64.to_int |> u32 in
    0
    |> fun hash -> murmur3_mix_h1_native hash (murmur3_mix_k1_native low)
    |> fun hash -> murmur3_mix_h1_native hash (murmur3_mix_k1_native high)
    |> fun hash -> murmur3_fmix_native hash 8
    |> int32_signed_of_bits
  else
    let low = Int64.to_int value |> i32 in
    let high = Int64.shift_right_logical value 32 |> Int64.to_int |> i32 in
    Int32.zero
    |> fun hash -> murmur3_mix_h1 hash (murmur3_mix_k1 low)
    |> fun hash -> murmur3_mix_h1 hash (murmur3_mix_k1 high)
    |> fun hash -> murmur3_fmix hash 8
    |> i32_to_int

let murmur3_hash_unencoded_chars text =
  let length = String.length text in
  if native_int32_arithmetic then begin
    let hash = ref 0 in
    let index = ref 1 in
    while !index < length do
      let code =
        Char.code text.[!index - 1] lor (Char.code text.[!index] lsl 16)
      in
      hash := murmur3_mix_h1_native !hash (murmur3_mix_k1_native code);
      index := !index + 2
    done;
    if length land 1 = 1 then
      hash := !hash lxor murmur3_mix_k1_native (Char.code text.[length - 1]);
    murmur3_fmix_native !hash (2 * length) |> int32_signed_of_bits
  end else begin
    let hash = ref Int32.zero in
    let index = ref 1 in
    while !index < length do
      let code =
        Char.code text.[!index - 1] lor (Char.code text.[!index] lsl 16)
      in
      hash := murmur3_mix_h1 !hash (murmur3_mix_k1 (i32 code));
      index := !index + 2
    done;
    if length land 1 = 1 then
      hash := i32_xor !hash (murmur3_mix_k1 (i32 (Char.code text.[length - 1])));
    murmur3_fmix !hash (2 * length) |> i32_to_int
  end

let rec java_string_hash_loop text length index hash =
  if index = length then hash
  else
    java_string_hash_loop text length (index + 1)
      (((hash * 31) + Char.code text.[index]) land int32_bits_mask)

let java_string_hash_i32 text =
  let hash = ref Int32.zero in
  String.iter
    (fun ch -> hash := i32_add (i32_mul !hash (i32 31)) (i32 (Char.code ch)))
    text;
  i32_to_int !hash

let java_string_hash text =
  (* Native 64-bit ints can carry the low 32 bits without allocating an Int32
     for every character. Keep the boxed implementation on narrow/JavaScript
     integer backends where native-int arithmetic does not have those bits. *)
  if native_int32_arithmetic then
    int32_signed_of_bits
      (java_string_hash_loop text (String.length text) 0 0)
  else java_string_hash_i32 text

let hex_value = function
  | '0' .. '9' as ch -> Char.code ch - Char.code '0'
  | 'a' .. 'f' as ch -> 10 + Char.code ch - Char.code 'a'
  | 'A' .. 'F' as ch -> 10 + Char.code ch - Char.code 'A'
  | _ -> invalid_arg "invalid UUID hex digit"

let uuid_halves uuid =
  let digits =
    uuid
    |> String.to_seq
    |> Seq.filter (( <> ) '-')
    |> List.of_seq
  in
  if List.length digits <> 32 then invalid_arg ("invalid UUID: " ^ uuid);
  let take_hex count digits =
    let rec loop acc remaining rest =
      if remaining = 0 then acc, rest
      else
        match rest with
        | [] -> invalid_arg ("invalid UUID: " ^ uuid)
        | ch :: rest ->
          loop
            (Int64.logor (Int64.shift_left acc 4) (Int64.of_int (hex_value ch)))
            (remaining - 1)
            rest
    in
    loop Int64.zero count digits
  in
  let most, rest = take_hex 16 digits in
  let least, _ = take_hex 16 rest in
  most, least

(* transit-js UUIDfromString semantics: strip '-', take the first 32
   chars as 16 hex pairs, and parseInt each pair at radix 16 (leading
   hex prefix of the pair, else 0). cljs ~u decode produces this
   canonical form for any input, so a uuid value read back from storage
   is always canonical; applying the same transform at construction
   keeps in-memory and materialized values identical. *)

let uuid_canonicalize uuid =
  let hex_value ch =
    match ch with
    | '0' .. '9' -> Char.code ch - Char.code '0'
    | 'a' .. 'f' -> 10 + Char.code ch - Char.code 'a'
    | 'A' .. 'F' -> 10 + Char.code ch - Char.code 'A'
    | _ -> -1
  in
  let out = Bytes.make 36 '0' in
  Bytes.set out 8 '-';
  Bytes.set out 13 '-';
  Bytes.set out 18 '-';
  Bytes.set out 23 '-';
  let write_byte index value =
    let offset =
      index * 2
      + (if index >= 10 then 4
         else if index >= 8 then 3
         else if index >= 6 then 2
         else if index >= 4 then 1
         else 0)
    in
    let hi = value lsr 4 and lo = value land 0xf in
    Bytes.set out offset
      (Char.chr (hi + (if hi < 10 then Char.code '0' else Char.code 'a' - 10)));
    Bytes.set out (offset + 1)
      (Char.chr (lo + (if lo < 10 then Char.code '0' else Char.code 'a' - 10)))
  in
  let byte_index = ref 0 in
  let has_first = ref false and first = ref 0 in
  for pos = 0 to String.length uuid - 1 do
    let ch = uuid.[pos] in
    if ch <> '-' && !byte_index < 16 then begin
      if not !has_first then begin
        first := hex_value ch;
        has_first := true
      end else begin
        let value =
          if !first < 0 then 0
          else
            let second = hex_value ch in
            if second < 0 then !first else (!first * 16) + second
        in
        write_byte !byte_index value;
        incr byte_index;
        has_first := false
      end
    end
  done;
  if !has_first && !byte_index < 16 then
    write_byte !byte_index (if !first < 0 then 0 else !first);
  Bytes.unsafe_to_string out

let int64_low_i32 value =
  Int64.logand value 0xffffffffL |> Int64.to_int |> i32

let int64_high_i32 value =
  Int64.shift_right_logical value 32 |> int64_low_i32

let java_uuid_hash uuid =
  let most, least = uuid_halves uuid in
  i32_xor
    (i32_xor (int64_high_i32 most) (int64_low_i32 most))
    (i32_xor (int64_high_i32 least) (int64_low_i32 least))
  |> i32_to_int

let clojure_hash_combine seed hash =
  if native_int32_arithmetic then begin
    let seed = u32 seed in
    let hash = u32 hash in
    let combined =
      u32_add (u32_add hash (-1640531527))
        (u32_add (u32_shift_left seed 6) (u32_shift_right seed 2))
    in
    seed lxor combined |> int32_signed_of_bits
  end else
    i32_xor
      (i32 seed)
      (i32_add
         (i32_add (i32 hash) (i32 (-1640531527)))
         (i32_add (i32_shift_left (i32 seed) 6) (i32_shift_right (i32 seed) 2)))
    |> i32_to_int

let clojure_symbol_hash symbol =
  let namespace, name = split_keyword symbol in
  let namespace_hash = if namespace = "" then 0 else java_string_hash namespace in
  clojure_hash_combine (murmur3_hash_unencoded_chars name) namespace_hash

let clojure_keyword_hash name =
  if native_int32_arithmetic then
    u32_add (clojure_symbol_hash name) (-1640531527) |> int32_signed_of_bits
  else
    i32_add (i32 (clojure_symbol_hash name)) (i32 (-1640531527)) |> i32_to_int

let murmur3_mix_coll_hash hash count =
  if native_int32_arithmetic then
    hash
    |> u32
    |> murmur3_mix_k1_native
    |> murmur3_mix_h1_native 0
    |> fun hash -> murmur3_fmix_native hash count
    |> int32_signed_of_bits
  else
    hash
    |> i32
    |> murmur3_mix_k1
    |> murmur3_mix_h1 Int32.zero
    |> fun hash -> murmur3_fmix hash count
    |> i32_to_int

let murmur3_hash_ordered hashes =
  if native_int32_arithmetic then begin
    let count, hash =
      List.fold_left
        (fun (count, hash) value_hash ->
          count + 1, u32_add (u32_mul 31 hash) value_hash)
        (0, 1)
        hashes
    in
    murmur3_mix_coll_hash hash count
  end else begin
    let count, hash =
      List.fold_left
        (fun (count, hash) value_hash ->
          count + 1, i32_add (i32_mul (i32 31) hash) (i32 value_hash))
        (0, i32 1)
        hashes
    in
    murmur3_mix_coll_hash (i32_to_int hash) count
  end

let murmur3_hash_unordered hashes =
  if native_int32_arithmetic then begin
    let count, hash =
      List.fold_left
        (fun (count, hash) value_hash -> count + 1, u32_add hash value_hash)
        (0, 0)
        hashes
    in
    murmur3_mix_coll_hash hash count
  end else begin
    let count, hash =
      List.fold_left
        (fun (count, hash) value_hash -> count + 1, i32_add hash (i32 value_hash))
        (0, Int32.zero)
        hashes
    in
    murmur3_mix_coll_hash (i32_to_int hash) count
  end

let rec clojure_hasheq = function
  | Nil -> 0
  | Bool true -> 1231
  | Bool false -> 1237
  | Int64 value -> murmur3_hash_long value
  | Float value -> Hashtbl.hash value
  | String value -> murmur3_hash_int (java_string_hash value)
  | Symbol value -> clojure_symbol_hash value
  | Keyword value -> clojure_keyword_hash value
  | List values | Vector values -> murmur3_hash_ordered (List.map clojure_hasheq values)
  | Set values -> murmur3_hash_unordered (List.map clojure_hasheq values)
  | Map entries ->
    entries
    |> List.map (fun (key, value) -> murmur3_hash_ordered [ clojure_hasheq key; clojure_hasheq value ])
    |> murmur3_hash_unordered
  | Tuple values ->
    values
    |> List.map (function None -> 0 | Some value -> clojure_hasheq value)
    |> murmur3_hash_ordered
  | Ref value -> murmur3_hash_long (Int64.of_int value)
  | Uuid value -> java_uuid_hash value
  | Instant value -> murmur3_hash_long value
  | Regex value -> Hashtbl.hash value
  | TxRef -> Hashtbl.hash TxRef
  | Ref_to value -> Hashtbl.hash (Ref_to value)

let value_type_rank = function
  | Nil -> 0
  | Keyword _ -> 1
  | Symbol _ -> 2
  | Map _ -> 3
  | Set _ -> 4
  | List _ -> 5
  | Vector _ -> 6
  | Tuple _ -> 7
  | Bool _ -> 8
  | Int64 _ | Float _ | Ref _ -> 9
  | String _ -> 10
  | Regex _ -> 11
  | Instant _ -> 12
  | Uuid _ -> 13
  | TxRef -> 14
  | Ref_to _ -> 15

let rec compare_value left right =
  if left == right then 0
  else
  match left, right with
  | Int64 left, Int64 right -> Int64.compare left right
  | Float left, Float right -> Float.compare left right
  | (Int64 n | Instant n), Float f -> compare_int64_float n f
  | Float f, (Int64 n | Instant n) -> -(compare_int64_float n f)
  | Ref left, Ref right -> Int.compare left right
  | Int64 left, Ref right -> Int64.compare left (Int64.of_int right)
  | Ref left, Int64 right -> Int64.compare (Int64.of_int left) right
  | Float f, Ref id -> -(compare_int64_float (Int64.of_int id) f)
  | Ref id, Float f -> compare_int64_float (Int64.of_int id) f
  | Instant left, Int64 right -> Int64.compare left right
  | Int64 left, Instant right -> Int64.compare left right
  | Instant left, Ref right -> Int64.compare left (Int64.of_int right)
  | Ref left, Instant right -> Int64.compare (Int64.of_int left) right
  | String left, String right -> String.compare left right
  | Symbol left, Symbol right -> compare_attr left right
  | Bool left, Bool right -> Bool.compare left right
  | Uuid left, Uuid right -> String.compare left right
  | Instant left, Instant right -> Int64.compare left right
  | Regex left, Regex right -> String.compare left right
  | Nil, Nil -> 0
  | Keyword left, Keyword right -> compare_attr left right
  | List left, List right -> compare_list_with compare_value left right
  | Vector left, Vector right -> compare_list_with compare_value left right
  | List left, Tuple right ->
    compare_list_with (compare_option_with compare_value) (List.map (fun value -> Some value) left) (canon_tuple_elements right)
  | Set _, Set _ -> Int.compare (clojure_hasheq left) (clojure_hasheq right)
  | Map _, Map _ -> Int.compare (clojure_hasheq left) (clojure_hasheq right)
  | Tuple left, Tuple right -> compare_list_with (compare_option_with compare_value) (canon_tuple_elements left) (canon_tuple_elements right)
  | Tuple left, List right ->
    compare_list_with (compare_option_with compare_value) (canon_tuple_elements left) (List.map (fun value -> Some value) right)
  | _ ->
    let rank_comparison = Int.compare (value_type_rank left) (value_type_rank right) in
    if rank_comparison <> 0 then rank_comparison else compare left right

and compare_map_entry (left_key, left_value) (right_key, right_value) =
  let comparison = compare_value left_key right_key in
  if comparison <> 0 then comparison else compare_value left_value right_value

let first_nonzero comparisons =
  List.find_opt (( <> ) 0) comparisons
  |> Option.value ~default:0

(* Upstream combine-cmp short-circuits per component; keep the same
   early-exit so most comparisons only run the components needed to
   disambiguate (typically just e or a). *)
let compare_datom_eavt left right =
  let cmp = Int.compare left.e right.e in
  if cmp <> 0 then cmp
  else
    let cmp = compare_attr left.a right.a in
    if cmp <> 0 then cmp
    else
      let cmp = compare_value left.v right.v in
      if cmp <> 0 then cmp else Int.compare left.tx right.tx

let compare_datom_aevt left right =
  let cmp = compare_attr left.a right.a in
  if cmp <> 0 then cmp
  else
    let cmp = Int.compare left.e right.e in
    if cmp <> 0 then cmp
    else
      let cmp = compare_value left.v right.v in
      if cmp <> 0 then cmp else Int.compare left.tx right.tx

let compare_datom_avet left right =
  let cmp = compare_attr left.a right.a in
  if cmp <> 0 then cmp
  else
    let cmp = compare_value left.v right.v in
    if cmp <> 0 then cmp
    else
      let cmp = Int.compare left.e right.e in
      if cmp <> 0 then cmp else Int.compare left.tx right.tx

let compare_datom index left right =
  match index with
  | Eavt -> compare_datom_eavt left right
  | Aevt -> compare_datom_aevt left right
  | Avet -> compare_datom_avet left right

let rec normalize_value = function
  | List values -> List (List.map normalize_value values)
  | Vector values -> Vector (List.map normalize_value values)
  | Map entries ->
    entries
    |> List.map (fun (key, value) -> normalize_value key, normalize_value value)
    |> List.sort_uniq compare_map_entry
    |> fun entries -> Map entries
  | Set values ->
    values
    |> List.map normalize_value
    |> List.sort_uniq compare_value
    |> fun values -> Set values
  | Tuple values ->
    (* the storage wire format cannot distinguish a None hole from a present
       nil: both serialize as null. upstream has no hole concept at all — an
       absent tuple component is simply nil — so the canonical form is
       Some Nil, and holes normalize to it here; otherwise a storage round
       trip would silently rewrite the value into a different tree key. *)
    Tuple
      (List.map
         (fun value ->
           match value with
           | None -> Some Nil
           | Some value -> Some (normalize_value value))
         values)
  | value -> value

let normalize_datom_value d =
  { d with v = normalize_value d.v }
