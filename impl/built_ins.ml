open Datascript_types

type regex = Platform.regex

let compare_value = Util.compare_value

let normalize_value = Util.normalize_value

let map_get_value entries key =
  entries
  |> List.find_map (fun (entry_key, entry_value) ->
    if compare_value entry_key key = 0 then Some entry_value else None)

let value_get collection key =
  match collection, key with
  | Map entries, key -> map_get_value entries key
  | Set values, key ->
    if List.exists (fun value -> compare_value value key = 0) values then Some key else None
  | (List values | Vector values), Int64 index ->
    (match Util.int64_to_int index with
     | Some index when index >= 0 && index < List.length values -> Some (List.nth values index)
     | _ -> None)
  | Tuple values, Int64 index ->
    (match Util.int64_to_int index with
     | Some index when index >= 0 && index < List.length values ->
       (match List.nth values index with
        | Some value -> Some value
        | None -> Some Nil)
     | _ -> None)
  | _ -> None

let value_count = function
  | String value -> Some (String.length value)
  | List values | Vector values | Set values -> Some (List.length values)
  | Map entries -> Some (List.length entries)
  | Tuple values -> Some (List.length values)
  | Nil | Int64 _ | Float _ | Bool _ | Keyword _ | Symbol _ | Uuid _ | Instant _ | Regex _ | Ref _ | TxRef | Ref_to _ -> None

let value_has_count expected value =
  match value_count value with
  | Some count -> count = expected
  | None -> false

let value_is_not_empty value =
  match value_count value with
  | Some count -> count > 0
  | None -> false

let matches_value_predicate predicate value =
  (* Ref values are entity ids — plain numbers upstream — so numeric
     predicates and arithmetic see them as integers *)
  match predicate, value with
  (* Instant is a date, not a number — upstream number?/integer? reject it *)
  | NumberValue, (Int64 _ | Float _ | Ref _) -> true
  | IntegerValue, (Int64 _ | Ref _) -> true
  | StringValue, String _ -> true
  | BooleanValue, Bool _ -> true
  | KeywordValue, Keyword _ -> true
  | _ -> false

let matches_numeric_predicate predicate value =
  match predicate, value with
  | ZeroNumber, Int64 value -> value = 0L
  | ZeroNumber, Ref value -> value = 0
  | ZeroNumber, Float value -> value = 0.0
  | ZeroNumber, Instant value -> value = 0L
  | PositiveNumber, Int64 value -> value > 0L
  | PositiveNumber, Ref value -> value > 0
  | PositiveNumber, Float value -> value > 0.0
  | PositiveNumber, Instant value -> value > 0L
  | NegativeNumber, Int64 value -> value < 0L
  | NegativeNumber, Ref value -> value < 0
  | NegativeNumber, Float value -> value < 0.0
  | NegativeNumber, Instant value -> value < 0L
  | EvenInteger, Int64 value -> Int64.rem value 2L = 0L
  | EvenInteger, Ref value -> value mod 2 = 0
  | EvenInteger, Instant value -> Int64.rem value 2L = 0L
  | OddInteger, Int64 value -> Int64.rem value 2L <> 0L
  | OddInteger, Ref value -> value mod 2 <> 0
  | OddInteger, Instant value -> Int64.rem value 2L <> 0L
  | (EvenInteger | OddInteger), Float _ -> false
  | _, _ -> false

let matches_comparison_predicate predicate comparison =
  match predicate with
  | LessThan -> comparison < 0
  | GreaterThan -> comparison > 0
  | LessOrEqual -> comparison <= 0
  | GreaterOrEqual -> comparison >= 0

let comparison_chain_matches predicate = function
  | [] -> invalid_arg "comparison predicate requires at least one argument"
  | [ _ ] -> true
  | first :: rest ->
    let rec matches left = function
      | [] -> true
      | right :: rest ->
        matches_comparison_predicate predicate (compare_value left right) && matches right rest
    in
    matches first rest

let all_values_equal = function
  | [] | [ _ ] -> true
  | first :: rest -> List.for_all (fun value -> compare_value first value = 0) rest

let numeric_value = function
  | Int64 value -> Some (`Int64 value)
  | Ref value -> Some (`Int64 (Int64.of_int value))
  | Instant value -> Some (`Int64 value)
  | Float value -> Some (`Float value)
  | _ -> None

let arithmetic_values values =
  let rec collect acc has_float = function
    | [] -> Some (List.rev acc, has_float)
    | value :: rest ->
      (match numeric_value value with
       | None -> None
       | Some (`Int64 value) -> collect (`Int64 value :: acc) has_float rest
       | Some (`Float value) -> collect (`Float value :: acc) true rest)
  in
  collect [] false values

let float_of_numeric = function
  | `Int64 value -> Int64.to_float value
  | `Float value -> value

let fold_int64 op initial items =
  List.fold_left (fun acc item -> match item with `Int64 value -> op acc value | `Float _ -> assert false) initial items

let fold_float op initial items =
  List.fold_left (fun acc item -> op acc (float_of_numeric item)) initial items

let integer_pair = function
  | [ `Int64 left; `Int64 right ] -> Some (left, right)
  | _ -> None

let clojure_mod left right =
  let remainder = Int64.rem left right in
  if remainder = 0L || (remainder > 0L) = (right > 0L) then
    remainder
  else
    Int64.add remainder right

let eval_arithmetic op values =
  match op, values, arithmetic_values values with
  | QuotientNumbers, _, Some (items, _) ->
    let left, right =
      match integer_pair items with
      | Some pair -> pair
      | None -> invalid_arg "integer arithmetic expects two integer values"
    in
    Some (Int64 (Int64.div left right))
  | RemainderNumbers, _, Some (items, _) ->
    let left, right =
      match integer_pair items with
      | Some pair -> pair
      | None -> invalid_arg "integer arithmetic expects two integer values"
    in
    Some (Int64 (Int64.rem left right))
  | ModuloNumbers, _, Some (items, _) ->
    let left, right =
      match integer_pair items with
      | Some pair -> pair
      | None -> invalid_arg "integer arithmetic expects two integer values"
    in
    Some (Int64 (clojure_mod left right))
  | (QuotientNumbers | RemainderNumbers | ModuloNumbers), _, None ->
    invalid_arg "integer arithmetic expects two integer values"
  | _, _, None -> invalid_arg "arithmetic expects numeric values"
  | IncrementNumber, _, Some ([ `Int64 value ], _) -> Some (Int64 (Int64.add value 1L))
  | IncrementNumber, _, Some ([ `Float value ], _) -> Some (Float (value +. 1.0))
  | DecrementNumber, _, Some ([ `Int64 value ], _) -> Some (Int64 (Int64.sub value 1L))
  | DecrementNumber, _, Some ([ `Float value ], _) -> Some (Float (value -. 1.0))
  | (IncrementNumber | DecrementNumber), _, _ -> invalid_arg "unary arithmetic expects one value"
  | AddNumbers, _, Some (items, has_float) ->
    if has_float then
      Some (Float (fold_float ( +. ) 0.0 items))
    else
      Some (Int64 (fold_int64 Int64.add 0L items))
  | SubtractNumbers, _, Some ([], _) -> invalid_arg "subtraction expects at least one value"
  | SubtractNumbers, _, Some ([ `Int64 value ], _) -> Some (Int64 (Int64.neg value))
  | SubtractNumbers, _, Some ([ `Float value ], _) -> Some (Float (~-. value))
  | SubtractNumbers, _, Some (first :: rest, has_float) ->
    if has_float then
      Some (Float (List.fold_left (fun acc item -> acc -. float_of_numeric item) (float_of_numeric first) rest))
    else
      (match first with
       | `Int64 first -> Some (Int64 (fold_int64 Int64.sub first rest))
       | `Float _ -> assert false)
  | MultiplyNumbers, _, Some (items, has_float) ->
    if has_float then
      Some (Float (fold_float ( *. ) 1.0 items))
    else
      Some (Int64 (fold_int64 Int64.mul 1L items))
  | DivideNumbers, _, Some ([], _) -> invalid_arg "division expects at least one value"
  | DivideNumbers, _, Some ([ item ], _) -> Some (Float (1.0 /. float_of_numeric item))
  | DivideNumbers, _, Some (first :: rest, has_float) ->
    let result = List.fold_left (fun acc item -> acc /. float_of_numeric item) (float_of_numeric first) rest in
    let integral = Float.is_integer result in
    if has_float || not integral then
      Some (Float result)
    else
      Some (Int64 (Int64.of_float result))

let normalized_comparison comparison =
  if comparison < 0 then -1 else if comparison > 0 then 1 else 0

let extremum_value op first rest =
  let better =
    match op with
    | MinimumValue -> fun current candidate -> compare_value candidate current < 0
    | MaximumValue -> fun current candidate -> compare_value candidate current > 0
  in
  List.fold_left (fun current candidate -> if better current candidate then candidate else current) first rest

let string_starts_with value prefix =
  let prefix_length = String.length prefix in
  String.length value >= prefix_length && String.sub value 0 prefix_length = prefix

let string_ends_with value suffix =
  let value_length = String.length value in
  let suffix_length = String.length suffix in
  value_length >= suffix_length && String.sub value (value_length - suffix_length) suffix_length = suffix

let string_index_of value needle =
  let value_length = String.length value in
  let needle_length = String.length needle in
  let rec scan index =
    if index + needle_length > value_length then
      None
    else if String.sub value index needle_length = needle then
      Some index
    else
      scan (index + 1)
  in
  scan 0

let string_includes value needle =
  Option.is_some (string_index_of value needle)

let string_last_index_of value needle =
  let needle_length = String.length needle in
  let rec scan index =
    if index < 0 then
      None
    else if String.sub value index needle_length = needle then
      Some index
    else
      scan (index - 1)
  in
  scan (String.length value - needle_length)

let is_ascii_whitespace = function
  | ' ' | '\n' | '\r' | '\t' | '\012' -> true
  | _ -> false

let string_is_blank value =
  String.for_all is_ascii_whitespace value

let split_string value separator =
  if separator = "" then
    invalid_arg "split separator cannot be empty";
  let separator_length = String.length separator in
  let rec collect start acc =
    match string_index_of (String.sub value start (String.length value - start)) separator with
    | None -> List.rev (String.sub value start (String.length value - start) :: acc)
    | Some relative_index ->
      let index = start + relative_index in
      collect (index + separator_length) (String.sub value start (index - start) :: acc)
  in
  collect 0 []

let split_string_limited value separator limit =
  if limit <= 0 then
    split_string value separator
  else if limit = 1 then
    [ value ]
  else begin
    if separator = "" then
      invalid_arg "split separator cannot be empty";
    let separator_length = String.length separator in
    let rec collect start remaining acc =
      if remaining = 1 then
        List.rev (String.sub value start (String.length value - start) :: acc)
      else
        match string_index_of (String.sub value start (String.length value - start)) separator with
        | None -> List.rev (String.sub value start (String.length value - start) :: acc)
        | Some relative_index ->
          let index = start + relative_index in
          collect
            (index + separator_length)
            (remaining - 1)
            (String.sub value start (index - start) :: acc)
    in
    collect 0 limit []
  end

let split_lines value =
  let length = String.length value in
  let rec collect start index acc =
    if index >= length then
      List.rev (String.sub value start (length - start) :: acc)
    else
      match value.[index] with
      | '\n' ->
        collect (index + 1) (index + 1) (String.sub value start (index - start) :: acc)
      | '\r' ->
        let next_index = if index + 1 < length && value.[index + 1] = '\n' then index + 2 else index + 1 in
        collect next_index next_index (String.sub value start (index - start) :: acc)
      | _ -> collect start (index + 1) acc
  in
  collect 0 0 []

let string_of_query_value = function
  | String value -> value
  | Symbol value -> value
  | Nil -> ""
  | Int64 value -> Int64.to_string value
  | Float value -> string_of_float value
  | Bool true -> "true"
  | Bool false -> "false"
  | Keyword value -> ":" ^ value
  | Uuid value -> value
  | Instant value -> Int64.to_string value
  | Regex value -> value
  | Ref entity_id -> string_of_int entity_id
  | List _ | Vector _ | Map _ | Set _ | Tuple _ | TxRef | Ref_to _ -> invalid_arg "cannot stringify composite query value"

let escaped_string_literal value =
  let buffer = Buffer.create (String.length value + 2) in
  Buffer.add_char buffer '"';
  String.iter
    (function
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | ch -> Buffer.add_char buffer ch)
    value;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

let rec print_query_value ~readably = function
  | String value -> if readably then escaped_string_literal value else value
  | Symbol value -> value
  | Nil -> "nil"
  | Int64 value -> Int64.to_string value
  | Float value -> string_of_float value
  | Bool true -> "true"
  | Bool false -> "false"
  | Keyword value -> ":" ^ value
  | Uuid value -> value
  | Instant value ->
    if readably then "#inst \"" ^ Util.string_of_instant_millis value ^ "\"" else Int64.to_string value
  | Regex value -> "#\"" ^ value ^ "\""
  | Ref entity_id -> string_of_int entity_id
  | List values -> "(" ^ print_query_values ~readably values ^ ")"
  | Vector values -> "[" ^ print_query_values ~readably values ^ "]"
  | Set values -> "#{" ^ print_query_values ~readably values ^ "}"
  | Map entries ->
    entries
    |> List.map (fun (key, value) -> print_query_value ~readably key ^ " " ^ print_query_value ~readably value)
    |> String.concat ", "
    |> fun body -> "{" ^ body ^ "}"
  | Tuple values ->
    values
    |> List.map (function
      | None -> "nil"
      | Some value -> print_query_value ~readably value)
    |> String.concat " "
    |> fun body -> "[" ^ body ^ "]"
  | TxRef -> "#datascript/tx"
  | Ref_to _ -> "#datascript/ref"

and print_query_values ~readably values =
  values |> List.map (print_query_value ~readably) |> String.concat " "

let collection_string_values = function
  | List values | Vector values | Set values -> Some (List.map string_of_query_value values)
  | Tuple values ->
    values
    |> List.map (function
      | Some value -> string_of_query_value value
      | None -> "")
    |> fun values -> Some values
  | _ -> None

let replace_string ?(first_only = false) value pattern replacement =
  if pattern = "" then
    value
  else
    let pattern_length = String.length pattern in
    let buffer = Buffer.create (String.length value) in
    let rec loop index =
      match string_index_of (String.sub value index (String.length value - index)) pattern with
      | None -> Buffer.add_substring buffer value index (String.length value - index)
      | Some relative_index ->
        let match_index = index + relative_index in
        Buffer.add_substring buffer value index (match_index - index);
        Buffer.add_string buffer replacement;
        let next_index = match_index + pattern_length in
        if first_only then
          Buffer.add_substring buffer value next_index (String.length value - next_index)
        else
          loop next_index
    in
    loop 0;
    Buffer.contents buffer

let compile_regex pattern =
  Platform.compile_regex pattern

let validate_regex = Platform.validate_regex

let replace_regex ?(first_only = false) value pattern replacement =
  let regex = compile_regex pattern in
  Platform.replace_regex ~first_only regex value replacement

let string_escape_replacement replacements ch =
  let key = String (String.make 1 ch) in
  List.find_map
    (fun (replacement_key, replacement_value) ->
      if compare_value replacement_key key = 0 then Some (string_of_query_value replacement_value) else None)
    replacements

let escape_string value replacements =
  let buffer = Buffer.create (String.length value) in
  String.iter
    (fun ch ->
      match string_escape_replacement replacements ch with
      | Some replacement -> Buffer.add_string buffer replacement
      | None -> Buffer.add_char buffer ch)
    value;
  Buffer.contents buffer

let regex_pattern_of_result = function
  | Result_value (Regex pattern) | Result_value (String pattern) -> Some pattern
  | _ -> None

let regex_find pattern value =
  let regex = compile_regex pattern in
  Platform.regex_find regex value

let regex_matches pattern value =
  let regex = compile_regex pattern in
  Platform.regex_matches regex value

let regex_seq pattern value =
  let regex = compile_regex pattern in
  Platform.regex_seq regex value

let split_regex value pattern =
  Platform.split_regex (compile_regex pattern) value

let split_regex_limited value pattern limit =
  Platform.split_regex_limited (compile_regex pattern) value limit

let reverse_string value =
  String.init (String.length value) (fun index -> value.[String.length value - index - 1])

let capitalize_string value =
  match String.length value with
  | 0 -> value
  | length ->
    String.make 1 (Char.uppercase_ascii value.[0])
    ^ String.lowercase_ascii (String.sub value 1 (length - 1))

let trim_left_with pred value =
  let length = String.length value in
  let rec first_non_matching index =
    if index >= length then length
    else if pred value.[index] then first_non_matching (index + 1)
    else index
  in
  let start = first_non_matching 0 in
  String.sub value start (length - start)

let trim_right_with pred value =
  let rec last_non_matching index =
    if index < 0 then -1
    else if pred value.[index] then last_non_matching (index - 1)
    else index
  in
  String.sub value 0 (last_non_matching (String.length value - 1) + 1)

let trim_with pred value =
  value |> trim_left_with pred |> trim_right_with pred

let is_newline = function
  | '\n' | '\r' -> true
  | _ -> false

let query_result_value = function
  | Result_value value -> Some value
  | Result_entity entity_id -> Some (Ref entity_id)
  | Result_attr attr -> Some (Keyword attr)
  | Result_db _ | Result_pull _ -> None

let float_of_result = function
  | Result_value (Int64 value) -> Int64.to_float value
  | Result_value (Float value) -> value
  | Result_value (Instant value) -> Int64.to_float value
  | _ -> invalid_arg "aggregate expects numeric values"

let numeric_values values = List.map float_of_result values

let sum_result values =
  let rec sum int_total float_total has_float = function
    | [] ->
      if has_float then Result_value (Float float_total) else Result_value (Int64 int_total)
    | Result_value (Int64 value) :: rest ->
      sum (Int64.add int_total value) (float_total +. Int64.to_float value) has_float rest
    | Result_value (Float value) :: rest ->
      sum int_total (float_total +. value) true rest
    | Result_value (Instant value) :: rest ->
      sum int_total (float_total +. Int64.to_float value) true rest
    | _ -> invalid_arg "aggregate expects numeric values"
  in
  sum 0L 0.0 false values

let average values =
  let values = numeric_values values in
  match values with
  | [] -> invalid_arg "aggregate over empty input"
  | values ->
    List.fold_left ( +. ) 0.0 values /. float_of_int (List.length values)

let median values =
  let values = numeric_values values |> List.sort compare in
  match values with
  | [] -> invalid_arg "aggregate over empty input"
  | values ->
    let len = List.length values in
    if len mod 2 = 1 then
      List.nth values (len / 2)
    else
      let upper = List.nth values (len / 2) in
      let lower = List.nth values ((len / 2) - 1) in
      (lower +. upper) /. 2.0

let variance values =
  let values = numeric_values values in
  match values with
  | [] -> invalid_arg "aggregate over empty input"
  | values ->
    let mean = List.fold_left ( +. ) 0.0 values /. float_of_int (List.length values) in
    values
    |> List.map (fun value ->
      let diff = value -. mean in
      diff *. diff)
    |> List.fold_left ( +. ) 0.0
    |> fun sum -> sum /. float_of_int (List.length values)

let rec take n values =
  if n <= 0 then
    []
  else
    match values with
    | [] -> []
    | value :: rest -> value :: take (n - 1) rest

let rec drop n values =
  if n <= 0 then
    values
  else
    match values with
    | [] -> []
    | _ :: rest -> drop (n - 1) rest

let tuple_of_results values =
  Tuple
    (List.map
       (function
         | Result_value value -> Some value
         | Result_entity entity_id -> Some (Ref entity_id)
         | Result_attr attr -> Some (Keyword attr)
         | Result_db _ | Result_pull _ -> None)
       values)

let compare_result_for_aggregate left right =
  match left, right with
  | Result_value left, Result_value right -> compare_value left right
  | _ -> compare left right

let min_result_for_aggregate left right =
  if compare_result_for_aggregate left right <= 0 then left else right

let max_result_for_aggregate left right =
  if compare_result_for_aggregate left right >= 0 then left else right

let random_result values =
  match values with
  | [] -> invalid_arg "aggregate over empty input"
  | values -> List.nth values (Random.int (List.length values))

let random_results amount values =
  List.init amount (fun _ -> random_result values)

let sample_results amount values =
  values
  |> List.map (fun value -> Random.bits (), value)
  |> List.sort compare
  |> List.map snd
  |> take amount

let aggregate_result aggregate values =
  match aggregate, values with
  | Count, values -> Result_value (Int64 (Int64.of_int (List.length values)))
  | CountDistinct, values -> Result_value (Int64 (Int64.of_int (List.length (List.sort_uniq compare values))))
  | Distinct, values ->
    values
    |> List.filter_map query_result_value
    |> fun values -> Result_value (normalize_value (Set values))
  | Sum, values -> sum_result values
  | Avg, _ when values = [] -> invalid_arg "aggregate over empty input"
  | Avg, values -> Result_value (Float (average values))
  | Median, values -> Result_value (Float (median values))
  | Variance, values -> Result_value (Float (variance values))
  | Stddev, values -> Result_value (Float (sqrt (variance values)))
  | Min, first :: rest -> List.fold_left min_result_for_aggregate first rest
  | Max, first :: rest -> List.fold_left max_result_for_aggregate first rest
  | MinN amount, values ->
    values
    |> List.sort compare_result_for_aggregate
    |> take amount
    |> tuple_of_results
    |> fun value -> Result_value value
  | MaxN amount, values ->
    let values = List.sort compare_result_for_aggregate values in
    values
    |> drop (List.length values - amount)
    |> tuple_of_results
    |> fun value -> Result_value value
  | Rand, values -> random_result values
  | RandN amount, values ->
    values
    |> random_results amount
    |> tuple_of_results
    |> fun value -> Result_value value
  | Sample amount, values ->
    values
    |> sample_results amount
    |> tuple_of_results
    |> fun value -> Result_value value
  | (Min | Max), [] -> invalid_arg "aggregate over empty input"
  | (MinNVar _ | MaxNVar _ | RandNVar _ | SampleVar _), _ ->
    invalid_arg "dynamic aggregate amount was not resolved"
  | CustomVar _, _ -> invalid_arg "custom aggregate input was not resolved"
  | Custom f, values -> f values

let value_is_truthy = function
  | Nil | Bool false -> false
  | _ -> true

let boolean_and_value = function
  | [] -> Bool true
  | first :: rest ->
    let rec last_truthy current = function
      | [] -> current
      | value :: rest ->
        if value_is_truthy value then
          last_truthy value rest
        else
          value
    in
    if value_is_truthy first then
      last_truthy first rest
    else
      first

let boolean_or_value = function
  | [] -> Nil
  | first :: rest ->
    let rec first_truthy current = function
      | [] -> current
      | value :: rest ->
        if value_is_truthy current then
          current
        else
          first_truthy value rest
    in
    first_truthy first rest

let split_at count values =
  let rec split index left right =
    if index = 0 then
      List.rev left, right
    else
      match right with
      | [] -> List.rev left, []
      | value :: rest -> split (index - 1) (value :: left) rest
  in
  split count [] values

let values_equal left right =
  compare_value left right = 0

let type_keyword_of_value = function
  | Int64 _ -> "type/int"
  | Float _ -> "type/float"
  | String _ -> "type/string"
  | Symbol _ -> "type/symbol"
  | Bool _ -> "type/bool"
  | Nil -> "type/nil"
  | Keyword _ -> "type/keyword"
  | Uuid _ -> "type/uuid"
  | Instant _ -> "type/instant"
  | Regex _ -> "type/regex"
  | Ref _ -> "type/ref"
  | List _ -> "type/list"
  | Vector _ -> "type/vector"
  | Map _ -> "type/map"
  | Set _ -> "type/set"
  | Tuple _ -> "type/tuple"
  | TxRef -> "type/tx-ref"
  | Ref_to _ -> "type/ref-to"

let value_contains collection key =
  match collection, key with
  | Map entries, key ->
    List.exists (fun (entry_key, _) -> compare_value entry_key key = 0) entries
  | Set values, key ->
    List.exists (fun value -> compare_value value key = 0) values
  | (List values | Vector values), Int64 index ->
    (match Util.int64_to_int index with
     | Some index -> index >= 0 && index < List.length values
     | None -> false)
  | Tuple values, Int64 index ->
    (match Util.int64_to_int index with
     | Some index -> index >= 0 && index < List.length values
     | None -> false)
  | _ -> false

let range_values start_value end_value step =
  if step = 0L then invalid_arg "range step cannot be zero";
  let rec collect value acc =
    Query_timeout.poll ();
    if (step > 0L && value >= end_value) || (step < 0L && value <= end_value) then
      List.rev acc
    else
      collect (Int64.add value step) (value :: acc)
  in
  collect start_value []
