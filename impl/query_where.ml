open Datascript_types

let prefer_index_probes ~factor probes index =
  match Persistent_sorted_set.known_count index with
  | Some size -> probes <= size / factor
  | None -> true (* Counting a restored index would itself require a full scan. *)

(* A stored max_eid excludes transaction IDs. References can also point
   beyond the largest subject, so check the actual candidates before indexing. *)
let can_use_dense_ids db ids =
  let max_e = db.max_datom_e in
  max_e <= 50_000 && List.for_all (fun eid -> eid >= 0 && eid <= max_e) ids

type bindings = (string * query_result) list

module Make (Context : sig
  val query_evaluator_context : Query_eval.evaluator_context
  val edn_string_of_value : value -> string
  val query_source_context : db -> Query.source_context
  val query_match_context : db -> Query.match_context
  val eval_query_term : db -> bindings -> query_term -> query_result option
  val collect_query_terms_exn : db -> bindings -> query_term list -> query_result list
  val bind_var : db -> string -> query_result -> bindings -> bindings option
  val match_query_source_pattern : db -> query_source -> bindings -> query_term list -> bindings list
  val match_source_pattern : db -> (string * query_source) list -> string -> bindings -> query_term list -> bindings list
  val match_relation_source_pattern : db -> (string * query_source) list -> string -> bindings -> query_term list -> bindings list
  val bind_relation_row : db -> bindings -> string list -> query_result list -> bindings option
  val collection_values_of_input : db -> query_result -> query_result list option
  val row_values_of_input : db -> query_result -> query_result list option
  val eval_ground_term_tuple : db -> bindings -> query_result -> string list -> bindings list
  val eval_ground_term_relation : db -> bindings -> query_result -> string list -> bindings list
  val rule_invocation_binding : db -> bindings -> query_rule -> query_term list -> bindings option
  val rule_invocation_callables : Query.query_callables -> bindings -> query_rule -> query_term list -> Query.query_callables
  val propagate_rule_binding : db -> bindings -> bindings -> query_rule -> query_term list -> bindings option
  val query_result_entity_id : db -> query_result -> entity_id option
  val is_ref_attr : db -> attr -> bool
  val cardinality_one : db -> attr -> bool
  val normalize_value : value -> value
end) = struct
  open Context

  let empty_query_callables = Query.empty_query_callables
  let callable_predicate = Query.callable_predicate
  let callable_function = Query.callable_function
  let source = Query.source
  let sources_with_root_default = Query.sources_with_root_default
  let source_db = Query.source_db
  let query_source_db = Query.query_source_db

  let matching_rules_for_invocation rules name terms =
    match Query.matching_rules rules name (List.length terms) with
    | [] ->
      invalid_arg
        ( "Unknown rule '"
        ^ name
        ^ " in "
        ^ Query.query_call_string ~value_to_string:edn_string_of_value name terms )
    | rules -> rules

  let eval_missing_clause = Query_eval.eval_missing_clause query_evaluator_context
  let eval_get_else_clause = Query_eval.eval_get_else_clause query_evaluator_context
  let eval_get_some_clause = Query_eval.eval_get_some_clause query_evaluator_context
  let eval_ground_tuple = Query_eval.eval_ground_tuple query_evaluator_context
  let eval_ground_result = Query_eval.eval_ground_result query_evaluator_context
  let eval_get_value_clause = Query_eval.eval_get_value_clause query_evaluator_context
  let eval_get_default_value_clause = Query_eval.eval_get_default_value_clause query_evaluator_context
  let eval_count_value_clause = Query_eval.eval_count_value_clause query_evaluator_context
  let value_has_count = Query_eval.value_has_count
  let value_is_not_empty = Query_eval.value_is_not_empty
  let eval_value_predicate_clause = Query_eval.eval_value_predicate_clause query_evaluator_context
  let eval_type_predicate_clause = Query_eval.eval_type_predicate_clause query_evaluator_context
  let eval_numeric_predicate_clause = Query_eval.eval_numeric_predicate_clause query_evaluator_context
  let eval_comparison_predicate_clause = Query_eval.eval_comparison_predicate_clause query_evaluator_context
  let eval_comparison_predicate_n_clause = Query_eval.eval_comparison_predicate_n_clause query_evaluator_context
  let eval_equality_predicate_clause = Query_eval.eval_equality_predicate_clause query_evaluator_context
  let eval_arithmetic_clause = Query_eval.eval_arithmetic_clause query_evaluator_context
  let eval_compare_value_clause = Query_eval.eval_compare_value_clause query_evaluator_context
  let eval_extremum_value_clause = Query_eval.eval_extremum_value_clause query_evaluator_context
  let eval_boolean_predicate_clause = Query_eval.eval_boolean_predicate_clause query_evaluator_context
  let eval_boolean_not_predicate_clause = Query_eval.eval_boolean_not_predicate_clause query_evaluator_context
  let eval_boolean_not_clause = Query_eval.eval_boolean_not_clause query_evaluator_context
  let eval_identity_value_clause = Query_eval.eval_identity_value_clause query_evaluator_context
  let eval_boolean_and_predicate_clause = Query_eval.eval_boolean_and_predicate_clause query_evaluator_context
  let eval_boolean_and_clause = Query_eval.eval_boolean_and_clause query_evaluator_context
  let eval_boolean_or_predicate_clause = Query_eval.eval_boolean_or_predicate_clause query_evaluator_context
  let eval_boolean_or_clause = Query_eval.eval_boolean_or_clause query_evaluator_context
  let eval_random_value_clause = Query_eval.eval_random_value_clause query_evaluator_context
  let eval_random_int_value_clause = Query_eval.eval_random_int_value_clause query_evaluator_context
  let eval_differ_predicate_clause = Query_eval.eval_differ_predicate_clause query_evaluator_context
  let eval_identical_predicate_clause = Query_eval.eval_identical_predicate_clause query_evaluator_context
  let eval_type_value_clause = Query_eval.eval_type_value_clause query_evaluator_context
  let eval_meta_value_clause = Query_eval.eval_meta_value_clause query_evaluator_context
  let eval_name_value_clause = Query_eval.eval_name_value_clause query_evaluator_context
  let eval_namespace_value_clause = Query_eval.eval_namespace_value_clause query_evaluator_context
  let eval_keyword_from_name_clause = Query_eval.eval_keyword_from_name_clause query_evaluator_context
  let eval_keyword_from_namespace_name_clause = Query_eval.eval_keyword_from_namespace_name_clause query_evaluator_context
  let string_starts_with = Query_eval.string_starts_with
  let string_ends_with = Query_eval.string_ends_with
  let string_index_of = Query_eval.string_index_of
  let string_includes = Query_eval.string_includes
  let string_last_index_of = Query_eval.string_last_index_of
  let eval_string_predicate_clause = Query_eval.eval_string_predicate_clause query_evaluator_context
  let eval_string_index_clause = Query_eval.eval_string_index_clause query_evaluator_context
  let eval_string_substring_clause = Query_eval.eval_string_substring_clause query_evaluator_context
  let eval_print_string_clause = Query_eval.eval_print_string_clause query_evaluator_context
  let eval_string_build_clause = Query_eval.eval_string_build_clause query_evaluator_context
  let eval_string_join_clause = Query_eval.eval_string_join_clause query_evaluator_context
  let eval_string_join_plain_clause = Query_eval.eval_string_join_plain_clause query_evaluator_context
  let eval_string_replace_clause = Query_eval.eval_string_replace_clause query_evaluator_context
  let eval_string_escape_clause = Query_eval.eval_string_escape_clause query_evaluator_context
  let regex_find = Query_eval.regex_find
  let regex_matches = Query_eval.regex_matches
  let eval_re_pattern_value_clause = Query_eval.eval_re_pattern_value_clause query_evaluator_context
  let eval_regex_string_clause = Query_eval.eval_regex_string_clause query_evaluator_context
  let eval_regex_predicate_clause = Query_eval.eval_regex_predicate_clause query_evaluator_context
  let eval_re_seq_value_clause = Query_eval.eval_re_seq_value_clause query_evaluator_context
  let eval_string_blank_clause = Query_eval.eval_string_blank_clause query_evaluator_context
  let is_ascii_whitespace = Query_eval.is_ascii_whitespace
  let eval_string_split_clause = Query_eval.eval_string_split_clause query_evaluator_context
  let eval_string_split_limit_clause = Query_eval.eval_string_split_limit_clause query_evaluator_context
  let eval_string_split_lines_clause = Query_eval.eval_string_split_lines_clause query_evaluator_context
  let reverse_string = Query_eval.reverse_string
  let capitalize_string = Query_eval.capitalize_string
  let trim_left_with = Query_eval.trim_left_with
  let trim_right_with = Query_eval.trim_right_with
  let trim_with = Query_eval.trim_with
  let is_newline = Query_eval.is_newline
  let eval_string_transform_clause = Query_eval.eval_string_transform_clause query_evaluator_context
  let eval_contains_value_clause = Query_eval.eval_contains_value_clause query_evaluator_context
  let eval_tuple_function = Query_eval.eval_tuple_function query_evaluator_context
  let eval_collection_value_clause = Query_eval.eval_collection_value_clause query_evaluator_context
  let eval_hash_map_value_clause = Query_eval.eval_hash_map_value_clause query_evaluator_context
  let eval_range_end_value_clause = Query_eval.eval_range_end_value_clause query_evaluator_context
  let eval_range_value_clause = Query_eval.eval_range_value_clause query_evaluator_context
  let eval_range_step_value_clause = Query_eval.eval_range_step_value_clause query_evaluator_context
  let eval_untuple_function = Query_eval.eval_untuple_function query_evaluator_context

  let project_binding = Query.project_binding
  let ( let* ) = Option.bind

  let query_callables_empty (callables : Query.query_callables) =
    callables.callable_predicates = []
    && callables.callable_functions = []
    && callables.callable_aggregates = []
    && callables.callable_aliases = []

  type relation =
    { attrs : string list
    ; rows : query_result array list
    ; lookup_vars : (string * db) list
    ; unique_rows : bool
    }

  let unique_vars terms =
    terms
    |> List.filter_map (function
      | QVar name -> Some name
      | _ -> None)
    |> List.fold_left
         (fun vars var -> if List.mem var vars then vars else var :: vars)
         []
    |> List.rev

  let binding_row attrs binding =
    let rec collect acc = function
      | [] -> Some (Array.of_list (List.rev acc))
      | attr :: rest ->
        (match List.assoc_opt attr binding with
         | Some value -> collect (value :: acc) rest
         | None -> None)
    in
    collect [] attrs

  let direct_pattern_term = function
    | QVar _ | QEntity _ | QAttr _ | QValue _ | QWildcard -> true
    | QIdent _ | QLookupRef _ | QSource _ -> false

  let pattern_vars_unique terms =
    let var_count = List.length (List.filter_map (function QVar var -> Some var | _ -> None) terms) in
    List.length (unique_vars terms) = var_count

  let direct_pattern_terms terms =
    List.for_all direct_pattern_term terms && pattern_vars_unique terms

  let result_of_pattern_position datom position =
    match position with
    | 0 -> Query.result_of_datom_e datom
    | 1 -> Query.result_of_datom_a datom
    | 2 -> Query.result_of_ref (Query.result_of_datom_v datom)
    | 3 -> Query.result_of_datom_tx datom
    | 4 -> Query.result_of_datom_op datom
    | _ -> invalid_arg "invalid datom pattern position"

  let row_value row index = Array.get row index

  let row_binding attrs row = List.combine attrs (Array.to_list row)

  let direct_pattern_row attrs terms =
    let positions =
      attrs
      |> List.map (fun attr ->
        let rec find index = function
          | [] -> invalid_arg "pattern variable is missing from row"
          | QVar var :: _ when var = attr -> index
          | _ :: rest -> find (index + 1) rest
        in
        find 0 terms)
    in
    match positions with
    | [ p0 ] -> fun datom -> [| result_of_pattern_position datom p0 |]
    | [ p0; p1 ] ->
      fun datom ->
        [| result_of_pattern_position datom p0; result_of_pattern_position datom p1 |]
    | [ p0; p1; p2 ] ->
      fun datom ->
        [| result_of_pattern_position datom p0
         ; result_of_pattern_position datom p1
         ; result_of_pattern_position datom p2
        |]
    | _ ->
      let pos_arr = Array.of_list positions in
      fun datom -> Array.map (result_of_pattern_position datom) pos_arr

  let relation_lookup_vars source_db terms =
    let add_var vars = function
      | QVar var -> if List.mem_assoc var vars then vars else (var, source_db) :: vars
      | _ -> vars
    in
    let ref_attr_for_value = function
      | QAttr attr ->
        is_ref_attr source_db attr
        || (query_evaluator_context.is_reverse_ref attr
            && is_ref_attr source_db (query_evaluator_context.reverse_ref attr))
      | _ -> false
    in
    match terms with
    | [ e_term; a_term; v_term ] ->
      let vars = add_var [] e_term in
      let vars = if ref_attr_for_value a_term then add_var vars v_term else vars in
      List.rev vars
    | [ e_term; a_term; v_term; tx_term ]
    | [ e_term; a_term; v_term; tx_term; _ ] ->
      let vars = add_var [] e_term |> fun vars -> add_var vars tx_term in
      let vars = if ref_attr_for_value a_term then add_var vars v_term else vars in
      List.rev vars
    | _ -> []

  let relation_lookup_vars_of_source source terms =
    match source with
    | Relation_source _ -> []
    | Db_source source_db -> relation_lookup_vars source_db terms

  let attr_of_query_result = function
    | Result_attr attr | Result_value (Keyword attr | String attr | Symbol attr) -> Some attr
    | _ -> None

  (* A scalar input can supply the same transaction id as a parsed integer
     literal. Match both against the entity-valued transaction column. *)
  let transaction_term = function
    | QValue ((Int64 _ | Float _) as tx) as term ->
      (match Query.numeric_key tx with Some id -> QEntity id | None -> term)
    | term -> term

  let relation_rows_of_pattern_datoms (source_context : Query.source_context) source_db attrs terms datoms =
    (* A direct row skips matching. The index may return a superset for a
       transaction constraint and never filters on the operation. *)
    let can_direct =
      direct_pattern_terms terms
      &&
      match terms with
      | [ _; QAttr attr; _ ] | [ _; QAttr attr; _; (QVar _ | QWildcard) ] ->
        not (query_evaluator_context.is_reverse_ref attr)
      | [ _; QVar _; (QVar _ | QWildcard) ]
      | [ _; QVar _; (QVar _ | QWildcard); (QVar _ | QWildcard) ]
      | [ _; QVar _; (QVar _ | QWildcard); (QVar _ | QWildcard); (QVar _ | QWildcard) ] -> true
      | _ -> false
    in
    if can_direct then
      datoms |> Seq.map (direct_pattern_row attrs terms) |> List.of_seq
    else
      match terms with
      | [ e_term; a_term; v_term ] ->
        datoms
        |> Seq.filter_map (fun datom ->
          let* binding = source_context.match_data_pattern source_db [] e_term a_term v_term datom in
          binding_row attrs binding)
        |> List.of_seq
      | [ e_term; a_term; v_term; tx_term ] ->
        datoms
        |> Seq.filter_map (fun datom ->
          let* binding =
            source_context.match_data_pattern_tx source_db [] e_term a_term v_term (transaction_term tx_term) datom
          in
          binding_row attrs binding)
        |> List.of_seq
      | [ e_term; a_term; v_term; tx_term; op_term ] ->
        datoms
        |> Seq.filter_map (fun datom ->
          let* binding =
            source_context.match_data_pattern_tx_op source_db [] e_term a_term v_term (transaction_term tx_term) op_term datom
          in
          binding_row attrs binding)
        |> List.of_seq
      | _ -> invalid_arg "database source patterns expect 3, 4, or 5 terms"

  (* init_db may contain the same fact at more than one transaction.
     Only a pattern that includes tx can account for the whole index key. *)
  let pattern_rows_unique source_db terms =
    List.length terms >= 4
    && source_db.duplicate_datoms = []
    && List.for_all (fun term -> term <> QWildcard) terms
    && pattern_vars_unique terms

  let relation_of_pattern db source terms =
    match source with
    | Relation_source _ -> None
    | Db_source source_db ->
      let source_context = query_source_context db in
      let attrs = unique_vars terms in
      let lookup_vars = relation_lookup_vars source_db terms in
      let datoms =
        match terms with
        | [ e_term; a_term; v_term ] -> source_context.pattern_datoms source_db e_term a_term v_term None
        | [ e_term; a_term; v_term; tx_term ]
        | [ e_term; a_term; v_term; tx_term; _ ] ->
          source_context.pattern_datoms source_db e_term a_term v_term (Some tx_term)
        | _ -> invalid_arg "database source patterns expect 3, 4, or 5 terms"
      in
      let rows = relation_rows_of_pattern_datoms source_context source_db attrs terms datoms in
      let unique_rows = pattern_rows_unique source_db terms in
      Some { attrs; rows; lookup_vars; unique_rows }

  let reverse_comparison_predicate = function
    | GreaterThan -> LessThan
    | GreaterOrEqual -> LessOrEqual
    | LessThan -> GreaterThan
    | LessOrEqual -> GreaterOrEqual

  let range_predicate_for_var var predicate left_term right_term =
    match left_term, right_term with
    | QVar left_var, QValue threshold when left_var = var -> Some (predicate, threshold)
    | QValue threshold, QVar right_var when right_var = var ->
      Some (reverse_comparison_predicate predicate, threshold)
    | _ -> None

  let bound_pattern_term bindings = function
    | QVar name as term ->
      (match List.assoc_opt name bindings with
       | Some (Result_entity entity_id) -> QEntity entity_id
       | Some (Result_value value) -> QValue value
       | Some (Result_attr attr) -> QValue (Keyword attr)
       | Some (Result_db _ | Result_pull _) | None -> term)
    | term -> term

  let bound_attr_pattern_term bindings term =
    match bound_pattern_term bindings term with
    | QValue (Keyword attr | String attr | Symbol attr) -> QAttr attr
    | term -> term

  let relation_of_pattern_with_bindings db source bindings terms =
    (* Keep the original variable columns while constraining index probes.
       Varying values use AVET only; repeating a nonindexed attribute scan
       for every input value would be more expensive than scanning it once. *)
    let vars = unique_vars terms in
    let common_bindings = match bindings with
      | [] -> []
      | first :: rest -> List.filter (fun (var, value) ->
          List.mem var vars &&
          match value with
          | Result_db _ | Result_pull _ -> false
          | _ -> List.for_all (fun binding -> List.assoc_opt var binding = Some value) rest) first in
    let constrained = List.mapi (fun index term ->
      if index = 1 then bound_attr_pattern_term common_bindings term
      else bound_pattern_term common_bindings term) terms in
    let patterns = match source, constrained with
      | Db_source source_db, e :: a :: v :: tail ->
        let vary_attr = match a with QVar _ -> true | _ -> false in
        let vary_value = match a, v with
          | QAttr attr, QVar _ ->
            Schema_access.is_indexed source_db attr || Schema_access.is_unique source_db attr || is_ref_attr source_db attr
          | QVar _, QVar _ -> true
          | _ -> false in
        if not (vary_attr || vary_value) then [constrained] else
          List.map (fun binding ->
            let attr = if vary_attr then bound_attr_pattern_term binding a else a in
            let value = match attr with
              | QAttr attr when vary_value &&
                  (Schema_access.is_indexed source_db attr || Schema_access.is_unique source_db attr || is_ref_attr source_db attr) ->
                bound_pattern_term binding v
              | _ -> v in
            e :: attr :: value :: tail) bindings |> List.sort_uniq compare
      | _ -> [constrained] in
    let patterns = if List.mem terms patterns then [] else patterns in
    match source, patterns with
    | Relation_source _, _ | _, [] -> None
    | Db_source source_db, patterns ->
      let source_context = query_source_context db in
      let attrs = unique_vars terms in
      let seen = Hashtbl.create 16 in
      let multiple_patterns = match patterns with _ :: _ :: _ -> true | _ -> false in
      let rows = List.concat_map (fun pattern ->
        let datoms = match pattern with
          | [e; a; v] -> source_context.pattern_datoms source_db e a v None
          | [e; a; v; tx] | [e; a; v; tx; _] -> source_context.pattern_datoms source_db e a v (Some tx)
          | _ -> invalid_arg "database source patterns expect 3, 4, or 5 terms"
        in
        (* Aliases can make distinct probes overlap. Preserve the original
           datom multiplicity while including overlapping ranges only once. *)
        let counts = Hashtbl.create 16 in
        let datoms = if not multiple_patterns then datoms else Seq.filter (fun datom ->
          let count = 1 + Option.value (Hashtbl.find_opt counts datom) ~default:0 in
          Hashtbl.replace counts datom count;
          let previous = Option.value (Hashtbl.find_opt seen datom) ~default:0 in
          if count > previous then (Hashtbl.replace seen datom count; true) else false) datoms in
        relation_rows_of_pattern_datoms source_context source_db attrs terms datoms) patterns in
      Some {attrs; rows; lookup_vars = relation_lookup_vars source_db terms; unique_rows = false}

  let relation_of_source_relation_pattern db sources source_name terms =
    let attrs = unique_vars terms in
    let bindings = match_relation_source_pattern db sources source_name [] terms in
    let rows = List.filter_map (binding_row attrs) bindings in
    if List.length rows = List.length bindings then
      Some { attrs; rows; lookup_vars = []; unique_rows = false }
    else
      None

  (* DataScript uses one numeric join key for refs and integral numbers,
     even when a dynamic attribute gives us no lookup-ref context. *)
  let relation_join_key_value = function
    | Result_value (Ref entity_id) -> Result_entity entity_id
    | Result_value ((Int64 _ | Float _) as n) as result ->
      (match Query.numeric_key n with
       | Some entity_id -> Result_entity entity_id
       | None -> result)
    | Result_attr attr -> Result_value (Keyword attr)
    | result -> result

  (* Upstream binds *lookup-attrs* for the incoming pattern. Earlier
     entity positions must not turn a later ordinary value into a lookup. *)
  let relation_join_key_value_for_lookup db result =
    match result with
    | Result_value (List _ | Vector _ | Ref_to _) ->
      (match query_result_entity_id db result with
       | Some entity_id -> Result_entity entity_id
       | None -> relation_join_key_value result)
    | _ -> relation_join_key_value result

  let relation_attr_index attrs attr =
    let rec loop index = function
      | [] -> invalid_arg ("relation attr is missing: " ^ attr)
      | candidate :: _ when candidate = attr -> index
      | _ :: rest -> loop (index + 1) rest
    in
    loop 0 attrs

  let relation_key lookup_contexts indexes row =
    List.map
      (fun (attr, index) ->
        let value = row_value row index in
        match List.assoc_opt attr lookup_contexts with
        | Some db -> relation_join_key_value_for_lookup db value
        | None -> relation_join_key_value value)
      indexes

  let append_relation_rows right_only_indexes left_row right_row =
    Query_timeout.poll ();
    match right_only_indexes with
    | [] -> left_row
    | [ index ] ->
      let out = Array.make (Array.length left_row + 1) (row_value right_row index) in
      Array.blit left_row 0 out 0 (Array.length left_row);
      out
    | indexes ->
      Array.append left_row (Array.of_list (List.map (fun index -> row_value right_row index) indexes))

  let merge_lookup_vars left right =
    List.fold_left
      (fun vars ((var, _) as entry) ->
        if List.mem_assoc var vars then vars else entry :: vars)
      left right

  let hash_join left right =
    let common = List.filter (fun attr -> List.mem attr right.attrs) left.attrs in
    let right_only = List.filter (fun attr -> not (List.mem attr left.attrs)) right.attrs in
    let attrs = left.attrs @ right_only in
    let lookup_vars = merge_lookup_vars left.lookup_vars right.lookup_vars in
    if left.attrs = [] && left.rows = [ [| |] ] then
      { right with lookup_vars }
    else if right.attrs = [] && right.rows = [ [| |] ] then
      { left with lookup_vars }
    else if common = [] then
      { attrs
      ; rows =
          List.concat_map
            (fun left_row ->
              List.map
                (fun right_row ->
                  Query_timeout.poll ();
                  Array.append left_row right_row)
                right.rows)
            left.rows
      ; lookup_vars
      ; unique_rows = left.unique_rows && right.unique_rows
      }
    else
      let lookup_contexts = right.lookup_vars in
      let right_only_indexes = List.map (relation_attr_index right.attrs) right_only in
      let key_value attr value =
        match List.assoc_opt attr lookup_contexts with
        | Some db -> relation_join_key_value_for_lookup db value
        | None -> relation_join_key_value value
      in
      let entity_key row index =
        match row_value row index with
        | Result_entity entity_id -> Some entity_id
        | _ -> None
      in
      (* [unique_right_keys key_of] reports whether every right row has a
         distinct join key; combined with a unique left side the join output
         is provably unique, letting callers skip the dedup pass. *)
      let unique_right_keys key_of =
        let seen = Hashtbl.create (List.length right.rows) in
        List.for_all
          (fun row ->
            let key = key_of row in
            if Hashtbl.mem seen key then false else (Hashtbl.add seen key (); true))
          right.rows
      in
      let single_counts counts =
        Hashtbl.fold (fun _ count acc -> acc && count = 1) counts true
      in
      let rows, unique_rows =
        match right_only, common with
        | [], [ attr ] ->
          let left_index = relation_attr_index left.attrs attr in
          let right_index = relation_attr_index right.attrs attr in
          let collect_left counts key_of =
            List.rev
              (List.fold_left
                 (fun acc left_row ->
                   match Hashtbl.find_opt counts (key_of left_row) with
                   | None -> acc
                   | Some count ->
                     let rec loop acc n =
                       Query_timeout.poll ();
                       if n <= 0 then acc else loop (left_row :: acc) (n - 1)
                     in
                     loop acc count)
                 [] left.rows)
          in
          let all_left_entities =
            List.for_all (fun row -> Option.is_some (entity_key row left_index)) left.rows
          in
          if
            all_left_entities
            && List.for_all (fun row -> Option.is_some (entity_key row right_index)) right.rows
          then (
            let counts = Hashtbl.create (List.length right.rows) in
            List.iter
              (fun row ->
                let key = Option.get (entity_key row right_index) in
                let count = Option.value (Hashtbl.find_opt counts key) ~default:0 in
                Hashtbl.replace counts key (count + 1))
              right.rows;
            ( collect_left counts (fun left_row -> Option.get (entity_key left_row left_index))
            , left.unique_rows && single_counts counts ))
          else (
            let counts = Hashtbl.create (List.length right.rows) in
            List.iter
              (fun row ->
                let key = key_value attr (row_value row right_index) in
                let count = Option.value (Hashtbl.find_opt counts key) ~default:0 in
                Hashtbl.replace counts key (count + 1))
              right.rows;
            ( collect_left counts (fun left_row -> key_value attr (row_value left_row left_index))
            , left.unique_rows && single_counts counts ))
        | [], _ ->
          let right_common_indexes = List.map (fun attr -> attr, relation_attr_index right.attrs attr) common in
          let counts = Hashtbl.create (List.length right.rows) in
          List.iter
            (fun row ->
              let key = relation_key lookup_contexts right_common_indexes row in
              let count = Option.value (Hashtbl.find_opt counts key) ~default:0 in
              Hashtbl.replace counts key (count + 1))
            right.rows;
          let left_common_indexes = List.map (fun attr -> attr, relation_attr_index left.attrs attr) common in
          ( List.rev
              (List.fold_left
                 (fun acc left_row ->
                   match
                     Hashtbl.find_opt counts
                       (relation_key lookup_contexts left_common_indexes left_row)
                   with
                   | None -> acc
                   | Some count ->
                     let rec loop acc n =
                       Query_timeout.poll ();
                       if n <= 0 then acc else loop (left_row :: acc) (n - 1)
                     in
                     loop acc count)
                 [] left.rows)
          , left.unique_rows && single_counts counts )
        | _, [ attr ] ->
          let left_index = relation_attr_index left.attrs attr in
          let right_index = relation_attr_index right.attrs attr in
          let collect_right key_of grouped =
            List.rev
              (List.fold_left
                 (fun acc right_row ->
                   match Hashtbl.find_opt grouped (key_of right_row) with
                   | None -> acc
                   | Some left_rows ->
                     List.fold_left
                       (fun acc left_row ->
                         append_relation_rows right_only_indexes left_row right_row :: acc)
                       acc left_rows)
                 [] right.rows)
          in
          let grouped = Hashtbl.create (List.length left.rows) in
          let all_left_entities =
            List.fold_left
              (fun ok row ->
                match entity_key row left_index with
                | Some key ->
                  let rows = Option.value (Hashtbl.find_opt grouped key) ~default:[] in
                  Hashtbl.replace grouped key (row :: rows);
                  ok
                | None -> false)
              true left.rows
          in
          if
            all_left_entities
            && List.for_all (fun row -> Option.is_some (entity_key row right_index)) right.rows
          then
            ( collect_right (fun right_row -> Option.get (entity_key right_row right_index)) grouped
            , left.unique_rows
              && unique_right_keys (fun right_row -> Option.get (entity_key right_row right_index)) )
          else (
            let grouped = Hashtbl.create (List.length left.rows) in
            List.iter
              (fun row ->
                let key = key_value attr (row_value row left_index) in
                let rows = Option.value (Hashtbl.find_opt grouped key) ~default:[] in
                Hashtbl.replace grouped key (row :: rows))
              left.rows;
            ( collect_right (fun right_row -> key_value attr (row_value right_row right_index)) grouped
            , left.unique_rows
              && unique_right_keys (fun right_row -> key_value attr (row_value right_row right_index)) ))
        | _, _ ->
          let left_common_indexes = List.map (fun attr -> attr, relation_attr_index left.attrs attr) common in
          let right_common_indexes = List.map (fun attr -> attr, relation_attr_index right.attrs attr) common in
          let grouped = Hashtbl.create (List.length left.rows) in
          List.iter
            (fun row ->
              let key = relation_key lookup_contexts left_common_indexes row in
              let rows = Option.value (Hashtbl.find_opt grouped key) ~default:[] in
              Hashtbl.replace grouped key (row :: rows))
            left.rows;
          ( List.rev
              (List.fold_left
                 (fun acc right_row ->
                   match
                     Hashtbl.find_opt grouped
                       (relation_key lookup_contexts right_common_indexes right_row)
                   with
                   | None -> acc
                   | Some left_rows ->
                     List.fold_left
                       (fun acc left_row ->
                         append_relation_rows right_only_indexes left_row right_row :: acc)
                       acc left_rows)
                 [] right.rows)
          , left.unique_rows
            && unique_right_keys (fun right_row ->
              relation_key lookup_contexts right_common_indexes right_row) )
      in
      { attrs; rows; lookup_vars; unique_rows }

  let anti_join left right =
    let common = List.filter (fun attr -> List.mem attr right.attrs) left.attrs in
    match common with
    | [] -> None
    | [ attr ] ->
      let lookup_contexts = right.lookup_vars in
      let left_index = relation_attr_index left.attrs attr in
      let right_index = relation_attr_index right.attrs attr in
      let key_value attr value =
        match List.assoc_opt attr lookup_contexts with
        | Some db -> relation_join_key_value_for_lookup db value
        | None -> relation_join_key_value value
      in
      let excluded = Hashtbl.create (List.length right.rows) in
      List.iter
        (fun row -> Hashtbl.replace excluded (key_value attr (row_value row right_index)) ())
        right.rows;
      Some
        { left with
          rows =
            List.filter
              (fun row -> not (Hashtbl.mem excluded (key_value attr (row_value row left_index))))
              left.rows
        }
    | _ ->
      let lookup_contexts = right.lookup_vars in
      let left_common_indexes = List.map (fun attr -> attr, relation_attr_index left.attrs attr) common in
      let right_common_indexes = List.map (fun attr -> attr, relation_attr_index right.attrs attr) common in
      let excluded = Hashtbl.create (List.length right.rows) in
      List.iter
        (fun row -> Hashtbl.replace excluded (relation_key lookup_contexts right_common_indexes row) ())
        right.rows;
      Some
        { left with
          rows =
            List.filter
              (fun row -> not (Hashtbl.mem excluded (relation_key lookup_contexts left_common_indexes row)))
              left.rows
        }

  (* Fused pattern-eval + join for a single shared join variable: streams the
     pattern's datoms and probes the left-side bucket table directly, so the
     right relation is never materialized. Produces the same row multiset as
     [hash_join left (relation_of_pattern …)]. *)
  let stream_join_pattern db source left terms =
    match source, terms with
    | Db_source source_db, [ e_term; a_term; v_term ] ->
      let pattern_attrs = unique_vars terms in
      let common = List.filter (fun attr -> List.mem attr left.attrs) pattern_attrs in
      let pattern_lookup_vars = relation_lookup_vars source_db terms in
      let lookup_vars = merge_lookup_vars left.lookup_vars pattern_lookup_vars in
      (match common with
       | [ attr ] ->
         let source_context = query_source_context db in
         let right_only = List.filter (fun attr -> not (List.mem attr left.attrs)) pattern_attrs in
         let lookup_context = List.assoc_opt attr pattern_lookup_vars in
         let key_value value =
           match lookup_context with
           | Some ctx_db -> relation_join_key_value_for_lookup ctx_db value
           | None -> relation_join_key_value value
         in
         let left_index = relation_attr_index left.attrs attr in
         let right_index = relation_attr_index pattern_attrs attr in
         let right_only_indexes = List.map (relation_attr_index pattern_attrs) right_only in
         let append_one left_row v =
           let n = Array.length left_row in
           let out = Array.make (n + 1) v in
           Array.blit left_row 0 out 0 n;
           out
         in
         let probe_result =
           if
             source_db.duplicate_datoms = []
             && Option.is_none source_db.filter_pred
             && direct_pattern_terms terms
           then
             match e_term, a_term, v_term with
             | QVar e_var, QAttr a, QVar v_var
               when e_var <> v_var
                    && attr = v_var
                    && (not (query_evaluator_context.is_reverse_ref a))
                    && Schema.schema_attr_is_avet_accessible source_db.schema a
                    && is_ref_attr source_db a
                    && not (Db.avet_needs_filter source_db a (Ref 0))
                    && prefer_index_probes ~factor:4 (List.length left.rows) source_db.avet_index ->
               let rows_rev = ref [] in
               let unique_per_left = ref true in
               let bound_ref = ref { e = 0; a; v = Nil; tx = 0; added = true } in
               let avet_cmp left_d right_d =
                 let b = !bound_ref in
                 if right_d == b then (
                   let c = Util.compare_attr left_d.a right_d.a in
                   if c <> 0 then c else query_evaluator_context.compare_value left_d.v right_d.v)
                 else if left_d == b then (
                   let c = Util.compare_attr right_d.a left_d.a in
                   if c <> 0 then -c else -query_evaluator_context.compare_value right_d.v left_d.v)
                 else
                   Util.compare_datom Avet left_d right_d
               in
               List.iter
                 (fun left_row ->
                   Query_timeout.poll ();
                   match key_value (row_value left_row left_index) with
                   | Result_entity target_eid ->
                     let b = { e = 0; a; v = Ref target_eid; tx = 0; added = true } in
                     bound_ref := b;
                     let prev_e = ref (-1) in
                     Query_timeout.iter_range ~from_:b ~to_:b ~cmp:avet_cmp
                       (fun d ->
                         if d.e = !prev_e then unique_per_left := false
                         else prev_e := d.e;
                         rows_rev := append_one left_row (Result_entity d.e) :: !rows_rev)
                       source_db.avet_index
                   | _ -> ())
                 left.rows;
               Some
                 { attrs = left.attrs @ right_only
                 ; rows = List.rev !rows_rev
                 ; lookup_vars
                 ; unique_rows = left.unique_rows && !unique_per_left
                 }
             | QVar e_var, QAttr a, QVar v_var
               when e_var <> v_var
                    && attr = e_var
                    && (not (query_evaluator_context.is_reverse_ref a))
                    && prefer_index_probes ~factor:4 (List.length left.rows) source_db.eavt_index ->
               let rows_rev = ref [] in
               let unique_per_left = ref true in
               let ea_cmp left_d right_d =
                 let c = Int.compare left_d.e right_d.e in
                 if c <> 0 then c else Util.compare_attr left_d.a right_d.a
               in
               List.iter
                 (fun left_row ->
                   Query_timeout.poll ();
                   match key_value (row_value left_row left_index) with
                   | Result_entity eid ->
                     let b = { e = eid; a; v = Nil; tx = 0; added = true } in
                     let prev_v = ref None in
                     Query_timeout.iter_range ~from_:b ~to_:b ~cmp:ea_cmp
                       (fun d ->
                         (match !prev_v with
                          | Some pv when query_evaluator_context.compare_value pv d.v = 0 ->
                            unique_per_left := false
                          | _ -> prev_v := Some d.v);
                         rows_rev :=
                           append_one left_row (Query.result_of_ref (Query.result_of_datom_v d))
                           :: !rows_rev)
                       source_db.eavt_index
                   | _ -> ())
                 left.rows;
               Some
                 { attrs = left.attrs @ right_only
                 ; rows = List.rev !rows_rev
                 ; lookup_vars
                 ; unique_rows = left.unique_rows && !unique_per_left
                 }
             | _ -> None
           else None
         in
         (match probe_result with
         | Some relation -> Some relation
         | None ->
         (* Entity join keys (the common case) hash on plain ints; the
            generic normalized-key table is only populated if a non-entity
            left key shows up. *)
         let all_left_entity = ref true in
         let grouped_entities = Hashtbl.create (List.length left.rows) in
         let grouped = Hashtbl.create (List.length left.rows) in
         List.iter
           (fun left_row ->
             match key_value (row_value left_row left_index), !all_left_entity with
             | Result_entity entity_id, true ->
               (match Hashtbl.find_opt grouped_entities entity_id with
                | Some left_rows -> Hashtbl.replace grouped_entities entity_id (left_row :: left_rows)
                | None -> Hashtbl.add grouped_entities entity_id [ left_row ])
             | key, _ ->
               if !all_left_entity then (
                 all_left_entity := false;
                 Hashtbl.iter
                   (fun entity_id left_rows -> Hashtbl.add grouped (Result_entity entity_id) left_rows)
                   grouped_entities;
                 Hashtbl.reset grouped_entities);
               (match Hashtbl.find_opt grouped key with
                | Some left_rows -> Hashtbl.replace grouped key (left_row :: left_rows)
                | None -> Hashtbl.add grouped key [ left_row ]))
           left.rows;
         (* Right relations can far outsize the left side; pre-size the
            uniqueness table so it does not rehash per growth step. *)
         let right_size_hint = max 1024 (List.length left.rows) in
         let right_row_of_datom =
           if direct_pattern_terms terms then
             let direct = direct_pattern_row pattern_attrs terms in
             fun datom -> Some (direct datom)
           else
             fun datom ->
               (match source_context.match_data_pattern source_db [] e_term a_term v_term datom with
                | Some binding -> binding_row pattern_attrs binding
                | None -> None)
         in
         let rows = ref [] in
         let all_right_keys_unique = ref true in
         let track_unique = left.unique_rows in
         let emit_match right_row left_rows =
           List.iter
             (fun left_row ->
               rows := append_relation_rows right_only_indexes left_row right_row :: !rows)
             left_rows
         in
         if !all_left_entity then (
           (* Every left key is an entity id, so a non-entity right key can
              never match; it still counts toward right-key uniqueness. *)
           let seen_entities = Hashtbl.create right_size_hint in
           let seen_other = Hashtbl.create 16 in
           source_context.fold_pattern_datoms
             source_db
             e_term
             a_term
             v_term
             None
             ~init:()
             ~f:(fun () datom ->
             match right_row_of_datom datom with
             | Some right_row ->
               (match key_value (row_value right_row right_index) with
                | Result_entity entity_id ->
                  if track_unique then
                    if Hashtbl.mem seen_entities entity_id then
                      all_right_keys_unique := false
                    else
                      Hashtbl.add seen_entities entity_id ();
                  (match Hashtbl.find_opt grouped_entities entity_id with
                   | Some left_rows -> emit_match right_row left_rows
                   | None -> ())
                | key ->
                  if track_unique then
                    if Hashtbl.mem seen_other key then
                      all_right_keys_unique := false
                    else
                      Hashtbl.add seen_other key ())
             | None -> ()))
         else (
           let seen_keys = Hashtbl.create right_size_hint in
           source_context.fold_pattern_datoms
             source_db
             e_term
             a_term
             v_term
             None
             ~init:()
             ~f:(fun () datom ->
             match right_row_of_datom datom with
             | Some right_row ->
               let key = key_value (row_value right_row right_index) in
               if track_unique then
                 if Hashtbl.mem seen_keys key then
                   all_right_keys_unique := false
                 else
                   Hashtbl.add seen_keys key ();
               (match Hashtbl.find_opt grouped key with
                | Some left_rows -> emit_match right_row left_rows
                | None -> ())
             | None -> ()));
        Some
          { attrs = left.attrs @ right_only
          ; rows = List.rev !rows
          ; lookup_vars
          ; unique_rows = left.unique_rows && !all_right_keys_unique
          })
       | [ _; _ ] ->
         (* Dynamic-attr EAVT probe when both entity and attribute variables
            are already bound in [left], avoiding a full database scan. *)
         (match e_term, a_term, v_term with
          | QVar e_var, QVar a_var, (QVar _ | QWildcard)
            when source_db.duplicate_datoms = []
                 && Option.is_none source_db.filter_pred
                 && direct_pattern_terms terms
                 && e_var <> a_var
                 && List.mem e_var left.attrs
                 && List.mem a_var left.attrs ->
            let right_only =
              match v_term with
              | QVar v_var when not (List.mem v_var left.attrs) -> [ v_var ]
              | _ -> []
            in
            let v_is_new_var = right_only <> [] in
            if v_is_new_var || v_term = QWildcard then (
              let e_index = relation_attr_index left.attrs e_var in
              let a_index = relation_attr_index left.attrs a_var in
              (* The right pattern binds e_var as an entity in this source. *)
              let e_key_value = relation_join_key_value_for_lookup source_db in
              let append_one left_row v =
                let n = Array.length left_row in
                let out = Array.make (n + 1) v in
                Array.blit left_row 0 out 0 n;
                out
              in
              let ea_cmp left_d right_d =
                let c = Int.compare left_d.e right_d.e in
                if c <> 0 then c else Util.compare_attr left_d.a right_d.a
              in
              let rows_rev = ref [] in
              let unique_per_left = ref true in
              try
                List.iter
                  (fun left_row ->
                    Query_timeout.poll ();
                    match e_key_value (row_value left_row e_index), row_value left_row a_index with
                    | Result_entity eid, (Result_attr a | Result_value (Keyword a)) ->
                      if query_evaluator_context.is_reverse_ref a then raise Exit;
                      let b = { e = eid; a; v = Nil; tx = 0; added = true } in
                      let prev_v = ref None in
                      let matched = ref false in
                      Query_timeout.iter_range ~from_:b ~to_:b ~cmp:ea_cmp
                        (fun d ->
                          if v_is_new_var then (
                            (match !prev_v with
                             | Some pv when query_evaluator_context.compare_value pv d.v = 0 ->
                               unique_per_left := false
                             | _ -> prev_v := Some d.v);
                            rows_rev :=
                              append_one left_row (Query.result_of_ref (Query.result_of_datom_v d))
                              :: !rows_rev)
                          else (
                            if !matched then unique_per_left := false else matched := true;
                            rows_rev := left_row :: !rows_rev))
                        source_db.eavt_index
                    | _ -> ())
                  left.rows;
                Some
                  { attrs = left.attrs @ right_only
                  ; rows = List.rev !rows_rev
                  ; lookup_vars
                  ; unique_rows = left.unique_rows && !unique_per_left
                  }
              with Exit -> None)
            else None
          | _ -> None)
       | _ -> None)
    | _ -> None

  let value_of_relation_term db relation row term =
    let binding = row_binding relation.attrs row in
    match eval_query_term db binding term with
    | Some result -> Query_eval.value_of_query_result result
    | None -> None

  let relation_term_value_getter relation = function
    | QVar var ->
      (match List.find_index (( = ) var) relation.attrs with
       | Some index -> Some (fun row -> Query_eval.value_of_query_result (row_value row index))
       | None -> None)
    | QValue value -> Some (fun _ -> Some value)
    | QEntity entity_id -> Some (fun _ -> Query_eval.value_of_query_result (Result_entity entity_id))
    | QAttr attr -> Some (fun _ -> Query_eval.value_of_query_result (Result_attr attr))
    | QWildcard | QIdent _ | QLookupRef _ | QSource _ -> None

  let relation_term_result_getter relation = function
    | QVar var ->
      (match List.find_index (( = ) var) relation.attrs with
       | Some index -> Some (fun row -> Some (row_value row index))
       | None -> None)
    | QValue value -> Some (fun _ -> Some (Result_value value))
    | QEntity entity_id -> Some (fun _ -> Some (Result_entity entity_id))
    | QAttr attr -> Some (fun _ -> Some (Result_attr attr))
    | QWildcard | QIdent _ | QLookupRef _ | QSource _ -> None

  let relation_comparison_matches db relation row predicate left_term right_term =
    match
      ( value_of_relation_term db relation row left_term
      , value_of_relation_term db relation row right_term )
    with
    | Some left, Some right ->
      Built_ins.matches_comparison_predicate
        predicate
        (query_evaluator_context.compare_value left right)
    | _ -> false

  let filter_relation_comparison db relation predicate left_term right_term =
    match relation_term_value_getter relation left_term, relation_term_value_getter relation right_term with
    | Some left_value, Some right_value ->
      { relation with
        rows =
          List.filter
            (fun row ->
              match left_value row, right_value row with
              | Some left, Some right ->
                Built_ins.matches_comparison_predicate
                  predicate
                  (query_evaluator_context.compare_value left right)
              | _ -> false)
            relation.rows
      }
    | _ ->
      { relation with
        rows =
          List.filter
            (fun row -> relation_comparison_matches db relation row predicate left_term right_term)
            relation.rows
      }

  let filter_relation_equality db relation predicate terms =
    let term_values =
      terms
      |> List.fold_left
           (fun acc term ->
             match acc with
             | None -> None
             | Some getters ->
               Option.map (fun getter -> getter :: getters) (relation_term_value_getter relation term))
           (Some [])
      |> Option.map List.rev
    in
    let row_matches values =
      let equal = Built_ins.all_values_equal values in
      match predicate with
      | EqualValues -> equal
      | NotEqualValues -> not equal
    in
    let collect_values row =
      match term_values with
      | Some term_values ->
        term_values
        |> List.fold_left
             (fun acc term_value ->
               match acc with
               | None -> None
               | Some values -> Option.map (fun value -> value :: values) (term_value row))
             (Some [])
        |> Option.map List.rev
      | None ->
        let binding = row_binding relation.attrs row in
        Query_eval.collect_query_values query_evaluator_context db binding terms
    in
    let rows =
      relation.rows
      |> List.filter (fun row ->
        match collect_values row with
        | Some values -> row_matches values
        | None -> false)
    in
    { relation with rows }

  let append_relation_value row value =
    let out = Array.make (Array.length row + 1) value in
    Array.blit row 0 out 0 (Array.length row);
    out

  let bind_relation_output_at db output_var output_index result row =
    match output_index with
    | Some index ->
      let existing = row_value row index in
      Option.map (fun _ -> row) (bind_var db output_var result [ output_var, existing ])
    | None -> Some (append_relation_value row result)

  let apply_relation_unary_result db relation term output_var f =
    match relation_term_result_getter relation term with
    | None -> None
    | Some term_result ->
      let output_index = List.find_index (( = ) output_var) relation.attrs in
      let attrs =
        match output_index with
        | Some _ -> relation.attrs
        | None -> relation.attrs @ [ output_var ]
      in
      let rows =
        relation.rows
        |> List.filter_map (fun row ->
          match Option.bind (term_result row) f with
          | None -> None
          | Some result -> bind_relation_output_at db output_var output_index result row)
      in
      Some { relation with attrs; rows; unique_rows = relation.unique_rows }

  let name_result = function
    | Result_value (Keyword keyword) ->
      let _, name = query_evaluator_context.split_keyword keyword in
      Some (Result_value (String name))
    | Result_attr attr ->
      let _, name = query_evaluator_context.split_keyword attr in
      Some (Result_value (String name))
    | Result_value (String value) -> Some (Result_value (String value))
    | Result_value _ | Result_entity _ | Result_db _ | Result_pull _ -> None

  let namespace_result = function
    | Result_value (Keyword keyword) ->
      let namespace, _ = query_evaluator_context.split_keyword keyword in
      if namespace = "" then None else Some (Result_value (String namespace))
    | Result_attr attr ->
      let namespace, _ = query_evaluator_context.split_keyword attr in
      if namespace = "" then None else Some (Result_value (String namespace))
    | Result_value _ | Result_entity _ | Result_db _ | Result_pull _ -> None

  let keyword_from_name_result = function
    | Result_value (String value) -> Some (Result_value (Keyword value))
    | Result_value (Keyword keyword) | Result_attr keyword -> Some (Result_value (Keyword keyword))
    | Result_value _ | Result_entity _ | Result_db _ | Result_pull _ -> None

  let apply_relation_name_value db relation term output_var =
    apply_relation_unary_result db relation term output_var name_result

  let apply_relation_namespace_value db relation term output_var =
    apply_relation_unary_result db relation term output_var namespace_result

  let apply_relation_keyword_from_name db relation term output_var =
    apply_relation_unary_result db relation term output_var keyword_from_name_result

  let apply_relation_keyword_from_namespace_name db relation namespace_term name_term output_var =
    match
      ( relation_term_value_getter relation namespace_term
      , relation_term_value_getter relation name_term )
    with
    | Some namespace_value, Some name_value ->
      let output_index = List.find_index (( = ) output_var) relation.attrs in
      let attrs =
        match output_index with
        | Some _ -> relation.attrs
        | None -> relation.attrs @ [ output_var ]
      in
      let rows =
        relation.rows
        |> List.filter_map (fun row ->
          match namespace_value row, name_value row with
          | Some (String namespace), Some (String name) ->
            bind_relation_output_at
              db
              output_var
              output_index
              (Result_value (Keyword (namespace ^ "/" ^ name)))
              row
          | _ -> None)
      in
      Some { relation with attrs; rows; unique_rows = relation.unique_rows }
    | _ -> None

  let apply_relation_arithmetic db relation op terms output_var =
    let term_values =
      terms
      |> List.fold_left
           (fun acc term ->
             match acc with
             | None -> None
             | Some getters ->
               Option.map (fun getter -> getter :: getters) (relation_term_value_getter relation term))
           (Some [])
      |> Option.map List.rev
    in
    match term_values with
    | None -> None
    | Some term_values ->
      let output_index = List.find_index (( = ) output_var) relation.attrs in
      let attrs =
        match output_index with
        | Some _ -> relation.attrs
        | None -> relation.attrs @ [ output_var ]
      in
      let bind_output value row =
        bind_relation_output_at db output_var output_index (Result_value value) row
      in
      let rec collect_values acc row = function
        | [] -> Some (List.rev acc)
        | term_value :: rest ->
          (match term_value row with
           | None -> None
           | Some value -> collect_values (value :: acc) row rest)
      in
      let rows =
        relation.rows
        |> List.filter_map (fun row ->
          let result =
            match term_values with
            | [ left; right ] ->
              (match left row, right row with
               | Some left, Some right -> Built_ins.eval_arithmetic op [ left; right ]
               | _ -> None)
            | _ ->
              (match collect_values [] row term_values with
               | None -> None
               | Some values -> Built_ins.eval_arithmetic op values)
          in
          match result with
          | None -> None
          | Some value -> bind_output value row)
      in
      Some { relation with attrs; rows; unique_rows = relation.unique_rows }

  let relation_of_pattern_with_comparison db source terms predicate left_term right_term =
    match source, terms with
    | Db_source source_db, [ QVar e_var; QAttr attr; QVar value_var ]
      when e_var <> value_var
           && source_db.duplicate_datoms = []
           && Option.is_none source_db.filter_pred
           && (not (query_evaluator_context.is_reverse_ref attr))
           && Schema.schema_attr_is_avet_accessible source_db.schema attr ->
      let* range_predicate, threshold =
        range_predicate_for_var value_var predicate left_term right_term
      in
      let attrs = [ e_var; value_var ] in
      let lookup_vars = relation_lookup_vars source_db terms in
      let rows_rev = ref [] in
      let cmp_val = query_evaluator_context.compare_value in
      (* AVET ties can interleave different query values across transactions,
         e.g. Int64 7, Float 7., Int64 7. Leave such ties to typed row dedup. *)
      let unique_rows = ref true in
      let previous = ref None in
      let emit_datom d =
        match !previous with
        | Some prev when prev.e = d.e && prev.v = d.v -> ()
        | prev ->
          (match prev with
           | Some prev when prev.e = d.e && cmp_val prev.v d.v = 0 -> unique_rows := false
           | _ -> ());
          previous := Some d;
          let v_res = Query.result_of_ref (Query.result_of_datom_v d) in
          rows_rev := [| Result_entity d.e; v_res |] :: !rows_rev
      in
      (match range_predicate with
       | GreaterThan | GreaterOrEqual ->
         let lo = { e = 0; a = attr; v = threshold; tx = 0; added = true } in
         let hi = { e = max_int; a = attr; v = Nil; tx = max_int; added = true } in
         let cmp left_d right_d =
           if right_d == lo then (
             let c = Util.compare_attr left_d.a right_d.a in
             if c <> 0 then c else cmp_val left_d.v right_d.v)
           else if left_d == lo then (
             let c = Util.compare_attr right_d.a left_d.a in
             if c <> 0 then -c else -cmp_val right_d.v left_d.v)
           else if right_d == hi then
             Util.compare_attr left_d.a right_d.a
           else if left_d == hi then
             -Util.compare_attr right_d.a left_d.a
           else
             Util.compare_datom Avet left_d right_d
         in
         let strict = range_predicate = GreaterThan in
         Query_timeout.iter_range ~from_:lo ~to_:hi ~cmp
           (fun d ->
             if (not strict) || cmp_val d.v threshold > 0 then emit_datom d)
           source_db.avet_index
       | LessThan | LessOrEqual ->
         let lo = { e = 0; a = attr; v = Nil; tx = 0; added = true } in
         let hi = { e = max_int; a = attr; v = threshold; tx = max_int; added = true } in
         let cmp left_d right_d =
           if right_d == lo then
             Util.compare_attr left_d.a right_d.a
           else if left_d == lo then
             -Util.compare_attr right_d.a left_d.a
           else if right_d == hi then (
             let c = Util.compare_attr left_d.a right_d.a in
             if c <> 0 then c else cmp_val left_d.v right_d.v)
           else if left_d == hi then (
             let c = Util.compare_attr right_d.a left_d.a in
             if c <> 0 then -c else -cmp_val right_d.v left_d.v)
           else
             Util.compare_datom Avet left_d right_d
         in
         let strict = range_predicate = LessThan in
         Query_timeout.iter_range ~from_:lo ~to_:hi ~cmp
           (fun d ->
             if (not strict) || cmp_val d.v threshold < 0 then emit_datom d)
           source_db.avet_index);
      Some { attrs; rows = List.rev !rows_rev; lookup_vars; unique_rows = !unique_rows }
    | Db_source source_db, ([ _; QAttr _; QVar value_var ] | [ _; QAttr _; QVar value_var; _ ] | [ _; QAttr _; QVar value_var; _; _ ]) ->
      let* range_predicate, threshold =
        range_predicate_for_var value_var predicate left_term right_term
      in
      let source_context = query_source_context db in
      let* datoms = source_context.pattern_comparison_datoms source_db terms range_predicate threshold in
      let datoms =
        datoms
        |> Seq.filter (fun datom ->
          Built_ins.matches_comparison_predicate
            range_predicate
            (query_evaluator_context.compare_value datom.v threshold))
      in
      let attrs = unique_vars terms in
      let lookup_vars = relation_lookup_vars source_db terms in
      let rows = relation_rows_of_pattern_datoms source_context source_db attrs terms datoms in
      let unique_rows = pattern_rows_unique source_db terms in
      Some { attrs; rows; lookup_vars; unique_rows }
    | _ -> None

  exception Multiple_star_values

  let build_same_entity_relation db source clauses =
    let validate_not_order clauses =
      let rec loop bound_vars = function
        | [] -> ()
        | Not not_clauses :: rest ->
          let outer_binding_vars = bound_vars |> List.map (fun var -> var, Result_entity 0) in
          Query.ensure_not_has_outer_binding
            ~value_to_string:edn_string_of_value
            outer_binding_vars
            not_clauses;
          loop bound_vars rest
        | clause :: rest ->
          let clause_vars = Query.vars_of_clause clause in
          let bound_vars =
            List.fold_left
              (fun vars var -> if List.mem var vars then vars else var :: vars)
              bound_vars
              clause_vars
          in
          loop bound_vars rest
      in
      loop [] clauses
    in
    let has_not = List.exists (function Not _ -> true | _ -> false) clauses in
    if has_not then
      validate_not_order clauses;
    let* patterns, excluded_patterns, relation_comparisons =
      if has_not then
        let clause_pattern = function
          | Pattern (QVar e_var, QAttr attr, value_term) -> Some (`Positive (e_var, attr, value_term))
          | Not [ Pattern (QVar e_var, QAttr attr, value_term) ] -> Some (`Excluded (e_var, attr, value_term))
          | _ -> None
        in
        clauses
        |> List.fold_left
             (fun acc clause ->
               match acc, clause_pattern clause with
             | Some (patterns, excluded), Some (`Positive pattern) -> Some (pattern :: patterns, excluded)
             | Some (patterns, excluded), Some (`Excluded pattern) -> Some (patterns, pattern :: excluded)
             | _ -> None)
             (Some ([], []))
        |> Option.map (fun (patterns, excluded) -> List.rev patterns, List.rev excluded, [])
      else
        clauses
        |> List.fold_left
             (fun acc clause ->
               match acc, clause with
               | Some (patterns, comparisons), Pattern (QVar e_var, QAttr attr, value_term) ->
                 Some ((e_var, attr, value_term) :: patterns, comparisons)
               | Some (patterns, comparisons), ComparisonPredicate (predicate, left_term, right_term) ->
                 Some (patterns, ComparisonPredicate (predicate, left_term, right_term) :: comparisons)
               | _ -> None)
             (Some ([], []))
        |> Option.map (fun (patterns, comparisons) -> List.rev patterns, [], List.rev comparisons)
    in
    match source, patterns with
    | Db_source source_db, (e_var, _, _) :: _ ->
      if
        not
          (List.for_all (fun (candidate, _, _) -> candidate = e_var) patterns
           && List.for_all (fun (candidate, _, _) -> candidate = e_var) excluded_patterns)
      then
        None
      else
        let* value_var_patterns, constant_patterns, required_patterns =
          patterns
          |> List.fold_left
               (fun acc (_, attr, value_term) ->
                 match acc, value_term with
                 | Some (value_vars, constants, required), QVar value_var when value_var <> e_var ->
                   Some ((value_var, attr) :: value_vars, constants, required)
                 | Some (value_vars, constants, required), QValue value ->
                   Some (value_vars, (attr, value) :: constants, required)
                 | Some (value_vars, constants, required), QWildcard ->
                   Some (value_vars, constants, attr :: required)
                 | None, _
                 | Some _, (QVar _ | QEntity _ | QAttr _ | QIdent _ | QLookupRef _ | QSource _) ->
                   None)
               (Some ([], [], []))
        in
        let duplicate_value_var =
          let seen = Hashtbl.create (List.length value_var_patterns) in
          List.exists
            (fun (value_var, _) ->
              if Hashtbl.mem seen value_var then true
              else (
                Hashtbl.add seen value_var ();
                false ))
            value_var_patterns
        in
        if
          duplicate_value_var
          || (relation_comparisons <> [] && constant_patterns = [])
          || (constant_patterns = []
              && value_var_patterns = []
              && required_patterns = []
              && excluded_patterns = [])
        then
          None
        else
          let source_context = query_source_context db in
          let direct_attr attr =
            not (query_evaluator_context.is_reverse_ref attr)
          in
          let datoms_matching attr value =
            let datoms = source_context.pattern_datoms source_db (QVar e_var) (QAttr attr) (QValue value) None in
            if direct_attr attr then
              List.of_seq datoms
            else
              datoms
              |> Seq.filter (fun datom ->
                Option.is_some
                  (source_context.match_data_pattern source_db [] (QVar e_var) (QAttr attr) (QValue value) datom))
              |> List.of_seq
          in
          let constant_datoms =
            constant_patterns
            |> List.map (fun (attr, value) -> attr, value, lazy (datoms_matching attr value))
          in
          let attrs =
            patterns
            |> List.concat_map (fun (e_var, attr, value_term) -> [ QVar e_var; QAttr attr; value_term ])
            |> unique_vars
          in
          (* Projected joins need the same lookup contexts as individual
             patterns, including every reference-valued column. *)
          let lookup_vars =
            (e_var, source_db)
            :: List.concat_map
                 (fun (var, attr) ->
                   relation_lookup_vars source_db [ QWildcard; QAttr attr; QVar var ])
                 value_var_patterns
          in
          let plain_avet_scalar attr value =
            direct_attr attr
            && (not (is_ref_attr source_db attr))
            && (not (Schema.schema_attr_is_tuple (Schema.schema_attr_by_name source_db.schema attr)))
            &&
            match value with
            | String _ | Int64 _ | Float _ | Bool _ | Uuid _ | Instant _ | Regex _ -> true
            | Keyword kw -> Option.is_none (source_context.match_context.ident_entity_id kw)
            | _ -> false
          in
          let attr_is_card_one attr =
            match Schema.schema_attr_by_name source_db.schema attr with
            | Some { cardinality = Many; _ } -> false
            | _ -> true
          in
          let direct_star_result =
            match
              source_db.duplicate_datoms = [] && Option.is_none source_db.filter_pred,
              constant_patterns,
              required_patterns
            with
            | true, [ (driver_attr, driver_val) ], []
              when Schema.schema_attr_is_avet_accessible source_db.schema driver_attr
                   && plain_avet_scalar driver_attr driver_val
                   && not (Db.avet_needs_filter source_db driver_attr driver_val)
                   && List.for_all
                        (fun (_, attr) -> direct_attr attr && attr_is_card_one attr)
                        value_var_patterns
                   && List.for_all
                        (function
                          | ex_e, ex_attr, QValue ex_val ->
                            ex_e = e_var && plain_avet_scalar ex_attr ex_val
                          | _ -> false)
                        excluded_patterns ->
              let ex_arr =
                Array.of_list
                  (List.map
                     (function
                       | _, ex_attr, QValue ex_val -> ex_attr, ex_val
                       | _ -> assert false)
                     excluded_patterns)
              in
              let val_specs =
                Array.of_list
                  (List.map
                     (fun col ->
                       if col = e_var then `Entity
                       else `Attr (List.assoc col value_var_patterns))
                     attrs)
              in
              let n_cols = Array.length val_specs in
              let n_ex = Array.length ex_arr in
              let cmp_val = query_evaluator_context.compare_value in
              let ea_cmp left_d right_d =
                let c = Int.compare left_d.e right_d.e in
                if c <> 0 then c else Util.compare_attr left_d.a right_d.a
              in
              let eavt_has_value entity_id attr target_val =
                let found = ref false in
                let b = { e = entity_id; a = attr; v = Nil; tx = 0; added = true } in
                Query_timeout.iter_range ~from_:b ~to_:b ~cmp:ea_cmp
                  (fun d ->
                    if (not !found) && cmp_val d.v target_val = 0 then found := true)
                  source_db.eavt_index;
                !found
              in
              let eavt_one_val entity_id attr =
                let found = ref None in
                let b = { e = entity_id; a = attr; v = Nil; tx = 0; added = true } in
                Query_timeout.iter_range ~from_:b ~to_:b ~cmp:ea_cmp
                  (fun d ->
                    if d.a = attr then (
                      if Option.is_some !found then raise Multiple_star_values;
                      found := Some d))
                  source_db.eavt_index;
                !found
              in
              (* Inline single-variable range comparisons before allocating rows. *)
              let col_preds = Array.make n_cols [] in
              let remaining_comps =
                List.filter
                  (function
                    | ComparisonPredicate (p, l, r) ->
                      let attached = ref false in
                      for i = 0 to n_cols - 1 do
                        if not !attached then
                          match val_specs.(i) with
                          | `Attr _ ->
                            let col_var = List.nth attrs i in
                            (match range_predicate_for_var col_var p l r with
                             | Some (rp, thresh) ->
                               col_preds.(i) <- (rp, thresh) :: col_preds.(i);
                               attached := true
                             | None -> ())
                          | `Entity -> ()
                      done;
                      not !attached
                    | _ -> true)
                  relation_comparisons
              in
              let col_vals = Array.make n_cols (Result_entity 0) in
              let rows_rev = ref [] in
              let prev_e = ref (-1) in
              let driver_unique = ref true in
              let driver_bound = { e = 0; a = driver_attr; v = driver_val; tx = 0; added = true } in
              let driver_cmp left_d right_d =
                if right_d == driver_bound then (
                  let c = Util.compare_attr left_d.a right_d.a in
                  if c <> 0 then c else cmp_val left_d.v right_d.v)
                else if left_d == driver_bound then (
                  let c = Util.compare_attr right_d.a left_d.a in
                  if c <> 0 then -c else -cmp_val right_d.v left_d.v)
                else
                  Util.compare_datom Avet left_d right_d
              in
              let a_cmp left_d right_d = Util.compare_attr left_d.a right_d.a in
              let driver_eids = ref [] in
              let driver_count = ref 0 in
              let iter_driver f =
                Query_timeout.iter_range ~from_:driver_bound ~to_:driver_bound ~cmp:driver_cmp
                  (fun d ->
                    if d.a = driver_attr && Db.values_compare_equal cmp_val d.v driver_val then f d)
                  source_db.avet_index
              in
              iter_driver
                (fun d ->
                  let eid = d.e in
                  if eid = !prev_e then driver_unique := false
                  else (
                    prev_e := eid;
                    incr driver_count;
                    driver_eids := eid :: !driver_eids));
              let use_aevt_scan =
                !driver_count >= 256
                && !driver_unique
                && can_use_dense_ids source_db !driver_eids
              in
              let preds_ok col_idx v =
                match col_preds.(col_idx) with
                | [] -> true
                | [ (rp, thresh) ] ->
                  Built_ins.matches_comparison_predicate rp (cmp_val v thresh)
                | preds ->
                  List.for_all
                    (fun (rp, thresh) ->
                      Built_ins.matches_comparison_predicate rp (cmp_val v thresh))
                    preds
              in
              if use_aevt_scan then (
                let max_e = source_db.max_datom_e in
                let allowed = Bytes.make (max_e + 1) '\000' in
                List.iter
                  (fun eid ->
                    if eid >= 0 && eid <= max_e then Bytes.unsafe_set allowed eid '\001')
                  !driver_eids;
                for i = 0 to n_ex - 1 do
                  let ex_attr, ex_val = ex_arr.(i) in
                  let b = { e = 0; a = ex_attr; v = Nil; tx = 0; added = true } in
                  Query_timeout.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                    (fun d ->
                      let eid = d.e in
                      if eid >= 0 && eid <= max_e
                         && Bytes.unsafe_get allowed eid = '\001'
                         && cmp_val d.v ex_val = 0
                      then
                        Bytes.unsafe_set allowed eid '\000')
                    source_db.aevt_index
                done;
                let single_val_col =
                  match val_specs with
                  | [| `Entity; `Attr v_attr |] -> Some (1, v_attr, true)
                  | [| `Attr v_attr; `Entity |] -> Some (0, v_attr, false)
                  | _ -> None
                in
                match single_val_col with
                | Some (val_col, v_attr, entity_first) ->
                  let b = { e = 0; a = v_attr; v = Nil; tx = 0; added = true } in
                  let last_e = ref (-1) in
                  Query_timeout.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                    (fun d ->
                      let eid = d.e in
                      if eid >= 0 && eid <= max_e
                         && Bytes.unsafe_get allowed eid = '\001'
                         && d.a = v_attr
                      then (
                        if eid = !last_e then raise Multiple_star_values;
                        last_e := eid;
                        if preds_ok val_col d.v then (
                          let v_res = Query.result_of_ref (Query.result_of_datom_v d) in
                          let row =
                            if entity_first then [| Result_entity eid; v_res |]
                            else [| v_res; Result_entity eid |]
                          in
                          rows_rev := row :: !rows_rev)))
                    source_db.aevt_index
                | None ->
                  let tables =
                    Array.init n_cols (fun j ->
                      match val_specs.(j) with
                      | `Entity -> None
                      | `Attr v_attr ->
                        let tbl = Array.make (max_e + 1) None in
                        let last_e = ref (-1) in
                        let b = { e = 0; a = v_attr; v = Nil; tx = 0; added = true } in
                        Query_timeout.iter_range ~from_:b ~to_:b ~cmp:a_cmp
                          (fun d ->
                            let eid = d.e in
                            if eid >= 0 && eid <= max_e
                               && Bytes.unsafe_get allowed eid = '\001'
                               && d.a = v_attr
                            then (
                              if eid = !last_e then raise Multiple_star_values;
                              last_e := eid;
                              if preds_ok j d.v then
                                Array.unsafe_set tbl eid
                                  (Some (Query.result_of_ref (Query.result_of_datom_v d)))))
                          source_db.aevt_index;
                        Some tbl)
                  in
                  List.iter
                    (fun eid ->
                      if eid >= 0 && eid <= max_e && Bytes.unsafe_get allowed eid = '\001' then (
                        let ok = ref true in
                        let j = ref 0 in
                        while !j < n_cols && !ok do
                          (match tables.(!j) with
                           | None -> col_vals.(!j) <- Result_entity eid
                           | Some tbl ->
                             (match Array.unsafe_get tbl eid with
                              | Some v -> col_vals.(!j) <- v
                              | None -> ok := false));
                          incr j
                        done;
                        if !ok then rows_rev := Array.copy col_vals :: !rows_rev))
                    (List.rev !driver_eids))
              else
                iter_driver
                  (fun d ->
                    let eid = d.e in
                    let excluded = ref false in
                    let i = ref 0 in
                    while !i < n_ex && not !excluded do
                      let ex_attr, ex_val = ex_arr.(!i) in
                      if eavt_has_value eid ex_attr ex_val then excluded := true;
                      incr i
                    done;
                    if not !excluded then (
                      let ok = ref true in
                      let j = ref 0 in
                      while !j < n_cols && !ok do
                        (match val_specs.(!j) with
                         | `Entity -> col_vals.(!j) <- Result_entity eid
                         | `Attr attr ->
                           (match eavt_one_val eid attr with
                            | None -> ok := false
                            | Some vd ->
                              if preds_ok !j vd.v then
                                col_vals.(!j) <- Query.result_of_ref (Query.result_of_datom_v vd)
                              else
                                ok := false));
                        incr j
                      done;
                      if !ok then rows_rev := Array.copy col_vals :: !rows_rev));
              let rel =
                { attrs
                ; rows = List.rev !rows_rev
                ; lookup_vars
                ; unique_rows = !driver_unique
                }
              in
              let rel =
                List.fold_left
                  (fun acc -> function
                    | ComparisonPredicate (predicate, left_term, right_term) ->
                      filter_relation_comparison db acc predicate left_term right_term
                    | _ -> acc)
                  rel
                  remaining_comps
              in
              Some rel
            | _ -> None
          in
          (match direct_star_result with
          | Some rel -> Some rel
          | None when source_db.max_datom_e > 50_000 -> None
          | None ->
          if List.exists (fun (_, _, datoms) -> Lazy.force datoms = []) constant_datoms then
            Some { attrs; rows = []; lookup_vars; unique_rows = true }
          else
          let constant_sets =
            let set_from_datoms datoms =
              let entities = Bytes.make (source_db.max_datom_e + 1) '\000' in
              List.iter
                (fun datom ->
                  if datom.e >= 0 && datom.e < Bytes.length entities then
                    Bytes.set entities datom.e '\001')
                datoms;
              entities
            in
            constant_datoms
            |> List.map (fun (_, _, datoms) -> set_from_datoms (Lazy.force datoms))
          in
          let candidate_entities () =
            match constant_datoms with
            | [] ->
              (match value_var_patterns, required_patterns with
               | (_, attr) :: _, _ | [], attr :: _ ->
                 source_context.pattern_datoms source_db (QVar e_var) (QAttr attr) QWildcard None
                 |> Seq.map (fun datom -> datom.e)
                 |> List.of_seq
               | [], [] -> [])
            | datoms_by_constant ->
              datoms_by_constant
              |> List.sort (fun (_, _, left) (_, _, right) ->
                compare (List.length (Lazy.force left)) (List.length (Lazy.force right)))
              |> function
                | (_, _, datoms) :: _ -> List.map (fun datom -> datom.e) (Lazy.force datoms)
                | [] -> []
          in
          let has_pattern entity_id attr value_term =
            let datoms = source_context.pattern_datoms source_db (QEntity entity_id) (QAttr attr) value_term None in
            if direct_attr attr then
              Option.is_some (Seq.uncons datoms)
            else
              datoms
              |> Seq.exists (fun datom ->
                Option.is_some
                  (source_context.match_data_pattern source_db [] (QEntity entity_id) (QAttr attr) value_term datom))
          in
          let excluded_sets =
            excluded_patterns
            |> List.map (fun (_, attr, value_term) ->
              let entities = Bytes.make (source_db.max_datom_e + 1) '\000' in
              let datoms = source_context.pattern_datoms source_db (QVar e_var) (QAttr attr) value_term None in
              let mark datom =
                if datom.e >= 0 && datom.e < Bytes.length entities then
                  Bytes.set entities datom.e '\001'
              in
              if direct_attr attr then
                datoms |> Seq.iter mark
              else
                datoms
                |> Seq.iter (fun datom ->
                  if
                    Option.is_some
                      (source_context.match_data_pattern source_db [] (QVar e_var) (QAttr attr) value_term datom)
                  then
                    mark datom);
              entities)
          in
          (* candidate_entities, when there are no constants or value vars,
             walks the first required attr's datoms — entities drawn from that
             walk provably satisfy the attr, so skip re-probing it *)
          let unprobed_required =
            match constant_datoms, value_var_patterns, required_patterns with
            | [], [], _ :: rest -> rest
            | _ -> required_patterns
          in
          let matches_required =
            match unprobed_required with
            | [] -> fun _ -> true
            | [ attr ] -> fun entity_id -> has_pattern entity_id attr QWildcard
            | patterns ->
              fun entity_id ->
                patterns |> List.for_all (fun attr -> has_pattern entity_id attr QWildcard)
          in
          let constant_matches entity_id =
            constant_sets
            |> List.for_all (fun entities ->
              entity_id >= 0
              && entity_id < Bytes.length entities
              && Bytes.get entities entity_id = '\001')
          in
          let matches_constants =
            match constant_sets with
            | [] -> fun _ -> true
            | [ entities ] ->
              fun entity_id ->
                entity_id >= 0
                && entity_id < Bytes.length entities
                && Bytes.get entities entity_id = '\001'
            | [ left; right ] ->
              fun entity_id ->
                entity_id >= 0
                && entity_id < Bytes.length left
                && Bytes.get left entity_id = '\001'
                && entity_id < Bytes.length right
                && Bytes.get right entity_id = '\001'
            | _ -> constant_matches
          in
          let matches_excluded =
            match excluded_sets with
            | [] -> fun _ -> false
            | [ entities ] ->
              fun entity_id ->
                entity_id >= 0
                && entity_id < Bytes.length entities
                && Bytes.get entities entity_id = '\001'
            | sets ->
              fun entity_id ->
                sets
                |> List.exists (fun entities ->
                  entity_id >= 0
                  && entity_id < Bytes.length entities
                  && Bytes.get entities entity_id = '\001')
          in
          let entity_allowed =
            match excluded_sets with
            | [] -> fun entity_id -> matches_constants entity_id && matches_required entity_id
            | _ ->
              fun entity_id ->
                matches_constants entity_id && matches_required entity_id && not (matches_excluded entity_id)
          in
          let value_results entity_id attr =
            let datoms = source_context.pattern_datoms source_db (QEntity entity_id) (QAttr attr) QWildcard None in
            if direct_attr attr then
              datoms |> Seq.map (fun datom -> result_of_pattern_position datom 2) |> List.of_seq
            else
              datoms
              |> Seq.filter_map (fun datom ->
                let* _ =
                  source_context.match_data_pattern source_db [] (QEntity entity_id) (QAttr attr) QWildcard datom
                in
                Some (result_of_pattern_position datom 2))
              |> List.of_seq
          in
          let single_value_result entity_id attr =
            let datoms = source_context.pattern_datoms source_db (QEntity entity_id) (QAttr attr) QWildcard None in
            if direct_attr attr then
              Option.map (fun (datom, _) -> result_of_pattern_position datom 2) (Seq.uncons datoms)
            else
              datoms
              |> Seq.find_map (fun datom ->
                let* _ =
                  source_context.match_data_pattern source_db [] (QEntity entity_id) (QAttr attr) QWildcard datom
                in
                Some (result_of_pattern_position datom 2))
          in
          let extend_bindings bindings (value_var, attr) =
            bindings
            |> List.concat_map (fun binding ->
              let entity_id =
                match List.assoc e_var binding with
                | Result_entity entity_id -> entity_id
                | _ -> -1
              in
              let values = value_results entity_id attr in
              values
              |> List.filter_map (fun value ->
                match List.assoc_opt value_var binding with
                | Some existing when existing = value -> Some binding
                | Some _ -> None
                | None -> Some ((value_var, value) :: binding)))
          in
          let rows_from_cardinality_one_candidates value_vars =
            candidate_entities ()
            |> List.filter_map (fun entity_id ->
              if not (entity_allowed entity_id) then
                None
              else
                let* binding =
                  value_vars
                  |> List.fold_left
                       (fun binding (value_var, attr) ->
                         match binding with
                         | None -> None
                         | Some binding ->
                           single_value_result entity_id attr
                           |> Option.map (fun value -> (value_var, value) :: binding))
                       (Some [ e_var, Result_entity entity_id ])
                in
                binding_row attrs binding)
          in
          let rows_from_cardinality_one_value_scan scan_value_var scan_attr remaining_value_vars =
            let direct_allowed_entity_set () =
              match constant_sets with
              | [] | [ _ ] -> None
              | first :: rest ->
                let allowed = Bytes.copy first in
                for index = 0 to Bytes.length allowed - 1 do
                  if
                    Bytes.get allowed index = '\001'
                    && List.exists (fun entities -> Bytes.get entities index <> '\001') rest
                  then
                    Bytes.set allowed index '\000'
                done;
                Some allowed
            in
            match remaining_value_vars, attrs, constant_sets with
            | [], [ entity_attr; value_attr ], _ :: _ :: _
              when direct_attr scan_attr && entity_attr = e_var && value_attr = scan_value_var ->
              let scan_datoms = source_context.pattern_datoms source_db (QVar e_var) (QAttr scan_attr) QWildcard None in
              let allowed = direct_allowed_entity_set () in
              let entity_allowed =
                match allowed with
                | Some allowed ->
                  fun entity_id ->
                    entity_id >= 0
                    && entity_id < Bytes.length allowed
                    && Bytes.get allowed entity_id = '\001'
                    && matches_required entity_id
                | None -> entity_allowed
              in
              if is_ref_attr source_db scan_attr then
                let rec collect acc seq =
                  match seq () with
                  | Seq.Nil -> List.rev acc
                  | Seq.Cons (scan_datom, rest) ->
                    if entity_allowed scan_datom.e then
                      collect ([| Result_entity scan_datom.e; result_of_pattern_position scan_datom 2 |] :: acc) rest
                    else
                      collect acc rest
                in
                collect [] scan_datoms
              else
                let rec collect acc seq =
                  match seq () with
                  | Seq.Nil -> List.rev acc
                  | Seq.Cons (scan_datom, rest) ->
                    if entity_allowed scan_datom.e then
                      collect ([| Result_entity scan_datom.e; Result_value scan_datom.v |] :: acc) rest
                    else
                      collect acc rest
                in
                collect [] scan_datoms
            | [], [ value_attr; entity_attr ], _ :: _ :: _
              when direct_attr scan_attr && entity_attr = e_var && value_attr = scan_value_var ->
              let scan_datoms = source_context.pattern_datoms source_db (QVar e_var) (QAttr scan_attr) QWildcard None in
              let allowed = direct_allowed_entity_set () in
              let entity_allowed =
                match allowed with
                | Some allowed ->
                  fun entity_id ->
                    entity_id >= 0
                    && entity_id < Bytes.length allowed
                    && Bytes.get allowed entity_id = '\001'
                    && matches_required entity_id
                | None -> entity_allowed
              in
              if is_ref_attr source_db scan_attr then
                let rec collect acc seq =
                  match seq () with
                  | Seq.Nil -> List.rev acc
                  | Seq.Cons (scan_datom, rest) ->
                    if entity_allowed scan_datom.e then
                      collect ([| result_of_pattern_position scan_datom 2; Result_entity scan_datom.e |] :: acc) rest
                    else
                      collect acc rest
                in
                collect [] scan_datoms
              else
                let rec collect acc seq =
                  match seq () with
                  | Seq.Nil -> List.rev acc
                  | Seq.Cons (scan_datom, rest) ->
                    if entity_allowed scan_datom.e then
                      collect ([| Result_value scan_datom.v; Result_entity scan_datom.e |] :: acc) rest
                    else
                      collect acc rest
                in
                collect [] scan_datoms
            | _ ->
            let value_tables =
              remaining_value_vars
              |> List.map (fun (value_var, attr) ->
                let values = Array.make (source_db.max_datom_e + 1) None in
                source_context.pattern_datoms source_db (QVar e_var) (QAttr attr) QWildcard None
                |> Seq.iter (fun datom ->
                  if datom.e >= 0 && datom.e < Array.length values then
                    values.(datom.e) <- Some (result_of_pattern_position datom 2));
                value_var, values)
            in
            let value_for entity_id values =
              if entity_id >= 0 && entity_id < Array.length values then values.(entity_id) else None
            in
            let scan_datoms = source_context.pattern_datoms source_db (QVar e_var) (QAttr scan_attr) QWildcard None in
            if List.for_all (fun (_, attr) -> direct_attr attr) value_var_patterns then (
              let slot_of_attr attr =
                if attr = e_var then
                  Some `Entity
                else if attr = scan_value_var then
                  Some (if is_ref_attr source_db scan_attr then `Scan_ref else `Scan_value)
                else
                  Option.map
                    (fun values -> `Value_table values)
                    (List.assoc_opt attr value_tables)
              in
              let slots =
                attrs
                |> List.fold_left
                     (fun slots attr ->
                       match slots with
                       | None -> None
                       | Some slots -> Option.map (fun slot -> slot :: slots) (slot_of_attr attr))
                     (Some [])
                |> Option.map List.rev
              in
              match slots with
              | None -> []
              | Some slots ->
                let value_of_slot scan_datom = function
                  | `Entity -> Some (Result_entity scan_datom.e)
                  | `Scan_value ->
                    (match scan_datom.v with
                     | Ref _ -> Some (result_of_pattern_position scan_datom 2)
                     | _ -> Some (Result_value scan_datom.v))
                  | `Scan_ref -> Some (result_of_pattern_position scan_datom 2)
                  | `Value_table values -> value_for scan_datom.e values
                in
                let build_row scan_datom =
                  match slots with
                  | [ first; second ] ->
                    let* first = value_of_slot scan_datom first in
                    let* second = value_of_slot scan_datom second in
                    Some [| first; second |]
                  | [ first; second; third ] ->
                    let* first = value_of_slot scan_datom first in
                    let* second = value_of_slot scan_datom second in
                    let* third = value_of_slot scan_datom third in
                    Some [| first; second; third |]
                  | [ first; second; third; fourth ] ->
                    let* first = value_of_slot scan_datom first in
                    let* second = value_of_slot scan_datom second in
                    let* third = value_of_slot scan_datom third in
                    let* fourth = value_of_slot scan_datom fourth in
                    Some [| first; second; third; fourth |]
                  | _ ->
                    slots
                    |> List.fold_left
                         (fun row slot ->
                           match row with
                           | None -> None
                           | Some row -> Option.map (fun value -> value :: row) (value_of_slot scan_datom slot))
                         (Some [])
                    |> Option.map (fun row -> Array.of_list (List.rev row))
                in
                let rec collect acc seq =
                  match seq () with
                  | Seq.Nil -> List.rev acc
                  | Seq.Cons (scan_datom, rest) ->
                    if entity_allowed scan_datom.e then
                      match build_row scan_datom with
                      | Some row -> collect (row :: acc) rest
                      | None -> collect acc rest
                    else
                      collect acc rest
                in
                collect [] scan_datoms)
            else
              scan_datoms
              |> Seq.filter_map (fun scan_datom ->
                if not (entity_allowed scan_datom.e) then
                  None
                else
                  let binding =
                    (scan_value_var, result_of_pattern_position scan_datom 2)
                    :: [ e_var, Result_entity scan_datom.e ]
                  in
                  let* binding =
                    value_tables
                    |> List.fold_left
                         (fun binding (value_var, values) ->
                           match binding with
                           | None -> None
                           | Some binding ->
                             value_for scan_datom.e values
                             |> Option.map (fun value -> (value_var, value) :: binding))
                         (Some binding)
                  in
                binding_row attrs binding)
              |> List.of_seq
          in
          let rows =
            match value_var_patterns with
            | (scan_value_var, scan_attr) :: remaining_value_vars
              when direct_attr scan_attr
                   && List.for_all
                        (fun (_, attr) -> direct_attr attr && cardinality_one source_db attr)
                        remaining_value_vars ->
              rows_from_cardinality_one_value_scan scan_value_var scan_attr remaining_value_vars
            | (scan_value_var, scan_attr) :: remaining_value_vars
              when List.for_all (fun (_, attr) -> cardinality_one source_db attr) value_var_patterns ->
              rows_from_cardinality_one_value_scan scan_value_var scan_attr remaining_value_vars
            | _ :: _ when List.for_all (fun (_, attr) -> cardinality_one source_db attr) value_var_patterns ->
              rows_from_cardinality_one_candidates value_var_patterns
            | _ ->
              candidate_entities ()
              |> List.sort_uniq compare
              |> List.concat_map (fun entity_id ->
                if not (entity_allowed entity_id) then
                  []
                else
                  let bindings =
                    value_var_patterns
                    |> List.fold_left
                         (fun bindings value_pattern ->
                           match bindings with
                           | [] -> []
                           | bindings -> extend_bindings bindings value_pattern)
                         [ [ e_var, Result_entity entity_id ] ]
                  in
                  bindings |> List.filter_map (binding_row attrs))
          in
          let relation = { attrs; rows; lookup_vars; unique_rows = false } in
          Some
            (List.fold_left
               (fun relation -> function
                 | ComparisonPredicate (predicate, left_term, right_term) ->
                   filter_relation_comparison db relation predicate left_term right_term
                 | _ -> relation)
               relation
               relation_comparisons))
    | _ -> None

  (* init_db and schema changes can leave multiple stored values even
     for a cardinality-one attribute. Let the ordinary join expand them. *)
  let relation_of_same_entity_patterns db source clauses =
    try build_same_entity_relation db source clauses with Multiple_star_values -> None

  let relation_bindings relation =
    List.map (row_binding relation.attrs) relation.rows

  let relation_of_bindings bindings =
    match bindings with
    | [] -> Some { attrs = []; rows = []; lookup_vars = []; unique_rows = true }
    | first :: _ ->
      let attrs = first |> List.map fst |> List.sort_uniq Util.compare_attr in
      let row_of_binding binding =
        let binding_attrs = binding |> List.map fst |> List.sort_uniq Util.compare_attr in
        if binding_attrs <> attrs then
          None
        else
          Some (Array.of_list (List.map (fun attr -> List.assoc attr binding) attrs))
      in
      let rows = List.filter_map row_of_binding bindings in
      if List.length rows = List.length bindings then
        Some { attrs; rows; lookup_vars = []; unique_rows = false }
      else
        None

  let merge_binding db left right =
    List.fold_left
      (fun acc (var, value) ->
        match acc with
        | None -> None
        | Some binding -> bind_var db var value binding)
      (Some left)
      right

  let representative_binding = function
    | binding :: _ -> binding
    | [] -> []

  let ensure_relation_vars_bound relation vars =
    if List.exists (fun var -> not (List.mem var relation.attrs)) vars then
      invalid_arg "insufficient bindings"

  let project_relation vars relation =
    ensure_relation_vars_bound relation vars;
    let indexes = List.map (relation_attr_index relation.attrs) vars in
    let index_array = Array.of_list indexes in
    let rows =
      relation.rows
      |> List.map (fun row -> Array.map (fun index -> row_value row index) index_array)
    in
    let lookup_vars =
      relation.lookup_vars
      |> List.filter (fun (var, _) -> List.mem var vars)
    in
    { attrs = vars; rows; lookup_vars; unique_rows = false }

  let attr_binding_var_clause = function
    | Pattern (_, QAttr "db/ident", QVar var) -> Some var
    | _ -> None

  let dynamic_attr_var_clause = function
    | Pattern (_, QVar var, (QVar _ | QWildcard)) -> Some var
    | PatternTx (_, QVar var, (QVar _ | QWildcard), _) -> Some var
    | PatternTxOp (_, QVar var, (QVar _ | QWildcard), _, _) -> Some var
    | _ -> None

  let promote_attr_binding_clauses clauses =
    let rec take_attr_binding var seen = function
      | [] -> None
      | clause :: rest ->
        (match attr_binding_var_clause clause with
         | Some attr_var when attr_var = var -> Some (clause, List.rev_append seen rest)
         | _ -> take_attr_binding var (clause :: seen) rest)
    in
    let rec promote acc = function
      | [] -> List.rev acc
      | clause :: rest ->
        (match dynamic_attr_var_clause clause with
         | Some attr_var ->
           (match take_attr_binding attr_var [] rest with
            | Some (binding_clause, rest) -> promote (clause :: binding_clause :: acc) rest
            | None -> promote (clause :: acc) rest)
         | None -> promote (clause :: acc) rest)
    in
    promote [] clauses

  let rec eval_relation_from_relation db sources default_source relation clauses =
    let clauses = promote_attr_binding_clauses clauses in
    let rec apply relation clauses =
      Query_timeout.check ();
      match clauses with
      | [] -> Some relation
      | _ when relation.rows = [] -> Some relation
      | Pattern (e_term, a_term, v_term) :: rest ->
        let* relation =
          match stream_join_pattern db default_source relation [ e_term; a_term; v_term ] with
          | Some relation -> Some relation
          | None ->
            let* next = relation_of_pattern db default_source [ e_term; a_term; v_term ] in
            Some (hash_join relation next)
        in
        apply relation rest
      | PatternTx (e_term, a_term, v_term, tx_term) :: rest ->
        let* next = relation_of_pattern db default_source [ e_term; a_term; v_term; tx_term ] in
        apply (hash_join relation next) rest
      | PatternTxOp (e_term, a_term, v_term, tx_term, op_term) :: rest ->
        let* next = relation_of_pattern db default_source [ e_term; a_term; v_term; tx_term; op_term ] in
        apply (hash_join relation next) rest
      | SourcePattern (source_name, e_term, a_term, v_term) :: rest ->
        let* relation =
          match
            stream_join_pattern db (source db sources source_name) relation [ e_term; a_term; v_term ]
          with
          | Some relation -> Some relation
          | None ->
            let* next =
              relation_of_pattern db (source db sources source_name) [ e_term; a_term; v_term ]
            in
            Some (hash_join relation next)
        in
        apply relation rest
      | SourcePatternTx (source_name, e_term, a_term, v_term, tx_term) :: rest ->
        let* next =
          relation_of_pattern db (source db sources source_name) [ e_term; a_term; v_term; tx_term ]
        in
        apply (hash_join relation next) rest
      | SourcePatternTxOp (source_name, e_term, a_term, v_term, tx_term, op_term) :: rest ->
        let* next =
          relation_of_pattern
            db
            (source db sources source_name)
            [ e_term; a_term; v_term; tx_term; op_term ]
        in
        apply (hash_join relation next) rest
      | SourceRelationPattern (source_name, terms) :: rest ->
        let* next = relation_of_source_relation_pattern db sources source_name terms in
        apply (hash_join relation next) rest
      | ComparisonPredicate (predicate, left_term, right_term) :: rest ->
        apply (filter_relation_comparison db relation predicate left_term right_term) rest
      | EqualityPredicate (predicate, terms) :: rest ->
        apply (filter_relation_equality db relation predicate terms) rest
      | NameValue (term, output_var) :: rest ->
        let* relation = apply_relation_name_value db relation term output_var in
        apply relation rest
      | NamespaceValue (term, output_var) :: rest ->
        let* relation = apply_relation_namespace_value db relation term output_var in
        apply relation rest
      | KeywordFromName (term, output_var) :: rest ->
        let* relation = apply_relation_keyword_from_name db relation term output_var in
        apply relation rest
      | KeywordFromNamespaceName (namespace_term, name_term, output_var) :: rest ->
        let* relation =
          apply_relation_keyword_from_namespace_name db relation namespace_term name_term output_var
        in
        apply relation rest
      | ArithmeticValue (op, terms, output_var) :: rest ->
        let* relation = apply_relation_arithmetic db relation op terms output_var in
        apply relation rest
      | SourceClause (source_name, clause) :: rest ->
        let clause_db = source_db db sources source_name in
        let source_sources = sources_with_root_default db sources in
        let* relation =
          eval_relation_from_relation clause_db source_sources (Db_source clause_db) relation [ clause ]
        in
        apply relation rest
      | Not [ Pattern (e_term, a_term, v_term) ] :: rest ->
        let outer_binding_vars = relation.attrs |> List.map (fun var -> var, Result_entity 0) in
        Query.ensure_not_has_outer_binding
          ~value_to_string:edn_string_of_value
          outer_binding_vars
          [ Pattern (e_term, a_term, v_term) ];
        let* excluded = relation_of_pattern db default_source [ e_term; a_term; v_term ] in
        let* relation = anti_join relation excluded in
        apply relation rest
      | SourceNot (source_name, [ Pattern (e_term, a_term, v_term) ]) :: rest ->
        let outer_binding_vars = relation.attrs |> List.map (fun var -> var, Result_entity 0) in
        Query.ensure_not_has_outer_binding
          ~value_to_string:edn_string_of_value
          outer_binding_vars
          [ Pattern (e_term, a_term, v_term) ];
        let* excluded = relation_of_pattern db (source db sources source_name) [ e_term; a_term; v_term ] in
        let* relation = anti_join relation excluded in
        apply relation rest
      | NotJoin (vars, clauses) :: rest ->
        let projected = project_relation vars relation in
        let* excluded = eval_relation_from_relation db sources default_source projected clauses in
        let excluded = project_relation vars excluded in
        let* relation = anti_join relation excluded in
        apply relation rest
      | SourceNotJoin (source_name, vars, clauses) :: rest ->
        let clause_db = source_db db sources source_name in
        let source_sources = sources_with_root_default db sources in
        let projected = project_relation vars relation in
        let* excluded =
          eval_relation_from_relation clause_db source_sources (Db_source clause_db) projected clauses
        in
        let excluded = project_relation vars excluded in
        let* relation = anti_join relation excluded in
        apply relation rest
      | _ -> None
    in
    if relation.rows = [] then
      Some relation
    else
      match relation_of_same_entity_patterns db default_source clauses with
      | Some next -> Some (hash_join relation next)
      | None -> apply relation clauses

  (* A repeated variable has one column, taken from its final position.
     Mask earlier occurrences before either a singleton input or a common
     binding can turn them into index constraints. *)
  let pattern_position term later =
    match term with
    | QVar _ when List.mem term later -> QWildcard
    | _ -> term

  let rec visible_positions = function
    | [] -> []
    | term :: rest as terms ->
      let position = pattern_position term rest in
      let tail = visible_positions rest in
      if position == term && tail == rest then terms else position :: tail

  let rec bound_relation_clause binding = function
    | Pattern (e_term, a_term, v_term) ->
      Pattern
        ( bound_pattern_term binding (pattern_position e_term [ a_term; v_term ])
        , bound_attr_pattern_term binding (pattern_position a_term [ v_term ])
        , bound_pattern_term binding v_term )
    | PatternTx (e_term, a_term, v_term, tx_term) ->
      PatternTx
        ( bound_pattern_term binding (pattern_position e_term [ a_term; v_term; tx_term ])
        , bound_attr_pattern_term binding (pattern_position a_term [ v_term; tx_term ])
        , bound_pattern_term binding (pattern_position v_term [ tx_term ])
        , bound_pattern_term binding tx_term )
    | PatternTxOp (e_term, a_term, v_term, tx_term, op_term) ->
      PatternTxOp
        ( bound_pattern_term binding (pattern_position e_term [ a_term; v_term; tx_term; op_term ])
        , bound_attr_pattern_term binding (pattern_position a_term [ v_term; tx_term; op_term ])
        , bound_pattern_term binding (pattern_position v_term [ tx_term; op_term ])
        , bound_pattern_term binding (pattern_position tx_term [ op_term ])
        , bound_pattern_term binding op_term )
    | SourcePattern (source_name, e_term, a_term, v_term) ->
      SourcePattern
        ( source_name
        , bound_pattern_term binding (pattern_position e_term [ a_term; v_term ])
        , bound_attr_pattern_term binding (pattern_position a_term [ v_term ])
        , bound_pattern_term binding v_term )
    | SourcePatternTx (source_name, e_term, a_term, v_term, tx_term) ->
      SourcePatternTx
        ( source_name
        , bound_pattern_term binding (pattern_position e_term [ a_term; v_term; tx_term ])
        , bound_attr_pattern_term binding (pattern_position a_term [ v_term; tx_term ])
        , bound_pattern_term binding (pattern_position v_term [ tx_term ])
        , bound_pattern_term binding tx_term )
    | SourcePatternTxOp (source_name, e_term, a_term, v_term, tx_term, op_term) ->
      SourcePatternTxOp
        ( source_name
        , bound_pattern_term binding (pattern_position e_term [ a_term; v_term; tx_term; op_term ])
        , bound_attr_pattern_term binding (pattern_position a_term [ v_term; tx_term; op_term ])
        , bound_pattern_term binding (pattern_position v_term [ tx_term; op_term ])
        , bound_pattern_term binding (pattern_position tx_term [ op_term ])
        , bound_pattern_term binding op_term )
    | SourceRelationPattern (source_name, terms) ->
      SourceRelationPattern (source_name, List.map (bound_pattern_term binding) (visible_positions terms))
    | ComparisonPredicate (predicate, left_term, right_term) ->
      ComparisonPredicate
        (predicate, bound_pattern_term binding left_term, bound_pattern_term binding right_term)
    | ComparisonPredicateN (predicate, terms) ->
      ComparisonPredicateN (predicate, List.map (bound_pattern_term binding) terms)
    | EqualityPredicate (predicate, terms) ->
      EqualityPredicate (predicate, List.map (bound_pattern_term binding) terms)
    | ArithmeticValue (op, terms, output_var) ->
      ArithmeticValue (op, List.map (bound_pattern_term binding) terms, output_var)
    | NameValue (term, output_var) ->
      NameValue (bound_pattern_term binding term, output_var)
    | NamespaceValue (term, output_var) ->
      NamespaceValue (bound_pattern_term binding term, output_var)
    | KeywordFromName (term, output_var) ->
      KeywordFromName (bound_pattern_term binding term, output_var)
    | KeywordFromNamespaceName (namespace_term, name_term, output_var) ->
      KeywordFromNamespaceName
        (bound_pattern_term binding namespace_term, bound_pattern_term binding name_term, output_var)
    | SourceClause (source_name, clause) ->
      SourceClause (source_name, bound_relation_clause binding clause)
    | clause -> clause

  let relation_prefix_clause = function
    | Pattern _ | PatternTx _ | PatternTxOp _
    | SourcePattern _ | SourcePatternTx _ | SourcePatternTxOp _
    | SourceRelationPattern _
    | ComparisonPredicate _
    | EqualityPredicate _
    | NameValue _
    | NamespaceValue _
    | KeywordFromName _
    | KeywordFromNamespaceName _
    | SourceClause _
    | Not [ Pattern _ ]
    | SourceNot (_, [ Pattern _ ])
    | NotJoin _
    | SourceNotJoin _ ->
      true
    | _ -> false

  let split_relation_prefix clauses =
    let rec split prefix = function
      | clause :: rest when relation_prefix_clause clause -> split (clause :: prefix) rest
      | rest -> List.rev prefix, rest
    in
    split [] clauses

  let split_suffix_relation_prefix clauses =
    let rec split prefix = function
      | (Pattern _ | PatternTx _ | PatternTxOp _
        | SourcePattern _ | SourcePatternTx _ | SourcePatternTxOp _
        | SourceRelationPattern _
        | ComparisonPredicate _ as clause) :: rest ->
        split (clause :: prefix) rest
      | rest -> List.rev prefix, rest
    in
    split [] clauses

  let suffix_relation_bound_vars clauses =
    clauses
    |> List.concat_map (function
      | Pattern (e_term, a_term, v_term)
      | SourcePattern (_, e_term, a_term, v_term) ->
        Query.vars_of_query_terms [ e_term; a_term; v_term ]
      | PatternTx (e_term, a_term, v_term, tx_term)
      | SourcePatternTx (_, e_term, a_term, v_term, tx_term) ->
        Query.vars_of_query_terms [ e_term; a_term; v_term; tx_term ]
      | PatternTxOp (e_term, a_term, v_term, tx_term, op_term)
      | SourcePatternTxOp (_, e_term, a_term, v_term, tx_term, op_term) ->
        Query.vars_of_query_terms [ e_term; a_term; v_term; tx_term; op_term ]
      | SourceRelationPattern (_, terms) -> Query.vars_of_query_terms terms
      | ComparisonPredicate _ -> []
      | _ -> [])
    |> List.sort_uniq compare

  let suffix_relation_binds_invocation terms clauses =
    let invocation_vars = Query.vars_of_query_terms terms in
    let bound_vars = suffix_relation_bound_vars clauses in
    List.exists (fun var -> List.mem var bound_vars) invocation_vars

  let query_term_is_ground = function
    | QVar _ | QWildcard -> false
    | _ -> true

  let suffix_relation_is_selective clauses =
    clauses
    |> List.exists (function
      | Pattern (e_term, QAttr _, v_term)
      | SourcePattern (_, e_term, QAttr _, v_term)
      | PatternTx (e_term, QAttr _, v_term, _)
      | SourcePatternTx (_, e_term, QAttr _, v_term, _)
      | PatternTxOp (e_term, QAttr _, v_term, _, _)
      | SourcePatternTxOp (_, e_term, QAttr _, v_term, _, _) ->
        query_term_is_ground e_term || query_term_is_ground v_term
      | _ -> false)

  let clause_has_lookup_ref = function
    | Pattern (e_term, a_term, v_term)
    | SourcePattern (_, e_term, a_term, v_term) ->
      List.exists (function QLookupRef _ -> true | _ -> false) [ e_term; a_term; v_term ]
    | PatternTx (e_term, a_term, v_term, tx_term)
    | SourcePatternTx (_, e_term, a_term, v_term, tx_term) ->
      List.exists (function QLookupRef _ -> true | _ -> false) [ e_term; a_term; v_term; tx_term ]
    | PatternTxOp (e_term, a_term, v_term, tx_term, op_term)
    | SourcePatternTxOp (_, e_term, a_term, v_term, tx_term, op_term) ->
      List.exists
        (function QLookupRef _ -> true | _ -> false)
        [ e_term; a_term; v_term; tx_term; op_term ]
    | SourceRelationPattern (_, terms) -> List.exists (function QLookupRef _ -> true | _ -> false) terms
    | ComparisonPredicate (_, left_term, right_term) ->
      List.exists (function QLookupRef _ -> true | _ -> false) [ left_term; right_term ]
    | _ -> false

  let rule_dynamic_attr_binds_value = function
    | Pattern (_, QVar _, QVar _)
    | PatternTx (_, QVar _, QVar _, _)
    | PatternTxOp (_, QVar _, QVar _, _, _) ->
      true
    | _ -> false

  let rule_safe_for_suffix_relation_context rule =
    (not (List.exists Query.has_rule_clause rule.rule_body))
    && not (List.exists rule_dynamic_attr_binds_value rule.rule_body)

  let malformed_lookup_ref_value = function
    | List ((Keyword _ | String _) :: _ as values)
    | Vector ((Keyword _ | String _) :: _ as values) ->
      List.length values <> 2
    | _ -> false

  let malformed_lookup_ref_message value =
    "Lookup ref should contain 2 elements: " ^ edn_string_of_value value

  let malformed_lookup_ref_value_in_attr (source_context : Query.source_context) source_db attr =
    source_context.pattern_datoms source_db QWildcard (QAttr attr) QWildcard None
    |> Seq.find_map (fun datom -> if malformed_lookup_ref_value datom.v then Some datom.v else None)

  let first_malformed_lookup_ref_value_in_attrs (source_context : Query.source_context) source_db attrs =
    attrs
    |> List.find_map (fun attr ->
      if is_ref_attr source_db attr then
        None
      else
        malformed_lookup_ref_value_in_attr source_context source_db attr)

  let identified_attrs (source_context : Query.source_context) source_db =
    source_context.pattern_datoms source_db QWildcard (QAttr "db/ident") QWildcard None
    |> Seq.filter_map (fun datom ->
      match datom.v with
      | Keyword attr | String attr | Symbol attr -> Some attr
      | _ -> None)
    |> List.of_seq

  let first_malformed_lookup_ref_value db source =
    match source with
    | Relation_source _ -> Some Nil
    | Db_source source_db ->
      let source_context = query_source_context db in
      (match identified_attrs source_context source_db with
       | [] ->
         source_context.pattern_datoms source_db QWildcard QWildcard QWildcard None
         |> Seq.find_map (fun datom -> if malformed_lookup_ref_value datom.v then Some datom.v else None)
       | attrs -> first_malformed_lookup_ref_value_in_attrs source_context source_db attrs)

  let source_has_malformed_lookup_ref_value db source =
    Option.is_some (first_malformed_lookup_ref_value db source)

  let first_malformed_lookup_ref_value_for_logseq_property_attrs db source =
    match source with
    | Relation_source _ -> Some Nil
    | Db_source source_db ->
      let source_context = query_source_context db in
      let property_entities =
        source_context.pattern_datoms
          source_db
          QWildcard
          (QAttr "block/tags")
          (QValue (Keyword "logseq.class/Property"))
          None
        |> Seq.map (fun datom -> datom.e)
        |> List.of_seq
      in
      if property_entities = [] then
        first_malformed_lookup_ref_value db source
      else
        let property_attrs =
          property_entities
          |> List.filter_map (fun entity_id ->
            source_context.pattern_datoms source_db (QEntity entity_id) (QAttr "db/ident") QWildcard None
            |> Seq.find_map (fun datom ->
              match datom.v with
              | Keyword attr | String attr | Symbol attr -> Some attr
              | _ -> None))
        in
        first_malformed_lookup_ref_value_in_attrs source_context source_db property_attrs

  let source_has_malformed_lookup_ref_value_for_logseq_property_attrs db source =
    Option.is_some (first_malformed_lookup_ref_value_for_logseq_property_attrs db source)

  let rule_requires_logseq_property_tag rule =
    rule.rule_body
    |> List.exists (function
      | Pattern (_, QAttr "block/tags", QValue (Keyword "logseq.class/Property")) -> true
      | _ -> false)

  let rec clause_mentions_logseq_property_public = function
    | Pattern (_, QAttr "logseq.property/public?", _)
    | SourcePattern (_, _, QAttr "logseq.property/public?", _)
    | Missing (_, QAttr "logseq.property/public?")
    | SourceMissing (_, _, QAttr "logseq.property/public?") ->
      true
    | Or branches
    | OrJoin (_, branches)
    | OrJoinRequired (_, _, branches) ->
      List.exists (List.exists clause_mentions_logseq_property_public) branches
    | SourceOr (_, branches)
    | SourceOrJoin (_, _, branches)
    | SourceOrJoinRequired (_, _, _, branches) ->
      List.exists (List.exists clause_mentions_logseq_property_public) branches
    | SourceClause (_, clause) -> clause_mentions_logseq_property_public clause
    | _ -> false

  let rule_filters_logseq_property_public rule =
    List.exists clause_mentions_logseq_property_public rule.rule_body

  let first_malformed_lookup_ref_value_for_rules db source rules =
    if
      List.for_all
        (fun rule -> rule_requires_logseq_property_tag rule || rule_filters_logseq_property_public rule)
        rules
    then
      first_malformed_lookup_ref_value_for_logseq_property_attrs db source
    else
      first_malformed_lookup_ref_value db source

  let source_has_malformed_lookup_ref_value_for_rules db source rules =
    Option.is_some (first_malformed_lookup_ref_value_for_rules db source rules)

  let relation_only_clauses clauses =
    List.for_all relation_prefix_clause clauses

  let relation_has_comparison clauses =
    List.exists
      (function
        | ComparisonPredicate _ -> true
        | _ -> false)
      clauses

  let relation_prefix_has_multiple_clauses = function
    | _ :: _ :: _ -> true
    | _ -> false

  let relation_rest_starts_source_clause = function
    | SourceClause _ :: _ -> true
    | _ -> false

  let relation_prefix_is_independent bindings clauses =
    List.for_all (fun clause ->
      match clause with
      | Pattern _ | PatternTx _ | PatternTxOp _
      | SourcePattern _ | SourcePatternTx _ | SourcePatternTxOp _ ->
        Query.vars_of_clause clause
        |> List.for_all (fun var -> not (List.exists (List.mem_assoc var) bindings))
      | _ -> false) clauses

  let relation_prefix_uses_bound_lookup_key db sources default_source bindings clauses =
    let has_bound_lookup_var lookup_vars =
      List.exists (fun (var, _) -> List.exists (List.mem_assoc var) bindings) lookup_vars
    in
    let clause_lookup_vars = function
      | Pattern (e_term, a_term, v_term) ->
        relation_lookup_vars_of_source default_source [ e_term; a_term; v_term ]
      | PatternTx (e_term, a_term, v_term, tx_term) ->
        relation_lookup_vars_of_source default_source [ e_term; a_term; v_term; tx_term ]
      | PatternTxOp (e_term, a_term, v_term, tx_term, op_term) ->
        relation_lookup_vars_of_source default_source [ e_term; a_term; v_term; tx_term; op_term ]
      | SourcePattern (source_name, e_term, a_term, v_term) ->
        relation_lookup_vars_of_source (source db sources source_name) [ e_term; a_term; v_term ]
      | SourcePatternTx (source_name, e_term, a_term, v_term, tx_term) ->
        relation_lookup_vars_of_source
          (source db sources source_name)
          [ e_term; a_term; v_term; tx_term ]
      | SourcePatternTxOp (source_name, e_term, a_term, v_term, tx_term, op_term) ->
        relation_lookup_vars_of_source
          (source db sources source_name)
          [ e_term; a_term; v_term; tx_term; op_term ]
      | ComparisonPredicate _ -> []
      | _ -> []
    in
    List.exists (fun clause -> clause_lookup_vars clause |> has_bound_lookup_var) clauses

  let relation_prefix_uses_bound_attr_key bindings clauses =
    let attr_var_is_bound = function
      | QVar var -> List.exists (List.mem_assoc var) bindings
      | _ -> false
    in
    List.exists
      (function
        | Pattern (_, a_term, _)
        | PatternTx (_, a_term, _, _)
        | PatternTxOp (_, a_term, _, _, _)
        | SourcePattern (_, _, a_term, _)
        | SourcePatternTx (_, _, a_term, _, _)
        | SourcePatternTxOp (_, _, a_term, _, _, _) ->
          attr_var_is_bound a_term
        | _ -> false)
      clauses

  let relation_prefix_uses_bound_value_key bindings clauses =
    List.exists (function
      | Pattern (_, _, QVar var)
      | PatternTx (_, _, QVar var, _)
      | PatternTxOp (_, _, QVar var, _, _)
      | SourcePattern (_, _, _, QVar var)
      | SourcePatternTx (_, _, _, QVar var, _)
      | SourcePatternTxOp (_, _, _, QVar var, _, _) ->
        List.exists (List.mem_assoc var) bindings
      | _ -> false) clauses

  let relation_prefix_uses_bound_equality bindings clauses =
    clauses
    |> List.exists (function
      | EqualityPredicate (_, terms) ->
        Query.vars_of_query_terms terms
        |> List.exists (fun var -> List.exists (List.mem_assoc var) bindings)
      | _ -> false)

  let is_reorderable_relation_clause = function
    | Pattern _ | PatternTx _ | PatternTxOp _
    | SourcePattern _ | SourcePatternTx _ | SourcePatternTxOp _
    | ComparisonPredicate _ | EqualityPredicate _ -> true
    | _ -> false

  type planned_unit =
    | Plan_star of
        { vars : string list
        ; has_avet_constant : bool
        ; clauses : query_clause list
        }
    | Plan_clause of
        { vars : string list
        ; clause : query_clause
        ; comparison : (comparison_predicate * query_term * query_term) option
        }

  let planned_unit_vars = function
    | Plan_star { vars; _ } | Plan_clause { vars; _ } -> vars

  let term_is_constant = function
    | QValue _ | QEntity _ | QAttr _ | QIdent _ | QLookupRef _ -> true
    | QVar _ | QWildcard | QSource _ -> false

  let term_is_bound bound = function
    | QVar var -> List.mem var bound
    | term -> term_is_constant term

  let pattern_parts db sources default_source = function
    | Pattern (e, a, v) -> Some (default_source, [ e; a; v ])
    | PatternTx (e, a, v, tx) -> Some (default_source, [ e; a; v; tx ])
    | PatternTxOp (e, a, v, tx, op) -> Some (default_source, [ e; a; v; tx; op ])
    | SourcePattern (s, e, a, v) -> Some (source db sources s, [ e; a; v ])
    | SourcePatternTx (s, e, a, v, tx) -> Some (source db sources s, [ e; a; v; tx ])
    | SourcePatternTxOp (s, e, a, v, tx, op) -> Some (source db sources s, [ e; a; v; tx; op ])
    | _ -> None

  (* Joins compare normalized keys but retain the first binding for predicates
     and projection. End the run before a variable changes representation. *)
  let take_reorderable_run db sources default_source clauses =
    let roles = Hashtbl.create 8 in
    let same_role var role =
      match Hashtbl.find_opt roles var with
      | None -> Hashtbl.add roles var role; true
      (* Even two value positions can bind different representations of
         the same join key (e.g. an integer and an integral float). *)
      | Some previous -> previous = role && role <> `Value
    in
    let compatible clause =
      match pattern_parts db sources default_source clause with
      (* A repeated variable may be projected from a different position
         than the one used for range pushdown. Preserve clause adjacency. *)
      | Some (_, terms) when not (pattern_vars_unique terms) -> false
      | Some (src, (_ :: attr :: _ as terms)) ->
        let lookups = relation_lookup_vars_of_source src terms in
        List.for_all
          (function
            | QVar var as term ->
              let role =
                if List.mem_assoc var lookups then `Entity
                else if term = attr then `Attribute
                else `Value
              in
              same_role var role
            | _ -> true)
          terms
      | _ -> true
    in
    let rec loop acc = function
      | clause :: rest when is_reorderable_relation_clause clause && compatible clause ->
        loop (clause :: acc) rest
      | rest -> List.rev acc, rest
    in
    loop [] clauses

  let attr_uses_avet_in_source source attr =
    match source with
    | Db_source source_db ->
      (not (query_evaluator_context.is_reverse_ref attr))
      && Schema.schema_attr_is_avet_accessible source_db.schema attr
    | Relation_source _ -> false

  let planned_unit_score db sources default_source bound = function
    | Plan_star { has_avet_constant; _ } ->
      if has_avet_constant then 2 else 5
    | Plan_clause { clause; comparison; _ } ->
      (match pattern_parts db sources default_source clause with
       | Some (src, e :: a :: v :: _) ->
         let e_bound = term_is_bound bound e in
         let a_bound =
           match a with
           | QAttr _ | QValue _ -> true
           | _ -> term_is_bound bound a
         in
         let v_const = term_is_constant v in
         let v_bound = term_is_bound bound v in
         let avet =
           match a with
           | QAttr attr -> attr_uses_avet_in_source src attr
           | _ -> false
         in
         if e_bound && a_bound && v_bound then 0
         else if e_bound && a_bound then 1
         else if a_bound && v_const && avet then 2
         else if Option.is_some comparison && avet then 3
         else if a_bound && v_bound && avet then 4
         else if a_bound && v_const then 5
         else if a_bound then 6
         else 7
       | _ -> 7)

  let eval_relation_from_empty db sources default_source clauses =
    let clauses = promote_attr_binding_clauses clauses in
    let eval_single_pattern relation src terms =
      match terms with
      | [ _; _; _ ] when relation.attrs <> [] ->
        (match stream_join_pattern db src relation terms with
         | Some next -> Some next
         | None ->
           let* next = relation_of_pattern db src terms in
           Some (hash_join relation next))
      | _ ->
        let* next = relation_of_pattern db src terms in
        Some (hash_join relation next)
    in
    let eval_filter relation = function
      | ComparisonPredicate (predicate, left_term, right_term) ->
        filter_relation_comparison db relation predicate left_term right_term
      | EqualityPredicate (predicate, terms) ->
        filter_relation_equality db relation predicate terms
      | _ -> relation
    in
    let eval_planned_run relation run =
      let patterns, predicates =
        List.partition
          (function
            | ComparisonPredicate _ | EqualityPredicate _ -> false
            | _ -> true)
          run
      in
      let star_groups : (string, query_clause list) Hashtbl.t = Hashtbl.create 8 in
      let star_candidate_entity = function
        | Pattern (QVar e_var, QAttr attr, (QVar _ | QValue _ | QWildcard))
          when not (query_evaluator_context.is_reverse_ref attr) ->
          Some e_var
        | _ -> None
      in
      List.iter
        (fun clause ->
          match star_candidate_entity clause with
          | Some e_var ->
            let prev = Option.value (Hashtbl.find_opt star_groups e_var) ~default:[] in
            Hashtbl.replace star_groups e_var (clause :: prev)
          | None -> ())
        patterns;
      let valid_star e_var group_rev =
        let group = List.rev group_rev in
        match group with
        | _ :: _ :: _ ->
          let has_constant =
            List.exists
              (function
                | Pattern (_, _, QValue _) -> true
                | _ -> false)
              group
          in
          if not has_constant then None
          else
            let seen_v = Hashtbl.create (List.length group) in
            let ok =
              List.for_all
                (function
                  | Pattern (_, _, QVar v) when v = e_var -> false
                  | Pattern (_, _, QVar v) ->
                    if Hashtbl.mem seen_v v then false
                    else (Hashtbl.add seen_v v (); true)
                  | _ -> true)
                group
            in
            if ok then Some group else None
        | _ -> None
      in
      let active_stars : (string, query_clause list) Hashtbl.t = Hashtbl.create 4 in
      Hashtbl.iter
        (fun e_var group_rev ->
          match valid_star e_var group_rev with
          | Some group -> Hashtbl.replace active_stars e_var group
          | None -> ())
        star_groups;
      let standalone_patterns =
        List.filter
          (fun clause ->
            match star_candidate_entity clause with
            | Some e_var -> not (Hashtbl.mem active_stars e_var)
            | None -> true)
          patterns
      in
      let star_value_vars e_var group =
        List.filter_map
          (function
            | Pattern (_, _, QVar v) when v <> e_var && not (List.mem v relation.attrs) -> Some v
            | _ -> None)
          group
      in
      let star_attached : (string, query_clause list) Hashtbl.t = Hashtbl.create 4 in
      let remaining_predicates =
        List.filter
          (fun pred ->
            match pred with
            | ComparisonPredicate (p, l, r) ->
              let owner =
                Hashtbl.fold
                  (fun e_var group acc ->
                    match acc with
                    | Some _ -> acc
                    | None ->
                      let vvars = star_value_vars e_var group in
                      if
                        List.exists
                          (fun v -> Option.is_some (range_predicate_for_var v p l r))
                          vvars
                      then Some e_var
                      else None)
                  active_stars
                  None
              in
              (match owner with
               | Some e_var ->
                 let prev = Option.value (Hashtbl.find_opt star_attached e_var) ~default:[] in
                 Hashtbl.replace star_attached e_var (pred :: prev);
                 false
               | None -> true)
            | _ -> true)
          predicates
      in
      let star_units =
        let emitted = Hashtbl.create 4 in
        List.filter_map
          (fun clause ->
            match star_candidate_entity clause with
            | Some e_var when Hashtbl.mem active_stars e_var && not (Hashtbl.mem emitted e_var) ->
              Hashtbl.add emitted e_var ();
              let group = Hashtbl.find active_stars e_var in
              let attached =
                List.rev (Option.value (Hashtbl.find_opt star_attached e_var) ~default:[])
              in
              let star_clauses = group @ attached in
              let vars =
                star_clauses
                |> List.concat_map Query.vars_of_clause
                |> List.sort_uniq String.compare
              in
              let has_avet_constant =
                List.exists
                  (function
                    | Pattern (_, QAttr attr, QValue _) -> attr_uses_avet_in_source default_source attr
                    | _ -> false)
                  group
              in
              Some (Plan_star { vars; has_avet_constant; clauses = star_clauses })
            | _ -> None)
          patterns
      in
      let pattern_units, pending_filters =
        let preds = ref remaining_predicates in
        let take_range_pred value_var =
          let rec find acc = function
            | [] -> None
            | (ComparisonPredicate (p, l, r) as pred) :: rest ->
              if
                (not (List.mem value_var relation.attrs))
                && Option.is_some (range_predicate_for_var value_var p l r)
              then (
                preds := List.rev_append acc rest;
                Some (p, l, r))
              else find (pred :: acc) rest
            | pred :: rest -> find (pred :: acc) rest
          in
          find [] !preds
        in
        let units =
          List.map
            (fun clause ->
              let comparison =
                match clause with
                | Pattern (_, QAttr _, QVar v)
                | PatternTx (_, QAttr _, QVar v, _)
                | SourcePattern (_, _, QAttr _, QVar v) ->
                  take_range_pred v
                | _ -> None
              in
              let vars = Query.vars_of_clause clause in
              Plan_clause { vars; clause; comparison })
            standalone_patterns
        in
        units, !preds
      in
      let rec step relation units filters =
        Query_timeout.check ();
        let bound = relation.attrs in
        let ready, filters =
          List.partition
            (fun pred ->
              let pvars = Query.vars_of_clause pred in
              List.for_all (fun v -> List.mem v bound) pvars)
            filters
        in
        let relation = List.fold_left eval_filter relation ready in
        if relation.rows = [] then
          Some { relation with rows = []; unique_rows = true }
        else
          match units with
          | [] -> Some (List.fold_left eval_filter relation filters)
          | _ ->
            let connected =
              if bound = [] then units
              else
                let conn =
                  List.filter
                    (fun u -> List.exists (fun v -> List.mem v bound) (planned_unit_vars u))
                    units
                in
                if conn <> [] then conn else units
            in
            let best_unit =
              match connected with
              | first :: rest ->
                let best_score = ref (planned_unit_score db sources default_source bound first) in
                let best = ref first in
                List.iter
                  (fun candidate ->
                    let s = planned_unit_score db sources default_source bound candidate in
                    if s < !best_score then (
                      best_score := s;
                      best := candidate))
                  rest;
                !best
              | [] -> invalid_arg "unreachable empty connected units"
            in
            let rest_units =
              let rec remove_first acc = function
                | [] -> List.rev acc
                | u :: rest when u == best_unit -> List.rev_append acc rest
                | u :: rest -> remove_first (u :: acc) rest
              in
              remove_first [] units
            in
            let* relation =
              match best_unit with
              | Plan_star { clauses = star_clauses; _ } ->
                (match relation_of_same_entity_patterns db default_source star_clauses with
                 | Some star_rel -> Some (hash_join relation star_rel)
                 | None ->
                   let rec eval_star rel = function
                     | [] -> Some rel
                     | ComparisonPredicate (p, l, r) :: rest ->
                       eval_star (filter_relation_comparison db rel p l r) rest
                     | clause :: rest ->
                       (match pattern_parts db sources default_source clause with
                        | Some (src, terms) ->
                          let* rel = eval_single_pattern rel src terms in
                          eval_star rel rest
                        | None -> None)
                   in
                   eval_star relation star_clauses)
              | Plan_clause { clause; comparison; _ } ->
                (match pattern_parts db sources default_source clause, comparison with
                 | Some (src, terms), Some (predicate, left_term, right_term) ->
                   (match relation_of_pattern_with_comparison db src terms predicate left_term right_term with
                    | Some next -> Some (hash_join relation next)
                    | None ->
                      let* rel = eval_single_pattern relation src terms in
                      Some (filter_relation_comparison db rel predicate left_term right_term))
                 | Some (src, terms), None ->
                   eval_single_pattern relation src terms
                 | None, _ -> None)
            in
            step relation rest_units filters
      in
      step relation (star_units @ pattern_units) pending_filters
    in
    let rec apply relation clauses =
      Query_timeout.check ();
      match clauses with
      | [] -> Some relation
      | _ when relation.rows = [] -> Some { relation with rows = []; unique_rows = true }
      | clause :: _ when is_reorderable_relation_clause clause ->
        let run, rest = take_reorderable_run db sources default_source clauses in
        (match run with
         | _ :: _ :: _ ->
           let* relation = eval_planned_run relation run in
           apply relation rest
         | _ -> apply_one relation clauses)
      | _ -> apply_one relation clauses
    and apply_one relation clauses =
      match clauses with
      | [] -> Some relation
      | Pattern (e_term, a_term, v_term) :: ComparisonPredicate (predicate, left_term, right_term) :: rest ->
        let terms = [ e_term; a_term; v_term ] in
        (match relation_of_pattern_with_comparison db default_source terms predicate left_term right_term with
         | Some next -> apply (hash_join relation next) rest
         | None ->
           let* next = relation_of_pattern db default_source terms in
           apply (hash_join relation next) (ComparisonPredicate (predicate, left_term, right_term) :: rest))
      | ComparisonPredicate (predicate, left_term, right_term) :: Pattern (e_term, a_term, v_term) :: rest ->
        let terms = [ e_term; a_term; v_term ] in
        (match relation_of_pattern_with_comparison db default_source terms predicate left_term right_term with
         | Some next -> apply (hash_join relation next) rest
         | None ->
           apply
             (filter_relation_comparison db relation predicate left_term right_term)
             (Pattern (e_term, a_term, v_term) :: rest))
      | Pattern (e_term, a_term, v_term) :: rest ->
        let* relation =
          match stream_join_pattern db default_source relation [ e_term; a_term; v_term ] with
          | Some relation -> Some relation
          | None ->
            let* next = relation_of_pattern db default_source [ e_term; a_term; v_term ] in
            Some (hash_join relation next)
        in
        apply relation rest
      | PatternTx (e_term, a_term, v_term, tx_term) :: ComparisonPredicate (predicate, left_term, right_term) :: rest ->
        let terms = [ e_term; a_term; v_term; tx_term ] in
        (match relation_of_pattern_with_comparison db default_source terms predicate left_term right_term with
         | Some next -> apply (hash_join relation next) rest
         | None ->
           let* next = relation_of_pattern db default_source terms in
           apply (hash_join relation next) (ComparisonPredicate (predicate, left_term, right_term) :: rest))
      | PatternTx (e_term, a_term, v_term, tx_term) :: rest ->
        let* next = relation_of_pattern db default_source [ e_term; a_term; v_term; tx_term ] in
        apply (hash_join relation next) rest
      | PatternTxOp (e_term, a_term, v_term, tx_term, op_term) :: rest ->
        let* next = relation_of_pattern db default_source [ e_term; a_term; v_term; tx_term; op_term ] in
        apply (hash_join relation next) rest
      | SourcePattern (source_name, e_term, a_term, v_term) :: ComparisonPredicate (predicate, left_term, right_term) :: rest ->
        let source = source db sources source_name in
        let terms = [ e_term; a_term; v_term ] in
        (match relation_of_pattern_with_comparison db source terms predicate left_term right_term with
         | Some next -> apply (hash_join relation next) rest
         | None ->
           let* next = relation_of_pattern db source terms in
           apply (hash_join relation next) (ComparisonPredicate (predicate, left_term, right_term) :: rest))
      | SourcePattern (source_name, e_term, a_term, v_term) :: rest ->
        let* relation =
          match
            stream_join_pattern db (source db sources source_name) relation [ e_term; a_term; v_term ]
          with
          | Some relation -> Some relation
          | None ->
            let* next =
              relation_of_pattern db (source db sources source_name) [ e_term; a_term; v_term ]
            in
            Some (hash_join relation next)
        in
        apply relation rest
      | SourcePatternTx (source_name, e_term, a_term, v_term, tx_term) :: rest ->
        let* next =
          relation_of_pattern db (source db sources source_name) [ e_term; a_term; v_term; tx_term ]
        in
        apply (hash_join relation next) rest
      | SourcePatternTxOp (source_name, e_term, a_term, v_term, tx_term, op_term) :: rest ->
        let* next =
          relation_of_pattern
            db
            (source db sources source_name)
            [ e_term; a_term; v_term; tx_term; op_term ]
        in
        apply (hash_join relation next) rest
      | SourceRelationPattern (source_name, terms) :: rest ->
        let* next = relation_of_source_relation_pattern db sources source_name terms in
        apply (hash_join relation next) rest
      | ComparisonPredicate (predicate, left_term, right_term) :: rest ->
        apply (filter_relation_comparison db relation predicate left_term right_term) rest
      | EqualityPredicate (predicate, terms) :: rest ->
        apply (filter_relation_equality db relation predicate terms) rest
      | NameValue (term, output_var) :: rest ->
        let* relation = apply_relation_name_value db relation term output_var in
        apply relation rest
      | NamespaceValue (term, output_var) :: rest ->
        let* relation = apply_relation_namespace_value db relation term output_var in
        apply relation rest
      | KeywordFromName (term, output_var) :: rest ->
        let* relation = apply_relation_keyword_from_name db relation term output_var in
        apply relation rest
      | KeywordFromNamespaceName (namespace_term, name_term, output_var) :: rest ->
        let* relation =
          apply_relation_keyword_from_namespace_name db relation namespace_term name_term output_var
        in
        apply relation rest
      | ArithmeticValue (op, terms, output_var) :: rest ->
        let* relation = apply_relation_arithmetic db relation op terms output_var in
        apply relation rest
      | SourceClause (source_name, clause) :: rest ->
        let clause_db = source_db db sources source_name in
        let source_sources = sources_with_root_default db sources in
        let* relation =
          eval_relation_from_relation clause_db source_sources (Db_source clause_db) relation [ clause ]
        in
        apply relation rest
      | Not [ Pattern (e_term, a_term, v_term) ] :: rest ->
        let outer_binding_vars = relation.attrs |> List.map (fun var -> var, Result_entity 0) in
        Query.ensure_not_has_outer_binding
          ~value_to_string:edn_string_of_value
          outer_binding_vars
          [ Pattern (e_term, a_term, v_term) ];
        let* excluded = relation_of_pattern db default_source [ e_term; a_term; v_term ] in
        let* relation = anti_join relation excluded in
        apply relation rest
      | SourceNot (source_name, [ Pattern (e_term, a_term, v_term) ]) :: rest ->
        let outer_binding_vars = relation.attrs |> List.map (fun var -> var, Result_entity 0) in
        Query.ensure_not_has_outer_binding
          ~value_to_string:edn_string_of_value
          outer_binding_vars
          [ Pattern (e_term, a_term, v_term) ];
        let* excluded = relation_of_pattern db (source db sources source_name) [ e_term; a_term; v_term ] in
        let* relation = anti_join relation excluded in
        apply relation rest
      | NotJoin (vars, clauses) :: rest ->
        let projected = project_relation vars relation in
        let* excluded = eval_relation_from_relation db sources default_source projected clauses in
        let excluded = project_relation vars excluded in
        let* relation = anti_join relation excluded in
        apply relation rest
      | SourceNotJoin (source_name, vars, clauses) :: rest ->
        let clause_db = source_db db sources source_name in
        let source_sources = sources_with_root_default db sources in
        let projected = project_relation vars relation in
        let* excluded =
          eval_relation_from_relation clause_db source_sources (Db_source clause_db) projected clauses
        in
        let excluded = project_relation vars excluded in
        let* relation = anti_join relation excluded in
        apply relation rest
      | _ -> None
    in
    match relation_of_same_entity_patterns db default_source clauses with
    | Some relation -> Some relation
    | None -> apply { attrs = []; rows = [ [| |] ]; lookup_vars = []; unique_rows = true } clauses

  (* Negation checks which variables are bound and not-join limits their
     scope. Keep the input columns in the relation in both cases. *)
  let rec negation_uses_input binding = function
    | (Not _ | SourceNot _ | NotJoin _ | SourceNotJoin _) as clause ->
      List.exists (fun var -> List.mem_assoc var binding) (Query.vars_of_clause clause)
    | SourceClause (_, clause) -> negation_uses_input binding clause
    | _ -> false

  let eval_relation_rows db sources rules bindings clauses =
    let default_source = source db sources "$" in
    match rules, bindings, relation_only_clauses clauses with
    | [], [ [] ], true ->
      eval_relation_from_empty db sources default_source clauses
      |> Option.map (fun relation -> relation.attrs, relation.rows, relation.unique_rows)
    | [], [ binding ], true when not (List.exists (negation_uses_input binding) clauses) ->
      let clauses = List.map (bound_relation_clause binding) clauses in
      eval_relation_from_empty db sources default_source clauses
      |> Option.map (fun relation -> relation.attrs, relation.rows, relation.unique_rows)
    | _ -> None

  let eval_relation_clauses ?(allow_initial_bindings = false) db sources default_source bindings clauses =
    match bindings with
    | [ [] ] ->
      eval_relation_from_empty db sources default_source clauses
      |> Option.map relation_bindings
    | _ when allow_initial_bindings ->
      let single_binding =
        match bindings with
        | [ binding ] when not (List.exists (negation_uses_input binding) clauses) -> Some binding
        | _ -> None
      in
      let pattern_relation relation source original =
        let visible = visible_positions original in
        let terms =
          match single_binding with
          | None -> visible
          | Some row ->
            List.mapi (fun i term ->
              if i = 1 then bound_attr_pattern_term row term else bound_pattern_term row term) visible
        in
        let* next =
          match relation_of_pattern_with_bindings db source (relation_bindings relation) terms with
          | Some relation -> Some relation
          | None -> relation_of_pattern db source terms
        in
        (* Only the last occurrence supplies a column, but upstream derives
           lookup roles from all positions before a multi-row join. *)
        if single_binding = None && visible != original then
          Some { next with lookup_vars = relation_lookup_vars_of_source source original }
        else Some next
      in
      let rec apply relation clauses =
        Query_timeout.check ();
        match clauses with
        | [] -> Some (relation_bindings relation)
        | _ when relation.rows = [] -> Some []
        | Pattern (e_term, a_term, v_term) :: rest ->
          let terms = [ e_term; a_term; v_term ] in
          let prefer_eavt_probe =
            match single_binding, e_term, v_term with
            | None, QVar e_var, _ when List.mem e_var relation.attrs ->
              (match v_term with
               | QVar v_var -> not (List.mem v_var relation.attrs)
               | _ -> true)
            | _ -> false
          in
          let probe =
            if prefer_eavt_probe then stream_join_pattern db default_source relation terms else None
          in
          let* joined =
            match probe with
            | Some next -> Some next
            | None ->
              let* next = pattern_relation relation default_source terms in
              Some (hash_join relation next)
          in
          apply joined rest
        | PatternTx (e_term, a_term, v_term, tx_term) :: rest ->
          let* next = pattern_relation relation default_source [ e_term; a_term; v_term; tx_term ] in
          apply (hash_join relation next) rest
        | PatternTxOp (e_term, a_term, v_term, tx_term, op_term) :: rest ->
          let* next = pattern_relation relation default_source [ e_term; a_term; v_term; tx_term; op_term ] in
          apply (hash_join relation next) rest
        | SourcePattern (source_name, e_term, a_term, v_term) :: rest ->
          let source = source db sources source_name in
          let* next = pattern_relation relation source [ e_term; a_term; v_term ] in
          apply (hash_join relation next) rest
        | SourcePatternTx (source_name, e_term, a_term, v_term, tx_term) :: rest ->
          let source = source db sources source_name in
          let* next = pattern_relation relation source [ e_term; a_term; v_term; tx_term ] in
          apply (hash_join relation next) rest
        | SourcePatternTxOp (source_name, e_term, a_term, v_term, tx_term, op_term) :: rest ->
          let source = source db sources source_name in
          let* next = pattern_relation relation source [ e_term; a_term; v_term; tx_term; op_term ] in
          apply (hash_join relation next) rest
        | SourceRelationPattern (source_name, terms) :: rest ->
          let terms =
            match single_binding with
            | Some binding -> List.map (bound_pattern_term binding) terms
            | None -> terms
          in
          let* next = relation_of_source_relation_pattern db sources source_name terms in
          apply (hash_join relation next) rest
        | ComparisonPredicate (predicate, left_term, right_term) :: rest ->
          let left_term, right_term =
            match single_binding with
            | Some binding -> bound_pattern_term binding left_term, bound_pattern_term binding right_term
            | None -> left_term, right_term
          in
          apply (filter_relation_comparison db relation predicate left_term right_term) rest
        | EqualityPredicate (predicate, terms) :: rest ->
          let terms =
            match single_binding with
            | Some binding -> List.map (bound_pattern_term binding) terms
            | None -> terms
          in
          apply (filter_relation_equality db relation predicate terms) rest
        | ArithmeticValue (op, terms, output_var) :: rest ->
          let terms =
            match single_binding with
            | Some binding -> List.map (bound_pattern_term binding) terms
            | None -> terms
          in
          let* relation = apply_relation_arithmetic db relation op terms output_var in
          apply relation rest
        | SourceClause (source_name, clause) :: rest ->
          let clause_db = source_db db sources source_name in
          let source_sources = sources_with_root_default db sources in
          let clause =
            match single_binding with
            | Some binding -> bound_relation_clause binding clause
            | None -> clause
          in
          let* relation =
            eval_relation_from_relation clause_db source_sources (Db_source clause_db) relation [ clause ]
          in
          apply relation rest
        | Not [ Pattern (e_term, a_term, v_term) ] :: rest ->
          let outer_binding_vars = relation.attrs |> List.map (fun var -> var, Result_entity 0) in
          Query.ensure_not_has_outer_binding
            ~value_to_string:edn_string_of_value
            outer_binding_vars
            [ Pattern (e_term, a_term, v_term) ];
          let* excluded = relation_of_pattern db default_source [ e_term; a_term; v_term ] in
          let* relation = anti_join relation excluded in
          apply relation rest
        | SourceNot (source_name, [ Pattern (e_term, a_term, v_term) ]) :: rest ->
          let outer_binding_vars = relation.attrs |> List.map (fun var -> var, Result_entity 0) in
          Query.ensure_not_has_outer_binding
            ~value_to_string:edn_string_of_value
            outer_binding_vars
            [ Pattern (e_term, a_term, v_term) ];
          let* excluded = relation_of_pattern db (source db sources source_name) [ e_term; a_term; v_term ] in
          let* relation = anti_join relation excluded in
          apply relation rest
        | NotJoin (vars, clauses) :: rest ->
          let projected = project_relation vars relation in
          let* excluded = eval_relation_from_relation db sources default_source projected clauses in
          let excluded = project_relation vars excluded in
          let* relation = anti_join relation excluded in
          apply relation rest
        | SourceNotJoin (source_name, vars, clauses) :: rest ->
          let clause_db = source_db db sources source_name in
          let source_sources = sources_with_root_default db sources in
          let projected = project_relation vars relation in
          let* excluded =
            eval_relation_from_relation clause_db source_sources (Db_source clause_db) projected clauses
          in
          let excluded = project_relation vars excluded in
          let* relation = anti_join relation excluded in
          apply relation rest
        | _ -> None
      in
      let* initial_relation =
        match single_binding with
        | Some _ -> Some { attrs = []; rows = [ [| |] ]; lookup_vars = []; unique_rows = true }
        | None -> relation_of_bindings bindings
      in
      let* bindings = apply initial_relation clauses in
      (match single_binding with
       | Some binding -> Some (List.filter_map (fun result -> merge_binding db result binding) bindings)
       | None -> Some bindings)
    | _ -> None
  
  let merge_projected_binding db vars outer_binding inner_binding =
    vars
    |> List.fold_left
         (fun binding var ->
           match binding with
           | None -> None
           | Some binding ->
             (match List.assoc_opt var inner_binding with
              | Some value -> bind_var db var value binding
              | None -> Some binding))
         (Some outer_binding)
  
  (* Linear transitive-closure rules of the shape
     [(name ?p ?c) [?c :attr ?p]] / [(name ?p ?c) [?t :attr ?p] (name ?t ?c)]
     ("?p is an ancestor of ?c along :attr") are evaluated by graph reachability
     over the attr's aevt slice instead of per-binding rule expansion.
     Each query_rule is one body alternative; the closure shape is exactly one
     base candidate plus one linear-recursive candidate over the same attr. *)
  let closure_literal_attr = function
    | QAttr attr -> Some attr
    | QValue (Keyword attr | String attr | Symbol attr) -> Some attr
    | _ -> None
  
  let transitive_closure_attr (candidates : query_rule list) =
    let base_attr (rule : query_rule) =
      match rule.rule_params, rule.rule_body with
      | [ p_param; c_param ], [ Pattern (QVar e, a, QVar v) ] ->
        if e = c_param && v = p_param then
          closure_literal_attr a
        else
          None
      | _ -> None
    in
    let recursive_candidate attr (rule : query_rule) =
      match rule.rule_params, rule.rule_body with
      | [ p_param; c_param ], [ Pattern (QVar t, a, QVar v); Rule (name, [ QVar t2; QVar c2 ]) ] ->
        name = rule.rule_name
        && v = p_param
        && c2 = c_param
        && t = t2
        && t <> p_param
        && t <> c_param
        && closure_literal_attr a = Some attr
      | _ -> false
    in
    match candidates with
    | [ first; second ] ->
      (match base_attr first, base_attr second with
       | Some attr, None -> if recursive_candidate attr second then Some attr else None
       | None, Some attr -> if recursive_candidate attr first then Some attr else None
       | _ -> None)
    | _ -> None
  
  let closure_eid_of_value = function
    | Ref eid -> Some eid
    | Int64 eid -> (try Some (Int64.to_int eid) with _ -> None)
    | _ -> None
  
  let closure_eid_of_result = function
    | Result_entity eid -> Some eid
    | Result_value v -> closure_eid_of_value v
    | _ -> None
  
  (* value equality for closure node keys: Ref i and Int64 i address the same
     node, mirroring values_compare_equal_fast. *)
  let closure_value_eq left right =
    match left, right with
    | Ref l, Int64 r -> Int64.of_int l = r
    | Int64 l, Ref r -> l = Int64.of_int r
    | _ -> left = right
  
  let closure_value_of_result = function
    | Result_entity eid -> Some (Ref eid)
    | Result_value v -> Some v
    | Result_attr attr -> Some (Keyword attr)
    | _ -> None
  
  let table_get tbl key =
    match Hashtbl.find_opt tbl key with
    | Some values -> values
    | None -> []
  
  let closure_index_empty () : Query.closure_index =
    { up = Hashtbl.create 64
    ; down = Hashtbl.create 64
    ; leaf_up = Hashtbl.create 16
    ; leaf_down = Hashtbl.create 16
    ; anc = Hashtbl.create 64
    ; desc = Hashtbl.create 64
    }
  
  let closure_index_build (source_context : Query.source_context) source_db attr =
    let index = closure_index_empty () in
    let record_datom datom =
      match closure_eid_of_value datom.v with
      | Some parent ->
        Hashtbl.replace index.up datom.e (datom.v :: table_get index.up datom.e);
        Hashtbl.replace index.down parent (datom.e :: table_get index.down parent)
      | None ->
        Hashtbl.replace index.leaf_up datom.e (datom.v :: table_get index.leaf_up datom.e);
        Hashtbl.replace index.leaf_down datom.v (datom.e :: table_get index.leaf_down datom.v)
    in
    if
      source_db.duplicate_datoms = []
      && Option.is_none source_db.filter_pred
      && not (query_evaluator_context.is_reverse_ref attr)
    then (
      let b = { e = 0; a = attr; v = Nil; tx = 0; added = true } in
      let a_cmp left_d right_d = Util.compare_attr left_d.a right_d.a in
      Query_timeout.iter_range ~from_:b ~to_:b ~cmp:a_cmp record_datom source_db.aevt_index)
    else
      source_context.pattern_datoms source_db QWildcard (QAttr attr) QWildcard None
      |> Seq.iter record_datom;
    index
  
  let closure_index callables source_name source_context source_db attr =
    match callables.Query.closure_cache with
    | Some cache ->
      (match Hashtbl.find_opt cache.closures (source_name, attr) with
       | Some index -> index
       | None ->
         let index = closure_index_build source_context source_db attr in
         Hashtbl.replace cache.closures (source_name, attr) index;
         index)
    | None -> closure_index_build source_context source_db attr
  
  (* All parent values reachable from child c through up-edges, raw datom v
     forms (Ref/Int64/other), memoized per child. *)
  let rec closure_ancestors (index : Query.closure_index) child =
    match Hashtbl.find_opt index.anc child with
    | Some values -> values
    | None ->
      let seen_nodes = Hashtbl.create 16
      and seen_values = Hashtbl.create 16 in
      let add_value values value =
        if not (Hashtbl.mem seen_values value) then (
          Hashtbl.replace seen_values value ();
          value :: values)
        else
          values
      in
      let acc = ref [] in
      let push value = acc := add_value !acc value in
      let rec visit eid =
        Query_timeout.poll ();
        List.iter
          (fun value ->
            push value;
            match closure_eid_of_value value with
            | Some parent when not (Hashtbl.mem seen_nodes parent) ->
              Hashtbl.replace seen_nodes parent ();
              (match Hashtbl.find_opt index.anc parent with
               | Some cached -> List.iter push cached
               | None -> visit parent)
            | _ -> ())
          (table_get index.up eid);
        List.iter push (table_get index.leaf_up eid)
      in
      visit child;
      let values = !acc in
      Hashtbl.replace index.anc child values;
      values
  
  (* All child eids reachable from a parent eid through down-edges, memoized
     per parent. *)
  and closure_descendants (index : Query.closure_index) parent =
    match Hashtbl.find_opt index.desc parent with
    | Some children -> children
    | None ->
      let seen = Hashtbl.create 16 in
      let rec visit eid =
        Query_timeout.poll ();
        List.iter
          (fun child ->
            if not (Hashtbl.mem seen child) then (
              Hashtbl.replace seen child ();
              match Hashtbl.find_opt index.desc child with
              | Some cached -> List.iter (fun c -> Hashtbl.replace seen c ()) cached
              | None -> visit child))
          (table_get index.down eid)
      in
      visit parent;
      let children = Hashtbl.fold (fun child () acc -> child :: acc) seen [] in
      Hashtbl.replace index.desc parent children;
      children
  
  (* Children of a non-entity parent value plus all their descendants. *)
  and closure_descendants_of_leaf (index : Query.closure_index) parent =
    let seen = Hashtbl.create 16 in
    table_get index.leaf_down parent
    |> List.iter (fun child ->
      if not (Hashtbl.mem seen child) then (
        Hashtbl.replace seen child ();
        List.iter (fun c -> Hashtbl.replace seen c ()) (closure_descendants index child)));
    Hashtbl.fold (fun child () acc -> child :: acc) seen []
  
  (* A closure candidate set evaluated as graph reachability; returns outer
     bindings for the matched (p, c) pairs.  None when arity does not fit —
     the caller falls back to normal evaluation. *)
  let eval_closure_invocation db callables source_name source_context source_db bindings attr (rule : query_rule) terms =
    match terms, rule.rule_params with
    | [ p_term; c_term ], [ p_param; c_param ] ->
      let index = closure_index callables source_name source_context source_db attr in
      Some
        (
         let p_result = eval_query_term db bindings p_term
         and c_result = eval_query_term db bindings c_term in
         let emit rule_binding =
           match propagate_rule_binding db bindings rule_binding rule terms with
           | Some binding -> [ binding ]
           | None -> []
         in
         (match p_result, c_result with
          | Some p_res, Some c_res ->
            (match closure_eid_of_result c_res with
             | Some c ->
               (match closure_value_of_result p_res with
                | Some p_value ->
                  if List.exists (closure_value_eq p_value) (closure_ancestors index c) then
                    emit [ p_param, p_res; c_param, c_res ]
                  else
                    []
                | None -> [])
             | None -> [])
          | Some p_res, None ->
            let children =
              match closure_eid_of_result p_res, p_res with
              | Some parent, _ -> closure_descendants index parent
              | None, Result_value value -> closure_descendants_of_leaf index value
              | None, Result_attr attr -> closure_descendants_of_leaf index (Keyword attr)
              | _ -> []
            in
            List.concat_map
              (fun c -> emit [ p_param, p_res; c_param, Result_entity c ])
              children
          | None, Some c_res ->
            (match closure_eid_of_result c_res with
             | Some c ->
               List.concat_map
                 (fun p_value -> emit [ p_param, Query.result_of_ref (Result_value p_value); c_param, c_res ])
                 (closure_ancestors index c)
             | None -> [])
          | None, None ->
            let children =
              Hashtbl.fold (fun c _ acc -> c :: acc) index.up []
              @ Hashtbl.fold (fun c _ acc -> c :: acc) index.leaf_up []
              |> List.sort_uniq compare
            in
            List.concat_map
              (fun c ->
                List.concat_map
                  (fun p_value -> emit [ p_param, Query.result_of_ref (Result_value p_value); c_param, Result_entity c ])
                  (closure_ancestors index c))
              children))
    | _ -> None
  
  let rec eval_clauses
      ?(active_rules = [])
      ?(callables = empty_query_callables)
      ?default_source
      db
      sources
      rules
      bindings
      clauses =
    Query_timeout.check ();
    let default_source = Option.value default_source ~default:(source db sources "$") in
    let eval_sequential bindings = function
      | [] -> bindings
      | clause :: rest ->
        let bindings = eval_clause_for_bindings
          ~active_rules ~callables ~default_source db sources rules bindings clause in
        eval_clauses ~active_rules ~callables ~default_source db sources rules bindings rest
    in
    (* Loop-invariant pure clauses: a deterministic *Value clause whose input
       terms only reference vars already bound in the (single) seed binding
       produces the same extension for every row — evaluate it once on the
       seed instead of once per row. Only pure string/identity transforms
       qualify; printing, random and user-callable clauses are excluded. *)
    let hoistable_clause_io = function
      | IdentityValue (term, out)
      | StringLowerCaseValue (term, out)
      | StringUpperCaseValue (term, out)
      | StringCapitalizeValue (term, out)
      | StringReverseValue (term, out)
      | StringTrimValue (term, out)
      | StringTrimLeftValue (term, out)
      | StringTrimRightValue (term, out)
      | StringTrimNewlineValue (term, out) -> Some ([ term ], out)
      | _ -> None
    in
    let hoist_constant_clauses seed clauses =
      let rec walk seed kept = function
        | [] -> [ seed ], List.rev kept
        | clause :: rest ->
          (match hoistable_clause_io clause with
           | Some (input_terms, output_var) ->
             let seed_vars = List.map fst seed in
             if
               output_var <> "_"
               && not (List.mem output_var seed_vars)
               && List.for_all
                    (fun var -> List.mem var seed_vars)
                    (Query.vars_of_query_terms input_terms)
             then
               (match
                  eval_clause ~active_rules ~callables ~default_source db sources rules seed clause
                with
                | [ extended ] -> walk extended kept rest
                | [] -> [], []
                | _ -> walk seed (clause :: kept) rest)
             else
               walk seed (clause :: kept) rest
           | None -> walk seed (clause :: kept) rest)
      in
      walk seed [] clauses
    in
    let bindings, clauses =
      match bindings with
      | [ seed ] -> hoist_constant_clauses seed clauses
      | _ -> bindings, clauses
    in
    match bindings, clauses with
    | [], _ -> []
    | _, [] -> bindings
    | _ ->
    let suffix_relation_is_selective_for_binding seed suffix_clauses =
      suffix_clauses
      |> List.exists (function
        | Pattern (e_term, QAttr _, v_term)
        | SourcePattern (_, e_term, QAttr _, v_term)
        | PatternTx (e_term, QAttr _, v_term, _)
        | SourcePatternTx (_, e_term, QAttr _, v_term, _)
        | PatternTxOp (e_term, QAttr _, v_term, _, _)
        | SourcePatternTxOp (_, e_term, QAttr _, v_term, _, _) ->
          query_term_is_ground (bound_pattern_term seed e_term)
          || query_term_is_ground (bound_pattern_term seed v_term)
        | _ -> false)
    in
    let suffix_relation_binds_unbound_invocation seed terms suffix_clauses =
      let unbound_vars =
        Query.vars_of_query_terms terms
        |> List.filter (fun var -> not (List.mem_assoc var seed))
      in
      let bound_vars = suffix_relation_bound_vars suffix_clauses in
      List.exists (fun var -> List.mem var bound_vars) unbound_vars
    in
    (* Binding a rule's outputs early can change the scope of negation,
       suppress exceptions or skip effects, including in nested rules. *)
    let rec reorderable visited = function
      | (Pattern _ | PatternTx _ | PatternTxOp _
        | SourcePattern _ | SourcePatternTx _ | SourcePatternTxOp _
        | SourceRelationPattern _) as clause -> not (clause_has_lookup_ref clause)
      | StringBuildValue _ | ContainsValue _ -> true
      | Or branches -> List.for_all (List.for_all (reorderable visited)) branches
      | Rule (name, terms) ->
        let arity = List.length terms in
        let key = name, arity in
        let candidates = Query.matching_rules rules name arity in
        not (List.mem key visited)
        && candidates <> []
        && not (List.exists (function QLookupRef _ -> true | _ -> false) terms)
        && (Option.is_some (transitive_closure_attr candidates)
            || List.for_all (fun rule ->
                 List.for_all (reorderable (key :: visited)) rule.rule_body) candidates)
      | clause -> Option.is_some (hoistable_clause_io clause)
    in
    (* A join may resolve a stored value to an entity ID but must still
       project the first binding. Only move shared, unbound variables
       across a rule when both sides produce entity IDs in every branch. *)
    let rec binds_entity visited src var clauses =
      match List.find_opt (fun clause -> List.mem var (Query.vars_of_clause clause)) clauses with
      | Some (Or branches) -> List.for_all (binds_entity visited src var) branches
      | Some (Rule (name, terms)) ->
        let arity = List.length terms in
        let key = name, arity in
        let candidates = Query.matching_rules rules name arity in
        (match transitive_closure_attr candidates, terms, src with
         | Some attr, [_; child], Db_source source_db ->
           child = QVar var || is_ref_attr source_db attr
         | _ ->
           not (List.mem key visited)
           && candidates <> []
           && List.for_all (fun rule ->
                List.for_all2 (fun param term ->
                  term <> QVar var || binds_entity (key :: visited) src param rule.rule_body)
                  rule.rule_params terms) candidates)
      | Some clause ->
        (match pattern_parts db sources src clause with
         | Some (source, terms) -> List.mem_assoc var (relation_lookup_vars_of_source source terms)
         | None -> false)
      | None -> false
    in
    let can_move_before seed src earlier later =
      let earlier_vars = List.concat_map Query.vars_of_clause earlier in
      List.concat_map Query.vars_of_clause later
      |> List.for_all (fun var ->
        List.mem_assoc var seed || not (List.mem var earlier_vars)
        || (binds_entity [] src var earlier && binds_entity [] default_source var later))
    in
    let split_bound_suffix seed rest =
      let prefix, suffix = split_suffix_relation_prefix rest in
      let rec walk bound count = function
        | [] -> prefix, suffix
        | (ComparisonPredicate _ as clause) :: tail ->
          if List.for_all (fun var -> List.mem var bound) (Query.vars_of_clause clause) then
            walk bound (count + 1) tail
          else
            List.take count prefix, List.drop count rest
        | clause :: tail ->
          walk (Query.vars_of_clause clause @ bound) (count + 1) tail
      in
      walk (List.map fst seed) 0 prefix
    in
    let eval_rule_with_suffix_relation_context
        ~closure_only
        seed
        rule_db
        rule_sources
        rule_default_source
        source_name
        name
        terms
        rest =
      let suffix_prefix, suffix_rest = split_bound_suffix seed rest in
      let candidates = Query.matching_rules rules name (List.length terms) in
      let is_closure = Option.is_some (transitive_closure_attr candidates) in
      let key_active =
        is_closure
        && List.mem (rule_call_key rule_db source_name name seed terms) active_rules
      in
      let suffix_safe =
        is_closure || List.for_all rule_safe_for_suffix_relation_context candidates
      in
      if suffix_prefix = []
         || candidates = []
         || key_active
         || (closure_only && not is_closure)
         || ((not is_closure) && List.exists rule_is_recursive candidates)
         || List.exists clause_has_lookup_ref suffix_prefix
         || not (suffix_relation_is_selective_for_binding seed suffix_prefix)
         || not (suffix_relation_binds_unbound_invocation seed terms suffix_prefix)
         || not (reorderable [] (Rule (name, terms)))
         || not (can_move_before seed rule_default_source [Rule (name, terms)] suffix_prefix)
      then
        None
      else
        match
          eval_relation_clauses
            ~allow_initial_bindings:(seed <> [])
            db
            sources
            default_source
            bindings
            suffix_prefix
        with
        | None -> None
        | Some _ when (not suffix_safe)
                      && source_has_malformed_lookup_ref_value_for_rules rule_db rule_default_source candidates ->
          None
        | Some [] -> Some []
        | Some context_bindings ->
          (match
             eval_nonrecursive_rule_for_bindings
               ~active_rules
               ~callables
               ~default_source:rule_default_source
               rule_db
               rule_sources
               rules
               context_bindings
               source_name
               name
               terms
           with
           | None -> None
           | Some rule_bindings ->
             Some
               (eval_clauses
                  ~active_rules
                  ~callables
                  ~default_source
                  db
                  sources
                  rules
                  rule_bindings
                  suffix_rest))
    in
    let term_is_ground_with ground_vars = function
      | QVar var -> List.mem var ground_vars
      | QWildcard -> false
      | _ -> true
    in
    let rec clause_simple_positive_info visited ground_vars = function
      | Pattern (e_term, a_term, v_term) as clause ->
        if clause_has_lookup_ref clause then
          None
        else
          let selective =
            match a_term with
            | QAttr _ ->
              term_is_ground_with ground_vars e_term
              || term_is_ground_with ground_vars v_term
            | _ -> false
          in
          Some (selective, Query.vars_of_query_terms [ e_term; a_term; v_term ])
      | Rule (rname, rterms) ->
        if List.exists (function QLookupRef _ -> true | _ -> false) rterms then
          None
        else
          let arity = List.length rterms in
          let candidates = Query.matching_rules rules rname arity in
          if candidates = [] then
            None
          else if Option.is_some (transitive_closure_attr candidates) then
            let selective = List.exists (term_is_ground_with ground_vars) rterms in
            Some (selective, Query.vars_of_query_terms rterms)
          else if List.exists rule_is_recursive candidates || List.mem (rname, arity) visited then
            None
          else
            let visited' = (rname, arity) :: visited in
            let candidate_info rule =
              if List.length rule.rule_params <> arity then
                None
              else
                let param_ground =
                  List.fold_left2
                    (fun acc param term ->
                      if term_is_ground_with ground_vars term then param :: acc else acc)
                    []
                    rule.rule_params
                    rterms
                in
                match body_simple_positive_info visited' param_ground rule.rule_body with
                | None -> None
                | Some (body_sel, body_vars) ->
                  let bound_invocation_vars =
                    List.fold_left2
                      (fun acc param term ->
                        match term with
                        | QVar var
                          when List.mem param body_vars || List.mem param param_ground ->
                          var :: acc
                        | _ -> acc)
                      []
                      rule.rule_params
                      rterms
                    |> List.sort_uniq compare
                  in
                  Some (body_sel, bound_invocation_vars)
            in
            let rec collect_candidates acc = function
              | [] ->
                (match acc with
                 | [] -> None
                 | (first_sel, first_vars) :: rest ->
                   let all_sel = first_sel && List.for_all fst rest in
                   let common_vars =
                     List.filter
                       (fun v -> List.for_all (fun (_, vs) -> List.mem v vs) rest)
                       first_vars
                   in
                   Some (all_sel, common_vars))
              | rule :: rest ->
                (match candidate_info rule with
                 | None -> None
                 | Some info -> collect_candidates (info :: acc) rest)
            in
            collect_candidates [] candidates
      | Or branches ->
        (match branches with
         | [] -> None
         | _ ->
           let rec collect_branches acc = function
             | [] ->
               (match acc with
                | [] -> None
                | (first_sel, first_free) :: rest ->
                  if List.for_all (fun (_, free) -> free = first_free) rest then
                    Some (first_sel && List.for_all fst rest, first_free)
                  else
                    None)
             | [] :: _ -> None
             | branch :: rest ->
               (match body_simple_positive_info visited ground_vars branch with
                | None -> None
                | Some (b_sel, b_vars) ->
                  let free_vars =
                    List.filter (fun v -> not (List.mem v ground_vars)) b_vars
                    |> List.sort_uniq compare
                  in
                  collect_branches ((b_sel, free_vars) :: acc) rest)
           in
           collect_branches [] branches)
      | _ -> None
    and body_simple_positive_info visited ground_vars body =
      let rec walk sel vars = function
        | [] -> Some (sel, List.sort_uniq compare vars)
        | clause :: rest ->
          (match clause_simple_positive_info visited ground_vars clause with
           | None -> None
           | Some (c_sel, c_vars) -> walk (sel || c_sel) (c_vars @ vars) rest)
      in
      walk false [] body
    in
    let eval_rule_with_selective_clause_context seed leading_clause name terms rest =
      let ground_vars = List.map fst seed in
      let candidates = Query.matching_rules rules name (List.length terms) in
      let unbound_leading_vars =
        Query.vars_of_query_terms terms
        |> List.filter (fun v -> not (List.mem v ground_vars))
      in
      let leading_already_simple_selective =
        match clause_simple_positive_info [] ground_vars leading_clause with
        | Some (true, _) -> true
        | _ -> false
      in
      if candidates = []
         || List.exists rule_is_recursive candidates
         || unbound_leading_vars = []
         || leading_already_simple_selective
         || not (reorderable [] leading_clause)
      then
        None
      else
        let rec find_selective before = function
          | [] -> None
          | clause :: after ->
            (match clause_simple_positive_info [] ground_vars clause with
             | Some (true, c_vars)
               when List.exists (fun v -> List.mem v c_vars) unbound_leading_vars ->
               Some (List.rev before, clause, after)
             | _ ->
               (match clause with
                | Rule _ | Pattern _ | Or _ when reorderable [] clause ->
                  find_selective (clause :: before) after
                | _ -> None))
        in
        match find_selective [] rest with
        | None -> None
        | Some (before_sel, sel_clause, _)
          when not (can_move_before seed default_source (leading_clause :: before_sel) [sel_clause]) ->
          None
        | Some (before_sel, sel_clause, after_sel) ->
          let skipped_rules =
            leading_clause :: before_sel
            |> List.concat_map (function
              | Rule (rname, rterms) -> Query.matching_rules rules rname (List.length rterms)
              | _ -> [])
          in
          let suffix_safe = List.for_all rule_safe_for_suffix_relation_context skipped_rules in
          (* A possible malformed lookup is a reason to preserve evaluation
             order. Only matching an actual entity term can report the error. *)
          if not suffix_safe
             && source_has_malformed_lookup_ref_value_for_rules db default_source skipped_rules
          then
            None
          else
            let context_bindings =
              eval_clauses ~active_rules ~callables ~default_source db sources rules bindings [ sel_clause ]
            in
            Some
              (eval_clauses
                 ~active_rules
                 ~callables
                 ~default_source
                 db
                 sources
                 rules
                 context_bindings
                 (leading_clause :: before_sel @ after_sel))
    in
    match active_rules, query_callables_empty callables, rules, bindings with
    | [], true, _ :: _, [ binding ]
      when clauses_have_impossible_rule db sources default_source rules binding clauses
           && List.for_all (function Rule _ as clause -> reorderable [] clause | _ -> true) clauses ->
      []
    | _ ->
      let relation_bindings =
        match eval_relation_clauses db sources default_source bindings clauses with
        | Some bindings -> Some bindings
        | None
          when active_rules = []
               && query_callables_empty callables
               && rules = []
               && relation_only_clauses clauses
               && relation_has_comparison clauses ->
          eval_relation_clauses
            ~allow_initial_bindings:true
            db
            sources
            default_source
            bindings
            clauses
        | None -> None
      in
      (match active_rules, query_callables_empty callables, rules, relation_bindings with
       | [], true, [], Some bindings -> bindings
       | _ ->
      let relation_prefix, rest = split_relation_prefix clauses in
      (match
         query_callables_empty callables, bindings, clauses, relation_prefix, rest
       with
       | true, [ seed ], ((Rule (name, terms) as leading_clause) :: rule_rest), [], _ ->
         (match
            eval_rule_with_suffix_relation_context
              ~closure_only:(active_rules <> [])
              seed
              db
              sources
              default_source
              ""
              name
              terms
              rule_rest
          with
          | Some bindings -> bindings
          | None ->
            if active_rules = [] then
              (match eval_rule_with_selective_clause_context seed leading_clause name terms rule_rest with
               | Some bindings -> bindings
               | None -> eval_sequential bindings clauses)
            else
              eval_sequential bindings clauses)
       | true, [ seed ], (SourceRule (source_name, name, terms) :: rule_rest), [], _ ->
         let rule_db = source_db db sources source_name in
         let source_sources = sources_with_root_default db sources in
         (match
            eval_rule_with_suffix_relation_context
              ~closure_only:(active_rules <> [])
              seed
              rule_db
              source_sources
              (Db_source rule_db)
              source_name
              name
              terms
              rule_rest
          with
          | Some bindings -> bindings
          | None -> eval_sequential bindings clauses)
       | true, _ :: _ :: _, (Rule (name, terms) :: rest), _, _ ->
         (match
            eval_nonrecursive_rule_for_bindings
              ~active_rules
              ~callables
              ~default_source
              db
              sources
              rules
              bindings
              ""
              name
              terms
          with
          | Some rule_bindings ->
            eval_clauses
              ~active_rules
              ~callables
              ~default_source
              db
              sources
              rules
              rule_bindings
              rest
          | None ->
            eval_sequential bindings clauses)
       | true, _ :: _ :: _, (SourceRule (source_name, name, terms) :: rest), _, _ ->
         let rule_db = source_db db sources source_name in
         let source_sources = sources_with_root_default db sources in
         (match
            eval_nonrecursive_rule_for_bindings
              ~active_rules
              ~callables
              ~default_source:(Db_source rule_db)
              rule_db
              source_sources
              rules
              bindings
              source_name
              name
              terms
          with
          | Some rule_bindings ->
            eval_clauses
              ~active_rules
              ~callables
              ~default_source
              db
              sources
              rules
              rule_bindings
              rest
          | None ->
            eval_sequential bindings clauses)
       | true, _ :: _ :: _, (SourceClause (source_name, clause) :: rest), _, _ ->
         let clause_db = source_db db sources source_name in
         let source_sources = sources_with_root_default db sources in
         let clause_bindings =
           eval_projected_clauses_for_bindings
             ~active_rules
             ~callables
             ~default_source:(Db_source clause_db)
             clause_db
             source_sources
             rules
             bindings
             [ clause ]
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules clause_bindings rest
       | true, _ :: _ :: _, (Or branches :: rest), _, _ ->
         ensure_or_branch_vars_match (representative_binding bindings) branches;
         let branch_bindings =
           branches
           |> List.concat_map (fun branch ->
             eval_projected_clauses_for_bindings
               ~active_rules
               ~callables
               ~default_source
               db
               sources
               rules
               bindings
               branch)
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules branch_bindings rest
       | true, _ :: _ :: _, (SourceOr (source_name, branches) :: rest), _, _ ->
         let clause_db = source_db db sources source_name in
         let sources = sources_with_root_default db sources in
         ensure_or_branch_vars_match (representative_binding bindings) branches;
         let branch_bindings =
           branches
           |> List.concat_map (fun branch ->
             eval_projected_clauses_for_bindings
               ~active_rules
               ~callables
               ~default_source:(Db_source clause_db)
               clause_db
               sources
               rules
               bindings
               branch)
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules branch_bindings rest
       | true, _ :: _ :: _, (OrJoin (vars, branches) :: rest), _, _ ->
         ensure_or_join_branches_cover_listed_vars (representative_binding bindings) vars branches;
         let branch_bindings =
           eval_or_join_branches_for_bindings
             ~active_rules
             ~callables
             ~default_source
             db
             sources
             rules
             bindings
             vars
             branches
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules branch_bindings rest
       | true, _ :: _ :: _, (SourceOrJoin (source_name, vars, branches) :: rest), _, _ ->
         let clause_db = source_db db sources source_name in
         let source_sources = sources_with_root_default db sources in
         ensure_or_join_branches_cover_listed_vars (representative_binding bindings) vars branches;
         let branch_bindings =
           eval_or_join_branches_for_bindings
             ~active_rules
             ~callables
             ~default_source:(Db_source clause_db)
             clause_db
             source_sources
             rules
             bindings
             vars
             branches
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules branch_bindings rest
       | true, _ :: _ :: _, (OrJoinRequired (required_vars, vars, branches) :: rest), _, _ ->
         let clause_string = query_or_join_clause_string required_vars vars branches in
         ensure_join_vars_bound_in_clause_for_bindings bindings required_vars clause_string;
         ensure_or_join_branches_cover_listed_vars (representative_binding bindings) vars branches;
         let project_vars = required_vars @ vars |> List.sort_uniq compare in
         let branch_bindings =
           eval_or_join_branches_for_bindings
             ~active_rules
             ~callables
             ~default_source
             db
             sources
             rules
             bindings
             project_vars
             branches
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules branch_bindings rest
       | true, _ :: _ :: _, (SourceOrJoinRequired (source_name, required_vars, vars, branches) :: rest), _, _ ->
         let clause_db = source_db db sources source_name in
         let source_sources = sources_with_root_default db sources in
         let clause_string = query_or_join_clause_string required_vars vars branches in
         ensure_join_vars_bound_in_clause_for_bindings bindings required_vars clause_string;
         ensure_or_join_branches_cover_listed_vars (representative_binding bindings) vars branches;
         let project_vars = required_vars @ vars |> List.sort_uniq compare in
         let branch_bindings =
           eval_or_join_branches_for_bindings
             ~active_rules
             ~callables
             ~default_source:(Db_source clause_db)
             clause_db
             source_sources
             rules
             bindings
             project_vars
             branches
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules branch_bindings rest
       | true, _ :: _ :: _, (NotJoin (vars, clauses) :: rest), _, _ ->
         ensure_join_vars_bound_for_bindings bindings vars;
         let filtered_bindings =
           eval_not_join_clauses_for_bindings
             ~active_rules
             ~callables
             ~default_source
             db
             sources
             rules
             bindings
             vars
             clauses
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules filtered_bindings rest
       | true, _ :: _ :: _, (SourceNotJoin (source_name, vars, clauses) :: rest), _, _ ->
         let clause_db = source_db db sources source_name in
         let source_sources = sources_with_root_default db sources in
         ensure_join_vars_bound_for_bindings bindings vars;
         let filtered_bindings =
           eval_not_join_clauses_for_bindings
             ~active_rules
             ~callables
             ~default_source:(Db_source clause_db)
             clause_db
             source_sources
             rules
             bindings
             vars
             clauses
         in
         eval_clauses ~active_rules ~callables ~default_source db sources rules filtered_bindings rest
       | true, [ [] ], _, _ :: _, _ ->
         (match eval_relation_clauses db sources default_source bindings relation_prefix with
          | Some prefix_bindings ->
            eval_clauses
              ~active_rules
              ~callables
              ~default_source
              db
              sources
              rules
              prefix_bindings
              rest
          | None ->
            eval_sequential bindings clauses)
       | true, _ :: _, _, _ :: _, _
         when (match bindings with
               | [ _ ] when active_rules <> [] ->
                 relation_prefix_has_multiple_clauses relation_prefix
                 || relation_prefix_uses_bound_lookup_key db sources default_source bindings relation_prefix
                 || relation_prefix_uses_bound_attr_key bindings relation_prefix
                 || relation_prefix_uses_bound_value_key bindings relation_prefix
               | [ _ ] ->
                 relation_rest_starts_source_clause rest
                 || relation_prefix_uses_bound_equality bindings relation_prefix
                 || relation_prefix_uses_bound_value_key bindings relation_prefix
               | _ :: _ :: _ ->
                 relation_prefix_is_independent bindings relation_prefix
                 || relation_prefix_uses_bound_lookup_key db sources default_source bindings relation_prefix
                 || relation_prefix_uses_bound_attr_key bindings relation_prefix
                 || relation_prefix_uses_bound_value_key bindings relation_prefix
               | _ -> false) ->
         (match
            eval_relation_clauses
              ~allow_initial_bindings:true
              db
              sources
              default_source
              bindings
              relation_prefix
          with
          | Some prefix_bindings ->
            eval_clauses
              ~active_rules
              ~callables
              ~default_source
              db
              sources
              rules
              prefix_bindings
              rest
          | None ->
            eval_sequential bindings clauses)
       | _ ->
         eval_sequential bindings clauses))
  
  and rule_binding_extends db initial_binding rule_binding =
    List.for_all
      (fun (var, value) ->
        match List.assoc_opt var rule_binding with
        | None -> false
        | Some bound -> Option.is_some (bind_var db var value [ var, bound ]))
      initial_binding
  
  and rule_is_recursive rule =
    List.exists (Query.clause_calls_rule rule.rule_name) rule.rule_body

  and db_pattern_has_no_match db source terms =
    match source, terms with
    | Db_source _, QValue value :: _ when malformed_lookup_ref_value value -> false
    | Db_source source_db, [ e_term; QAttr attr; QValue (String _ as value) ]
      when is_ref_attr source_db attr ->
      let source_context = query_source_context db in
      source_context.pattern_datoms source_db e_term (QAttr attr) QWildcard None
      |> Seq.exists (fun datom -> query_evaluator_context.compare_value datom.v value = 0)
      |> not
    | Db_source source_db, [ e_term; QAttr attr; QValue (String _ as value); tx_term ]
      when is_ref_attr source_db attr ->
      let source_context = query_source_context db in
      source_context.pattern_datoms source_db e_term (QAttr attr) QWildcard (Some tx_term)
      |> Seq.exists (fun datom -> query_evaluator_context.compare_value datom.v value = 0)
      |> not
    | Db_source source_db, [ e_term; a_term; v_term ] ->
      let source_context = query_source_context db in
      (try
         source_context.pattern_datoms source_db e_term a_term v_term None
         |> Seq.uncons
         |> Option.is_none
       with Invalid_argument _ -> false)
    | Db_source source_db, [ e_term; a_term; v_term; tx_term ] ->
      let source_context = query_source_context db in
      (try
         source_context.pattern_datoms source_db e_term a_term v_term (Some tx_term)
         |> Seq.uncons
         |> Option.is_none
       with Invalid_argument _ -> false)
    | _ -> false

  and bound_rule_clause_has_no_match db sources default_source binding = function
    (* Substituting a shared value into every occurrence can constrain
       a column that does not supply the projected binding. *)
    | clause when (match pattern_parts db sources default_source clause with
                   | Some (_, terms) -> not (pattern_vars_unique terms)
                   | None -> false) -> false
    | Pattern (e_term, a_term, v_term) ->
      db_pattern_has_no_match
        db
        default_source
        [ bound_pattern_term binding e_term
        ; bound_attr_pattern_term binding a_term
        ; bound_pattern_term binding v_term
        ]
    | PatternTx (e_term, a_term, v_term, tx_term) ->
      db_pattern_has_no_match
        db
        default_source
        [ bound_pattern_term binding e_term
        ; bound_attr_pattern_term binding a_term
        ; bound_pattern_term binding v_term
        ; bound_pattern_term binding tx_term
        ]
    | SourcePattern (source_name, e_term, a_term, v_term) ->
      db_pattern_has_no_match
        db
        (source db sources source_name)
        [ bound_pattern_term binding e_term
        ; bound_attr_pattern_term binding a_term
        ; bound_pattern_term binding v_term
        ]
    | SourcePatternTx (source_name, e_term, a_term, v_term, tx_term) ->
      db_pattern_has_no_match
        db
        (source db sources source_name)
        [ bound_pattern_term binding e_term
        ; bound_attr_pattern_term binding a_term
        ; bound_pattern_term binding v_term
        ; bound_pattern_term binding tx_term
        ]
    | ContainsValue (collection_term, _) ->
      (match bound_pattern_term binding collection_term with
       | QValue (Map _ | Set _ | List _ | Vector _ | Tuple _) -> false
       | QValue _ -> true
       | _ -> false)
    | _ -> false

  and rule_body_has_no_match db sources default_source binding rule =
    List.exists
      (bound_rule_clause_has_no_match db sources default_source binding)
      rule.rule_body

  and rule_candidate_has_no_match db sources default_source binding rule terms =
    match rule_invocation_binding db binding rule terms with
    | None -> true
    | Some rule_binding -> rule_body_has_no_match db sources default_source rule_binding rule

  and ref_rule_name = function
    | "has-ref" | "page-ref" | "parent" -> true
    | _ -> false

  (* Recursive ref rules (e.g. (parent ?t ?c) inside parent's own body) are
     expanded repeatedly by this static no-match precheck.  visited marks the
     rules already under expansion; a revisit means the call could still match
     deeper, so the precheck conservatively returns false ("can't prove no
     match") instead of recursing forever. *)
  and ref_rule_body_has_no_match db sources default_source rules binding visited rule =
    rule.rule_body
    |> List.exists (function
      | Rule (name, terms) when ref_rule_name name ->
        rule_clause_has_no_match ~visited db sources default_source rules binding (Rule (name, terms))
      | SourceRule (source_name, name, terms) when ref_rule_name name ->
        rule_clause_has_no_match ~visited db sources default_source rules binding (SourceRule (source_name, name, terms))
      | clause -> bound_rule_clause_has_no_match db sources default_source binding clause)

  and ref_rule_candidate_has_no_match db sources default_source rules binding visited rule terms =
    match rule_invocation_binding db binding rule terms with
    | None -> true
    | Some rule_binding ->
      if Hashtbl.mem visited (rule.rule_name, List.length rule.rule_params) then
        false
      else (
        Hashtbl.replace visited (rule.rule_name, List.length rule.rule_params) ();
        ref_rule_body_has_no_match db sources default_source rules rule_binding visited rule)

  and rule_clause_has_no_match ?(visited = Hashtbl.create 4) db sources default_source rules binding = function
    | Rule (name, terms) ->
      matching_rules_for_invocation rules name terms
      |> List.for_all (fun rule ->
        if ref_rule_name name then
          ref_rule_candidate_has_no_match db sources default_source rules binding visited rule terms
        else
          rule_candidate_has_no_match db sources default_source binding rule terms)
    | SourceRule (source_name, name, terms) ->
      let rule_db = source_db db sources source_name in
      let source_sources = sources_with_root_default db sources in
      matching_rules_for_invocation rules name terms
      |> List.for_all (fun rule ->
        if ref_rule_name name then
          ref_rule_candidate_has_no_match rule_db source_sources (Db_source rule_db) rules binding visited rule terms
        else
          rule_candidate_has_no_match rule_db source_sources (Db_source rule_db) binding rule terms)
    | _ -> false

  and clauses_have_impossible_rule db sources default_source rules binding clauses =
    let visited = Hashtbl.create 4 in
    List.exists
      (rule_clause_has_no_match ~visited db sources default_source rules binding)
      clauses

  and binding_key vars binding =
    let rec collect acc = function
      | [] -> Some (List.rev acc)
      | var :: rest ->
        (match List.assoc_opt var binding with
         | Some value -> collect (relation_join_key_value value :: acc) rest
         | None -> None)
    in
    collect [] vars

  and binding_join_key db vars binding =
    let rec collect acc = function
      | [] -> Some (List.rev acc)
      | var :: rest ->
        (match List.assoc_opt var binding with
         | Some value -> collect (relation_join_key_value_for_lookup db value :: acc) rest
         | None -> None)
    in
    collect [] vars

  and query_result_has_structural_key = function
    | Result_db _ | Result_pull _ -> false
    | Result_attr _
    | Result_entity _
    | Result_value _ ->
      true

  and binding_has_structural_key binding =
    List.for_all (fun (_var, value) -> query_result_has_structural_key value) binding

  and unique_projected_bindings bindings =
    if List.for_all binding_has_structural_key bindings then (
      let seen = Hashtbl.create (List.length bindings) in
      let rec collect acc = function
        | [] -> List.rev acc
        | binding :: rest ->
          if Hashtbl.mem seen binding then
            collect acc rest
          else (
            Hashtbl.add seen binding ();
            collect (binding :: acc) rest)
      in
      collect [] bindings)
    else
      bindings

  and grouped_bindings_by_join_key db vars bindings =
    let grouped = Hashtbl.create (List.length bindings) in
    let unkeyed = ref [] in
    bindings
    |> List.iter (fun binding ->
      match binding_join_key db vars binding with
      | None -> unkeyed := binding :: !unkeyed
      | Some key ->
        let existing = Option.value (Hashtbl.find_opt grouped key) ~default:[] in
        Hashtbl.replace grouped key (binding :: existing));
    grouped, List.rev !unkeyed

  and bound_join_vars vars outer_bindings =
    match outer_bindings with
    | [] -> []
    | first :: rest ->
      List.filter
        (fun var ->
          List.mem_assoc var first
          && List.for_all (fun binding -> List.mem_assoc var binding) rest)
        vars

  and bindings_for_projected_join_key db join_vars grouped unkeyed all_bindings binding =
    if join_vars = [] then
      all_bindings
    else
      match binding_join_key db join_vars binding with
      | None -> all_bindings
      | Some key ->
        (match Hashtbl.find_opt grouped key with
         | Some bindings ->
           if unkeyed = [] then List.rev bindings else List.rev_append bindings unkeyed
         | None -> unkeyed)

  and merge_projected_bindings db vars outer_bindings inner_bindings =
    let join_vars = bound_join_vars vars outer_bindings in
    if join_vars = [] then
      outer_bindings
      |> List.concat_map (fun outer_binding ->
        inner_bindings |> List.filter_map (merge_projected_binding db vars outer_binding))
    else
      let grouped_inner_bindings, unkeyed =
        grouped_bindings_by_join_key db join_vars inner_bindings
      in
      outer_bindings
      |> List.concat_map (fun outer_binding ->
        bindings_for_projected_join_key
          db
          join_vars
          grouped_inner_bindings
          unkeyed
          inner_bindings
          outer_binding
        |> List.filter_map (merge_projected_binding db vars outer_binding))

  and binding_has_projected_match db vars join_vars grouped_projected_bindings unkeyed projected_bindings binding =
    bindings_for_projected_join_key
      db
      join_vars
      grouped_projected_bindings
      unkeyed
      projected_bindings
      binding
    |> List.exists (fun projected_binding ->
      Option.is_some (merge_projected_binding db vars binding projected_binding))

  and exclude_projected_bindings db vars outer_bindings projected_bindings =
    let join_vars = bound_join_vars vars outer_bindings in
    if join_vars = [] then
      outer_bindings
      |> List.filter (fun outer_binding ->
        not
          (List.exists
             (fun projected_binding ->
               Option.is_some (merge_projected_binding db vars outer_binding projected_binding))
             projected_bindings))
    else
      let grouped_projected_bindings, unkeyed =
        grouped_bindings_by_join_key db join_vars projected_bindings
      in
      outer_bindings
      |> List.filter (fun outer_binding ->
        not
          (binding_has_projected_match
             db
             vars
             join_vars
             grouped_projected_bindings
             unkeyed
             projected_bindings
             outer_binding))

  and eval_or_join_branches_for_bindings
      ~active_rules
      ~callables
      ~default_source
      db
      sources
      rules
      bindings
      vars
      branches =
    let projected_bindings =
      bindings
      |> List.map (project_binding vars)
      |> unique_projected_bindings
    in
    branches
    |> List.concat_map (fun branch ->
      eval_projected_clauses_for_bindings
        ~active_rules
        ~callables
        ~default_source
        db
        sources
        rules
        projected_bindings
        branch)
    |> merge_projected_bindings db vars bindings

  and ensure_join_vars_bound_for_bindings bindings vars =
    bindings
    |> List.iter (fun binding -> ensure_join_vars_bound binding vars)

  and ensure_join_vars_bound_in_clause_for_bindings bindings vars clause_string =
    bindings
    |> List.iter (fun binding ->
      ensure_join_vars_bound_in_clause binding vars clause_string)

  and eval_clause_for_bindings
      ~active_rules ~callables ~default_source db sources rules bindings clause =
    if bindings = [] then [] else
    let pattern = match clause with
      | Pattern (e, a, v) -> Some (default_source, [e; a; v])
      | PatternTx (e, a, v, tx) -> Some (default_source, [e; a; v; tx])
      | PatternTxOp (e, a, v, tx, op) -> Some (default_source, [e; a; v; tx; op])
      | SourcePattern (name, e, a, v) -> Some (source db sources name, [e; a; v])
      | SourcePatternTx (name, e, a, v, tx) -> Some (source db sources name, [e; a; v; tx])
      | SourcePatternTxOp (name, e, a, v, tx, op) -> Some (source db sources name, [e; a; v; tx; op])
      | _ -> None in
    match pattern with
    | Some (source, terms) ->
      let context_db = match source with Db_source source_db -> source_db | Relation_source _ -> db in
      let context = query_source_context context_db in
      List.concat_map (fun binding -> Query.match_query_source_pattern context db source binding terms) bindings
    | None ->
      let batch_predicate clause_db evaluate =
        let match_context = query_match_context clause_db in
        let context = {query_evaluator_context with
          match_context = (fun _ -> match_context);
          result_resolution_context = (fun _ -> match_context.result_resolution_context)} in
        List.concat_map (evaluate context clause_db) bindings
      in
      (match clause with
       | EqualityPredicate (predicate, terms) ->
         batch_predicate db (fun context db binding ->
           Query_eval.eval_equality_predicate_clause context db binding predicate terms)
       | Missing (entity, attr) ->
         batch_predicate (query_source_db default_source) (fun context db binding ->
           Query_eval.eval_missing_clause context db binding entity attr)
       | SourceMissing (name, entity, attr) ->
         batch_predicate (source_db db sources name) (fun context db binding ->
           Query_eval.eval_missing_clause context db binding entity attr)
       | ValuePredicate (predicate, term) ->
         batch_predicate db (fun context db binding ->
           Query_eval.eval_type_predicate_clause context db binding predicate term)
       | _ -> List.concat_map
           (fun binding -> eval_clause ~active_rules ~callables ~default_source db sources rules binding clause)
           bindings)

  and eval_projected_clauses_for_bindings
      ~active_rules
      ~callables
      ~default_source
      db
      sources
      rules
      bindings
      clauses =
    if not (relation_only_clauses clauses) then
      eval_clauses ~active_rules ~callables ~default_source db sources rules bindings clauses
    else
    (* A branch whose first clause binds its entity term in every row
       resolves as bounded index probes per row; materializing the whole
       attr into a relation and joining is strictly more work. *)
    let bound_e_first_pattern =
      match clauses with
      | Pattern (QVar e_var, _, _) :: _ ->
        List.for_all (fun binding -> List.mem_assoc e_var binding) bindings
      | _ -> false
    in
    if bound_e_first_pattern then
      match clauses with
      | [] -> bindings
      | clause :: rest ->
        let bindings = eval_clause_for_bindings
          ~active_rules ~callables ~default_source db sources rules bindings clause in
        eval_clauses ~active_rules ~callables ~default_source db sources rules bindings rest
    else
      (match eval_relation_clauses ~allow_initial_bindings:true db sources default_source bindings clauses with
       | Some bindings -> bindings
       | None -> eval_clauses ~active_rules ~callables ~default_source db sources rules bindings clauses)

  and eval_not_join_clauses_for_bindings
      ~active_rules
      ~callables
      ~default_source
      db
      sources
      rules
      bindings
      vars
      clauses =
    let projected_bindings =
      bindings
      |> List.map (project_binding vars)
      |> unique_projected_bindings
    in
    eval_projected_clauses_for_bindings
      ~active_rules
      ~callables
      ~default_source
      db
      sources
      rules
      projected_bindings
      clauses
    |> exclude_projected_bindings db vars bindings
  
  and grouped_rule_pairs pairs =
    match pairs with
    | [] -> [], None
    | (_, first_rule_binding) :: _ ->
      let vars = first_rule_binding |> List.map fst |> List.sort_uniq compare in
      if vars = [] then
        vars, None
      else
        let grouped = Hashtbl.create (List.length pairs) in
        pairs
        |> List.iter (fun ((_, initial_rule_binding) as pair) ->
          match binding_key vars initial_rule_binding with
          | None -> ()
          | Some key ->
            let pairs = Option.value (Hashtbl.find_opt grouped key) ~default:[] in
            Hashtbl.replace grouped key (pair :: pairs));
        vars, Some grouped
  
  and matching_rule_pairs vars grouped pairs rule_binding =
    match grouped with
    | None -> pairs
    | Some grouped ->
      (match binding_key vars rule_binding with
       | None -> []
       | Some key -> Option.value (Hashtbl.find_opt grouped key) ~default:[])
  
  and eval_nonrecursive_rule_for_bindings
      ~active_rules
      ~callables
      ~default_source
      db
      sources
      rules
      bindings
      source_name
      name
      terms =
    let candidates = matching_rules_for_invocation rules name terms in
    if List.exists rule_is_recursive candidates then
      match candidates, transitive_closure_attr candidates with
      | first :: _, Some attr
        when not (List.exists
          (fun binding -> List.mem (rule_call_key db source_name name binding terms) active_rules)
          bindings) ->
        let vars = Query.vars_of_query_terms terms in
        let projected = bindings |> List.map (project_binding vars) |> unique_projected_bindings in
        let results = List.concat_map (fun binding ->
          Option.value
            (eval_closure_invocation db callables source_name (query_source_context db) db binding attr first terms)
            ~default:[]) projected in
        Some (merge_projected_bindings db vars bindings results)
      | _ -> None
    else
      let active_rule_keys =
        lazy
          (bindings
           |> List.map (fun binding -> rule_call_key db source_name name binding terms)
           |> List.sort_uniq compare)
      in
      let results =
        candidates
        |> List.concat_map (fun rule ->
          let precheck_rule_body =
            match bindings with
            | [ _ ] -> true
            | _ -> false
          in
          let pairs =
            bindings
            |> List.filter_map (fun outer_binding ->
              match rule_invocation_binding db outer_binding rule terms with
              | None -> None
              | Some rule_binding ->
                if precheck_rule_body && rule_body_has_no_match db sources default_source rule_binding rule then
                  None
                else
                  Some (outer_binding, rule_binding))
          in
          match pairs with
          | [] -> []
          | _ ->
            let rule_bindings = pairs |> List.map snd |> unique_projected_bindings in
            let batch_has_no_match =
              match rule_bindings with
              | first :: (_ :: _ as rest) ->
                let common_binding =
                  List.filter
                    (fun (var, value) ->
                      List.for_all (fun b -> List.assoc_opt var b = Some value) rest)
                    first
                in
                common_binding <> []
                && rule_body_has_no_match db sources default_source common_binding rule
                (* A varying entity binding still needs lookup validation. *)
                && not (List.exists (List.exists (function
                     | _, Result_value value -> malformed_lookup_ref_value value
                     | _ -> false)) rule_bindings)
              | _ -> false
            in
            if batch_has_no_match then
              []
            else
              let grouped_vars, grouped_pairs = grouped_rule_pairs pairs in
              let active_rules =
                if List.exists Query.has_rule_clause rule.rule_body then
                  Lazy.force active_rule_keys @ active_rules
                else
                  active_rules
              in
              eval_projected_clauses_for_bindings
                ~active_rules
                ~callables
                ~default_source
                db
                sources
                rules
                rule_bindings
                rule.rule_body
              |> fun rule_results ->
              rule_results
              |> List.concat_map (fun rule_binding ->
                matching_rule_pairs grouped_vars grouped_pairs pairs rule_binding
                |> List.filter_map (fun (outer_binding, initial_rule_binding) ->
                  if rule_binding_extends db initial_rule_binding rule_binding then
                    propagate_rule_binding db outer_binding rule_binding rule terms
                  else
                    None)))
      in
      Some results
  
  and query_clause_string clause =
    Query.query_clause_string ~value_to_string:edn_string_of_value clause
  
  and query_or_join_clause_string required_vars vars branches =
    Query.query_or_join_clause_string ~value_to_string:edn_string_of_value required_vars vars branches
  
  and ensure_query_terms_bound bindings terms clause_string =
    Query.ensure_query_terms_bound bindings terms clause_string
  
  and ensure_not_has_outer_binding bindings clauses =
    Query.ensure_not_has_outer_binding ~value_to_string:edn_string_of_value bindings clauses
  
  and ensure_or_branch_vars_match bindings branches =
    Query.ensure_or_branch_vars_match ~value_to_string:edn_string_of_value bindings branches
  
  and ensure_join_vars_bound bindings vars =
    Query.ensure_join_vars_bound bindings vars
  
  and ensure_join_vars_bound_in_clause bindings vars clause_string =
    Query.ensure_join_vars_bound_in_clause bindings vars clause_string
  
  and ensure_or_join_branches_cover_listed_vars bindings vars branches =
    Query.ensure_or_join_branches_cover_listed_vars bindings vars branches
  
  and rule_call_key db source name bindings terms =
    source, name, List.map (eval_query_term db bindings) terms
  
  and matching_rules_for_call active_rules key rules name terms =
    let candidates = matching_rules_for_invocation rules name terms in
    if List.mem key active_rules then
      List.filter (fun rule -> not (List.exists (Query.clause_calls_rule name) rule.rule_body)) candidates
    else
      candidates
  
  and collect_dynamic_query_terms_exn db sources bindings terms =
    Query_timeout.check ();
    Query.collect_dynamic_query_terms_exn (query_match_context db) db sources bindings terms
  
  and eval_dynamic_predicate_clause callables db sources bindings name terms =
    match callable_predicate callables name with
    | Some predicate ->
      if predicate (collect_dynamic_query_terms_exn db sources bindings terms) then [ bindings ] else []
    | None ->
      invalid_arg
        ("Unknown predicate '" ^ name ^ " in " ^ query_clause_string (DynamicPredicate (name, terms)))
  
  and eval_dynamic_function_clause callables db sources bindings name terms output_vars =
    match callable_function callables name with
    | Some f ->
      (match f (collect_dynamic_query_terms_exn db sources bindings terms) with
       | Some outputs ->
         (match bind_relation_row db bindings output_vars outputs with
          | Some bindings -> [ bindings ]
          | None -> [])
       | None -> [])
    | None ->
      invalid_arg
        ("Unknown function '" ^ name ^ " in " ^ query_clause_string (DynamicFunction (name, terms, output_vars)))
  
  and eval_dynamic_function_collection_clause callables db sources bindings name terms output_var =
    match callable_function callables name with
    | Some f ->
      (match f (collect_dynamic_query_terms_exn db sources bindings terms) with
       | Some [ result ] ->
         (match collection_values_of_input db result with
          | Some values ->
            values
            |> List.filter_map (fun value ->
              match bind_var db output_var value bindings with
              | Some bindings -> Some bindings
              | None -> None)
          | None -> [])
       | Some _ -> invalid_arg "dynamic collection function output must return one collection"
       | None -> [])
    | None ->
      invalid_arg
        ( "Unknown function '"
        ^ name
        ^ " in "
        ^ query_clause_string (DynamicFunctionCollection (name, terms, output_var)) )
  
  and eval_dynamic_function_relation_clause callables db sources bindings name terms output_vars =
    match callable_function callables name with
    | Some f ->
      (match f (collect_dynamic_query_terms_exn db sources bindings terms) with
       | Some [ result ] ->
         (match collection_values_of_input db result with
          | Some values ->
            values
            |> List.filter_map (fun value ->
              match row_values_of_input db value with
              | Some row -> bind_relation_row db bindings output_vars row
              | None -> None)
          | None -> [])
       | Some _ -> invalid_arg "dynamic relation function output must return one collection"
       | None -> [])
    | None ->
      invalid_arg
        ( "Unknown function '"
        ^ name
        ^ " in "
        ^ query_clause_string (DynamicFunctionRelation (name, terms, output_vars)) )
  
  and eval_clause
      ?(active_rules = [])
      ?(callables = empty_query_callables)
      ?default_source
      db
      sources
      rules
      bindings
      clause =
    Query_timeout.poll ();
    let default_source = Option.value default_source ~default:(source db sources "$") in
    match clause with
    | Pattern (e_term, a_term, v_term) ->
      match_query_source_pattern db default_source bindings [ e_term; a_term; v_term ]
    | PatternTx (e_term, a_term, v_term, tx_term) ->
      match_query_source_pattern db default_source bindings [ e_term; a_term; v_term; tx_term ]
    | PatternTxOp (e_term, a_term, v_term, tx_term, op_term) ->
      match_query_source_pattern db default_source bindings [ e_term; a_term; v_term; tx_term; op_term ]
    | SourcePattern (source, e_term, a_term, v_term) ->
      match_source_pattern db sources source bindings [ e_term; a_term; v_term ]
    | SourcePatternTx (source, e_term, a_term, v_term, tx_term) ->
      match_source_pattern db sources source bindings [ e_term; a_term; v_term; tx_term ]
    | SourcePatternTxOp (source, e_term, a_term, v_term, tx_term, op_term) ->
      match_source_pattern db sources source bindings [ e_term; a_term; v_term; tx_term; op_term ]
    | SourceRelationPattern (source, terms) ->
      match_relation_source_pattern db sources source bindings terms
    | Missing (entity_term, attr) ->
      eval_missing_clause (query_source_db default_source) bindings entity_term attr
    | SourceMissing (source, entity_term, attr) ->
      eval_missing_clause (source_db db sources source) bindings entity_term attr
    | GetElse (entity_term, attr, default, output_var) ->
      eval_get_else_clause (query_source_db default_source) bindings entity_term attr default output_var
    | SourceGetElse (source, entity_term, attr, default, output_var) ->
      eval_get_else_clause (source_db db sources source) bindings entity_term attr default output_var
    | GetSome (entity_term, attrs, attr_var, value_var) ->
      eval_get_some_clause (query_source_db default_source) bindings entity_term attrs attr_var value_var
    | SourceGetSome (source, entity_term, attrs, attr_var, value_var) ->
      eval_get_some_clause (source_db db sources source) bindings entity_term attrs attr_var value_var
    | GetValue (map_term, key_term, output_var) ->
      eval_get_value_clause db bindings map_term key_term output_var
    | GetDefaultValue (map_term, key_term, default_term, output_var) ->
      eval_get_default_value_clause db bindings map_term key_term default_term output_var
    | CountValue (term, output_var) ->
      eval_count_value_clause db bindings term output_var
    | EmptyValue term ->
      eval_value_predicate_clause db bindings term (value_has_count 0)
    | NotEmptyValue term ->
      eval_value_predicate_clause db bindings term value_is_not_empty
    | ContainsValue (collection_term, key_term) ->
      eval_contains_value_clause db bindings collection_term key_term
    | ValuePredicate (predicate, term) ->
      eval_type_predicate_clause db bindings predicate term
    | NumericPredicate (predicate, term) ->
      ensure_query_terms_bound bindings [ term ] (query_clause_string (NumericPredicate (predicate, term)));
      eval_numeric_predicate_clause db bindings predicate term
    | ComparisonPredicate (predicate, left_term, right_term) ->
      eval_comparison_predicate_clause db bindings predicate left_term right_term
    | ComparisonPredicateN (predicate, terms) ->
      eval_comparison_predicate_n_clause db bindings predicate terms
    | EqualityPredicate (predicate, terms) ->
      eval_equality_predicate_clause db bindings predicate terms
    | ArithmeticValue (op, terms, output_var) ->
      ensure_query_terms_bound bindings terms (query_clause_string (ArithmeticValue (op, terms, output_var)));
      eval_arithmetic_clause db bindings op terms output_var
    | CompareValue (left_term, right_term, output_var) ->
      eval_compare_value_clause db bindings left_term right_term output_var
    | ExtremumValue (op, terms, output_var) ->
      eval_extremum_value_clause db bindings op terms output_var
    | BooleanPredicate (predicate, term) ->
      eval_boolean_predicate_clause db bindings predicate term
    | BooleanNotPredicate term ->
      eval_boolean_not_predicate_clause db bindings term
    | BooleanNotValue (term, output_var) ->
      eval_boolean_not_clause db bindings term output_var
    | IdentityValue (term, output_var) ->
      eval_identity_value_clause db bindings term output_var
    | BooleanAndPredicate terms ->
      eval_boolean_and_predicate_clause db bindings terms
    | BooleanAndValue (terms, output_var) ->
      eval_boolean_and_clause db bindings terms output_var
    | BooleanOrPredicate terms ->
      eval_boolean_or_predicate_clause db bindings terms
    | BooleanOrValue (terms, output_var) ->
      eval_boolean_or_clause db bindings terms output_var
    | RandomValue output_var ->
      eval_random_value_clause db bindings output_var
    | RandomIntValue (bound_term, output_var) ->
      eval_random_int_value_clause db bindings bound_term output_var
    | DifferPredicate terms ->
      eval_differ_predicate_clause db bindings terms
    | IdenticalPredicate (left_term, right_term) ->
      eval_identical_predicate_clause db bindings left_term right_term
    | TypeValue (term, output_var) ->
      eval_type_value_clause db bindings term output_var
    | MetaValue (term, output_var) ->
      eval_meta_value_clause db bindings term output_var
    | NameValue (term, output_var) ->
      eval_name_value_clause db bindings term output_var
    | NamespaceValue (term, output_var) ->
      eval_namespace_value_clause db bindings term output_var
    | KeywordFromName (term, output_var) ->
      eval_keyword_from_name_clause db bindings term output_var
    | KeywordFromNamespaceName (namespace_term, name_term, output_var) ->
      eval_keyword_from_namespace_name_clause db bindings namespace_term name_term output_var
    | StringIncludesValue (left_term, right_term) ->
      eval_string_predicate_clause db bindings left_term right_term string_includes
    | StringStartsWithValue (left_term, right_term) ->
      eval_string_predicate_clause db bindings left_term right_term string_starts_with
    | StringEndsWithValue (left_term, right_term) ->
      eval_string_predicate_clause db bindings left_term right_term string_ends_with
    | StringLowerCaseValue (term, output_var) ->
      eval_string_transform_clause db bindings term output_var String.lowercase_ascii
    | StringUpperCaseValue (term, output_var) ->
      eval_string_transform_clause db bindings term output_var String.uppercase_ascii
    | StringCapitalizeValue (term, output_var) ->
      eval_string_transform_clause db bindings term output_var capitalize_string
    | StringReverseValue (term, output_var) ->
      eval_string_transform_clause db bindings term output_var reverse_string
    | StringTrimValue (term, output_var) ->
      eval_string_transform_clause db bindings term output_var (trim_with is_ascii_whitespace)
    | StringTrimLeftValue (term, output_var) ->
      eval_string_transform_clause db bindings term output_var (trim_left_with is_ascii_whitespace)
    | StringTrimRightValue (term, output_var) ->
      eval_string_transform_clause db bindings term output_var (trim_right_with is_ascii_whitespace)
    | StringTrimNewlineValue (term, output_var) ->
      eval_string_transform_clause db bindings term output_var (trim_right_with is_newline)
    | StringIndexOfValue (value_term, needle_term, output_var) ->
      eval_string_index_clause db bindings value_term needle_term output_var string_index_of
    | StringLastIndexOfValue (value_term, needle_term, output_var) ->
      eval_string_index_clause db bindings value_term needle_term output_var string_last_index_of
    | StringSubstringValue (value_term, start_term, end_term, output_var) ->
      eval_string_substring_clause db bindings value_term start_term end_term output_var
    | StringBuildValue (terms, output_var) ->
      eval_string_build_clause db bindings terms output_var
    | PrintStringValue (terms, output_var) ->
      eval_print_string_clause db bindings terms output_var ~readably:false ~newline:false
    | PrintLineStringValue (terms, output_var) ->
      eval_print_string_clause db bindings terms output_var ~readably:false ~newline:true
    | PrStringValue (terms, output_var) ->
      eval_print_string_clause db bindings terms output_var ~readably:true ~newline:false
    | PrnStringValue (terms, output_var) ->
      eval_print_string_clause db bindings terms output_var ~readably:true ~newline:true
    | StringJoinPlainValue (collection_term, output_var) ->
      eval_string_join_plain_clause db bindings collection_term output_var
    | StringJoinValue (separator_term, collection_term, output_var) ->
      eval_string_join_clause db bindings separator_term collection_term output_var
    | StringReplaceValue (value_term, pattern_term, replacement_term, output_var) ->
      eval_string_replace_clause db bindings value_term pattern_term replacement_term output_var false
    | StringReplaceFirstValue (value_term, pattern_term, replacement_term, output_var) ->
      eval_string_replace_clause db bindings value_term pattern_term replacement_term output_var true
    | StringEscapeValue (value_term, replacement_term, output_var) ->
      eval_string_escape_clause db bindings value_term replacement_term output_var
    | RePatternValue (pattern_term, output_var) ->
      eval_re_pattern_value_clause db bindings pattern_term output_var
    | ReFindValue (pattern_term, value_term, output_var) ->
      eval_regex_string_clause db bindings pattern_term value_term output_var regex_find
    | ReMatchesValue (pattern_term, value_term, output_var) ->
      eval_regex_string_clause db bindings pattern_term value_term output_var regex_matches
    | ReSeqValue (pattern_term, value_term, output_var) ->
      eval_re_seq_value_clause db bindings pattern_term value_term output_var
    | ReFindPredicate (pattern_term, value_term) ->
      eval_regex_predicate_clause db bindings pattern_term value_term regex_find
    | ReMatchesPredicate (pattern_term, value_term) ->
      eval_regex_predicate_clause db bindings pattern_term value_term regex_matches
    | StringBlankValue term ->
      eval_string_blank_clause db bindings term
    | StringSplitValue (value_term, separator_term, output_var) ->
      eval_string_split_clause db bindings value_term separator_term output_var
    | StringSplitLimitValue (value_term, separator_term, limit_term, output_var) ->
      eval_string_split_limit_clause db bindings value_term separator_term limit_term output_var
    | StringSplitLinesValue (value_term, output_var) ->
      eval_string_split_lines_clause db bindings value_term output_var
    | Ground (value, output_var) ->
      eval_ground_result db bindings (Result_value value) output_var
    | GroundCollection (values, output_var) ->
      values
      |> List.concat_map (fun value -> eval_ground_result db bindings (Result_value value) output_var)
    | GroundTuple (values, output_vars) ->
      eval_ground_tuple db bindings values output_vars
    | GroundRelation (rows, output_vars) ->
      rows |> List.concat_map (fun values -> eval_ground_tuple db bindings values output_vars)
    | GroundTerm (term, output_var) ->
      (match eval_query_term db bindings term with
       | Some result -> eval_ground_result db bindings result output_var
       | None -> [])
    | GroundTermCollection (term, output_var) ->
      (match eval_query_term db bindings term with
       | Some result ->
         (match collection_values_of_input db result with
          | Some values -> values |> List.concat_map (fun value -> eval_ground_result db bindings value output_var)
          | None -> [])
       | None -> [])
    | GroundTermTuple (term, output_vars) ->
      (match eval_query_term db bindings term with
       | Some result -> eval_ground_term_tuple db bindings result output_vars
       | None -> [])
    | GroundTermRelation (term, output_vars) ->
      (match eval_query_term db bindings term with
       | Some result -> eval_ground_term_relation db bindings result output_vars
       | None -> [])
    | VectorValue (terms, output_var) ->
      eval_collection_value_clause db bindings terms output_var (fun values -> Vector values)
    | ListValue (terms, output_var) ->
      eval_collection_value_clause db bindings terms output_var (fun values -> List values)
    | SetValue (terms, output_var) ->
      eval_collection_value_clause db bindings terms output_var (fun values -> normalize_value (Set values))
    | HashMapValue (terms, output_var) ->
      eval_hash_map_value_clause db bindings terms output_var
    | ArrayMapValue (terms, output_var) ->
      eval_hash_map_value_clause db bindings terms output_var
    | RangeEndValue (end_term, output_var) ->
      eval_range_end_value_clause db bindings end_term output_var
    | RangeValue (start_term, end_term, output_var) ->
      eval_range_value_clause db bindings start_term end_term output_var
    | RangeStepValue (start_term, end_term, step_term, output_var) ->
      eval_range_step_value_clause db bindings start_term end_term step_term output_var
    | TupleFunction (terms, output_var) ->
      eval_tuple_function db bindings terms output_var
    | UntupleFunction (tuple_term, output_vars) ->
      eval_untuple_function db bindings tuple_term output_vars
    | Predicate (_name, terms, predicate) ->
      if predicate (collect_query_terms_exn db bindings terms) then [ bindings ] else []
    | Function (_name, terms, output_vars, f) ->
      (match f (collect_query_terms_exn db bindings terms) with
       | Some outputs ->
         (match bind_relation_row db bindings output_vars outputs with
          | Some bindings -> [ bindings ]
          | None -> [])
       | None -> [])
    | DynamicPredicate (name, terms) ->
      eval_dynamic_predicate_clause callables db sources bindings name terms
    | DynamicFunction (name, terms, output_vars) ->
      eval_dynamic_function_clause callables db sources bindings name terms output_vars
    | DynamicFunctionCollection (name, terms, output_var) ->
      eval_dynamic_function_collection_clause callables db sources bindings name terms output_var
    | DynamicFunctionRelation (name, terms, output_binding) ->
      eval_dynamic_function_relation_clause callables db sources bindings name terms output_binding
    | SourceClause (source_name, clause) ->
      let clause_db = source_db db sources source_name in
      let sources = sources_with_root_default db sources in
      eval_clause
        ~active_rules
        ~callables
        ~default_source:(Db_source clause_db)
        clause_db
        sources
        rules
        bindings
        clause
    | Not clauses ->
      ensure_not_has_outer_binding bindings clauses;
      (match eval_clauses ~active_rules ~callables ~default_source db sources rules [ bindings ] clauses with
       | [] -> [ bindings ]
       | _ -> [])
    | SourceNot (source, clauses) ->
      let clause_db = source_db db sources source in
      let sources = sources_with_root_default db sources in
      ensure_not_has_outer_binding bindings clauses;
      (match
         eval_clauses
           ~active_rules
           ~callables
           ~default_source:(Db_source clause_db)
           clause_db
           sources
           rules
           [ bindings ]
           clauses
       with
       | [] -> [ bindings ]
       | _ -> [])
    | NotJoin (vars, clauses) ->
      ensure_join_vars_bound bindings vars;
      let projected_binding = project_binding vars bindings in
      (match eval_clauses ~active_rules ~callables ~default_source db sources rules [ projected_binding ] clauses with
       | [] -> [ bindings ]
       | _ -> [])
    | SourceNotJoin (source, vars, clauses) ->
      let clause_db = source_db db sources source in
      let sources = sources_with_root_default db sources in
      ensure_join_vars_bound bindings vars;
      let projected_binding = project_binding vars bindings in
      (match
         eval_clauses
           ~active_rules
           ~callables
           ~default_source:(Db_source clause_db)
           clause_db
           sources
           rules
           [ projected_binding ]
           clauses
       with
       | [] -> [ bindings ]
       | _ -> [])
    | Or branches ->
      ensure_or_branch_vars_match bindings branches;
      List.concat_map
        (fun clauses -> eval_clauses ~active_rules ~callables ~default_source db sources rules [ bindings ] clauses)
        branches
    | SourceOr (source, branches) ->
      let clause_db = source_db db sources source in
      let sources = sources_with_root_default db sources in
      ensure_or_branch_vars_match bindings branches;
      List.concat_map
        (fun clauses ->
           eval_clauses
             ~active_rules
             ~callables
             ~default_source:(Db_source clause_db)
             clause_db
             sources
             rules
             [ bindings ]
             clauses)
        branches
    | OrJoin (vars, branches) ->
      ensure_or_join_branches_cover_listed_vars bindings vars branches;
      let projected_binding = project_binding vars bindings in
      branches
      |> List.concat_map
           (fun clauses ->
              eval_clauses ~active_rules ~callables ~default_source db sources rules [ projected_binding ] clauses)
      |> List.filter_map (merge_projected_binding db vars bindings)
    | SourceOrJoin (source, vars, branches) ->
      let clause_db = source_db db sources source in
      let sources = sources_with_root_default db sources in
      ensure_or_join_branches_cover_listed_vars bindings vars branches;
      let projected_binding = project_binding vars bindings in
      branches
      |> List.concat_map
           (fun clauses ->
              eval_clauses
                ~active_rules
                ~callables
                ~default_source:(Db_source clause_db)
                clause_db
                sources
                rules
                [ projected_binding ]
                clauses)
      |> List.filter_map (merge_projected_binding clause_db vars bindings)
    | OrJoinRequired (required_vars, vars, branches) ->
      ensure_join_vars_bound_in_clause
        bindings
        required_vars
        (query_or_join_clause_string required_vars vars branches);
      ensure_or_join_branches_cover_listed_vars bindings vars branches;
      let projected_binding = project_binding (required_vars @ vars |> List.sort_uniq compare) bindings in
      branches
      |> List.concat_map
           (fun clauses ->
              eval_clauses ~active_rules ~callables ~default_source db sources rules [ projected_binding ] clauses)
      |> List.filter_map (merge_projected_binding db vars bindings)
    | SourceOrJoinRequired (source, required_vars, vars, branches) ->
      let clause_db = source_db db sources source in
      let sources = sources_with_root_default db sources in
      ensure_join_vars_bound_in_clause
        bindings
        required_vars
        (query_or_join_clause_string required_vars vars branches);
      ensure_or_join_branches_cover_listed_vars bindings vars branches;
      let projected_binding = project_binding (required_vars @ vars |> List.sort_uniq compare) bindings in
      branches
      |> List.concat_map
           (fun clauses ->
              eval_clauses
                ~active_rules
                ~callables
                ~default_source:(Db_source clause_db)
                clause_db
                sources
                rules
                [ projected_binding ]
                clauses)
      |> List.filter_map (merge_projected_binding clause_db vars bindings)
    | Rule (name, terms) ->
      let key = rule_call_key db "" name bindings terms in
      let candidates = matching_rules_for_call active_rules key rules name terms in
      (match
         if List.mem key active_rules then
           None
         else
           (match candidates, transitive_closure_attr candidates with
            | first :: _, Some attr ->
              eval_closure_invocation db callables "" (query_source_context db) db bindings attr first terms
            | _ -> None)
       with
       | Some rows -> rows
       | None ->
      candidates
      |> List.concat_map (fun rule ->
        match rule_invocation_binding db bindings rule terms with
        | None -> []
        | Some rule_binding ->
          if rule_body_has_no_match db sources default_source rule_binding rule then
            []
          else
            let rule_callables = rule_invocation_callables callables bindings rule terms in
            eval_clauses
              ~active_rules:(key :: active_rules)
              ~callables:rule_callables
              ~default_source
              db
              sources
              rules
              [ rule_binding ]
              rule.rule_body
            |> List.filter_map (fun rule_binding -> propagate_rule_binding db bindings rule_binding rule terms)))
    | SourceRule (source, name, terms) ->
      let rule_db = source_db db sources source in
      let source_sources = sources_with_root_default db sources in
      let key = rule_call_key rule_db source name bindings terms in
      let candidates = matching_rules_for_call active_rules key rules name terms in
      (match
         if List.mem key active_rules then
           None
         else
           (match candidates, transitive_closure_attr candidates with
            | first :: _, Some attr ->
              eval_closure_invocation rule_db callables source (query_source_context rule_db) rule_db bindings attr first terms
            | _ -> None)
       with
       | Some rows -> rows
       | None ->
      candidates
      |> List.concat_map (fun rule ->
        match rule_invocation_binding rule_db bindings rule terms with
        | None -> []
        | Some rule_binding ->
          if rule_body_has_no_match rule_db source_sources (Db_source rule_db) rule_binding rule then
            []
          else
            let rule_callables = rule_invocation_callables callables bindings rule terms in
            eval_clauses
              ~active_rules:(key :: active_rules)
              ~callables:rule_callables
              ~default_source:(Db_source rule_db)
              rule_db
              source_sources
              rules
              [ rule_binding ]
              rule.rule_body
            |> List.filter_map (fun rule_binding -> propagate_rule_binding rule_db bindings rule_binding rule terms)))
  
end
