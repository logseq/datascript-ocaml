type entity_id = int
type attr = string
type tx = int

type entity_ref =
  | Entity_id of entity_id
  | Temp_id of string
  | CurrentTx
  | Ident of string
  | Lookup_ref of attr * value

and value =
  | Nil
  | Int64 of int64
  | Float of float
  | String of string
  | Symbol of string
  | Bool of bool
  | Keyword of string
  | Uuid of string
  | Instant of int64
  | Regex of string
  | Ref of entity_id
  | List of value list
  | Vector of value list
  | Map of (value * value) list
  | Set of value list
  | Tuple of value option list
  | TxRef
  | Ref_to of entity_ref


type cardinality =
  | One
  | Many

type unique =
  | Value
  | Identity

type value_type =
  | RefType
  | TupleType
  | StringType
  | KeywordType
  | NumberType
  | UuidType
  | InstantType

type schema_attr =
  { cardinality : cardinality
  ; unique : unique option
  ; indexed : bool
  ; is_component : bool
  ; no_history : bool
  ; doc : string option
  ; value_type : value_type option
  ; tuple_attrs : attr list option
  ; tuple_types : value_type list option
  }

type schema = (attr * schema_attr) list

type index =
  | Eavt
  | Aevt
  | Avet

type datom =
  { e : entity_id
  ; a : attr
  ; v : value
  ; tx : tx
  ; added : bool
  }

(* Columnar EV storage keeps the canonical fact table vertically partitioned by
   attribute.  Each block is immutable; updates copy only the affected block and
   the small table spine, so unchanged blocks are shared with previous db values.
   Values stay as the semantic variant here: scalar typed-array packing is a
   persistence/layout optimization layered on top of these columns. *)
type columnar_ev_block =
  { mutable cev_entities : entity_id array
  ; mutable cev_values : value array
  ; mutable cev_txs : tx array
  ; mutable cev_added : bool array
  ; cev_rows : int
  ; mutable cev_load : (unit -> columnar_ev_block) option
  ; cev_storage_address : string option
  }

type columnar_av_block =
  { mutable cav_values : value array
  ; mutable cav_entities : entity_id array
  ; mutable cav_txs : tx array
  ; mutable cav_added : bool array
  ; cav_rows : int
  ; mutable cav_load : (unit -> columnar_av_block) option
  ; cav_storage_address : string option
  }

type columnar_attr_table =
  { ct_attr : attr
  ; ct_ev_blocks : columnar_ev_block array
  ; ct_ev_starts : int array
  ; ct_av_blocks : columnar_av_block array option
  ; ct_av_starts : int array option
  ; ct_rows : int
  }

type columnar_store =
  { cs_tables : (attr * columnar_attr_table) list
  ; cs_rows : int
  ; cs_block_size : int
  }

type columnar_index =
  { ci_store : columnar_store
  ; ci_order : index
  }

type serializable_db =
  { serializable_schema : schema
  ; serializable_datoms : datom list
  ; serializable_max_eid : entity_id
  ; serializable_max_tx : tx
  }

type storage_address = string

type columnar_table_storage =
  { storage_table_attr : attr
  ; storage_table_rows : int
  ; storage_table_ev_blocks : storage_address array
  ; storage_table_ev_rows : int array
  ; storage_table_av_blocks : storage_address array option
  ; storage_table_av_rows : int array option
  }

type storage_root =
  { storage_schema : schema
  ; (* cljs datascript's schema map also carries eid -> :db/ident entries
       for every attribute installed through a :db/ident datom; keeping
       them lets the stored root match cljs's payload shape *)
    storage_schema_idents : (entity_id * attr) list
  ; storage_max_eid : entity_id
  ; storage_max_tx : tx
  ; storage_duplicate_datoms : datom list
  ; storage_max_addr : int
  ; storage_block_size : int
  ; storage_columnar_tables : columnar_table_storage list
  }

type storage_payload =
  | Storage_root of storage_root
  | Storage_ev_block of columnar_ev_block
  | Storage_av_block of columnar_av_block
  | Storage_tail of datom list list

type storage =
  { storage_store : (storage_address * storage_payload) list -> unit
  ; storage_restore : storage_address -> storage_payload option
  ; storage_list_addresses : unit -> storage_address list
  ; storage_delete : storage_address list -> unit
  }

type tx_value =
  | One_value of value
  | Many_values of value list
  | One_entity of tx_entity
  | Many_entities of tx_entity list

and tx_entity =
  { db_id : entity_ref option
  ; attrs : (attr * tx_value) list
  }

type tx_op =
  | Add of entity_ref * attr * value
  | Retract of entity_ref * attr * value option
  | RetractEntity of entity_ref
  | RetractAttr of entity_ref * attr
  | CompareAndSet of entity_ref * attr * value option * value
  | Entity of tx_entity
  | Raw_datom of datom
  | InstallTxFn of entity_ref * (db -> value list -> tx_op list)
  | CallIdent of entity_ref * value list

  | Call of (db -> tx_op list)

(* scan memoization entries: the first access serves the lazy index scan
   directly and only records that the scan happened; a repeated access
   materializes and caches the scan, so one-shot first-match consumers
   never pay an eager read they would not have paid upstream. *)
and scan_memo_entry =
  | Scan_observed
  | Scan_cached of datom list
  | Scan_large

and db =
  { db_uid : int
  ; schema : schema
  ; eavt_index : columnar_index
  ; aevt_index : columnar_index
  ; avet_index : columnar_index
  ; aevt_by_attr : (attr, datom list) Hashtbl.t
  ; avet_by_attr : (attr, datom list) Hashtbl.t
  ; eavt_entity_memo : (entity_id, scan_memo_entry) Hashtbl.t
  ; avet_scan_memo : (attr * value, scan_memo_entry) Hashtbl.t
  ; duplicate_datoms : datom list
  ; duplicate_aevt_datoms : datom list
  ; duplicate_avet_datoms : datom list
  ; duplicate_eavt_by_entity : (entity_id, datom list) Hashtbl.t
  ; duplicate_aevt_by_attr : (attr, datom list) Hashtbl.t
  ; duplicate_avet_by_attr : (attr, datom list) Hashtbl.t
  ; max_eid : entity_id
  ; max_datom_e : entity_id
  ; max_tx : tx
  ; filter_pred : (datom -> bool) option
  ; storage_ref : storage option
  ; tx_fns : (entity_id * (db -> value list -> tx_op list)) list
  }

type entity =
  { id : entity_id
  ; db : db
  ; attrs : (attr * tx_value) list
  ; lookup_attr : attr -> tx_value option
  ; materialize_attrs : unit -> (attr * tx_value) list
  }

type pulled_entity =
  { pulled_id : entity_id
  ; pulled_attrs : (pull_key * pulled_value) list
  }

and pull_key = value

and pulled_value =
  | Pulled_scalar of value
  | Pulled_many of pulled_value list
  | Pulled_entity of pulled_entity

type pull_visit =
  | PullVisitAttr of entity_id * attr
  | PullVisitWildcard of entity_id
  | PullVisitReverse of attr * entity_id

type pull_selector =
  | Pull_id
  | Pull_wildcard
  | Pull_attr of attr
  | Pull_attr_default of attr * value
  | Pull_attr_limit of attr * int
  | Pull_attr_unlimited of attr
  | Pull_attr_xform of attr * (pulled_value -> pulled_value)
  | Pull_attr_default_xform of attr * value * (pulled_value -> pulled_value)
  | Pull_ref of attr * pull_selector list
  | Pull_ref_default of attr * pull_selector list * value
  | Pull_ref_limit of attr * pull_selector list * int
  | Pull_ref_unlimited of attr * pull_selector list
  | Pull_ref_xform of attr * pull_selector list * (pulled_value -> pulled_value)
  | Pull_recursive_ref of attr * pull_selector list * int option
  | Pull_reverse_ref of attr * pull_selector list
  | Pull_reverse_ref_default of attr * pull_selector list * value
  | Pull_reverse_ref_limit of attr * pull_selector list * int
  | Pull_reverse_ref_unlimited of attr * pull_selector list
  | Pull_reverse_ref_xform of attr * pull_selector list * (pulled_value -> pulled_value)
  | Pull_as of pull_selector * pull_key

type query_term =
  | QVar of string
  | QEntity of entity_id
  | QIdent of string
  | QLookupRef of attr * value
  | QAttr of attr
  | QValue of value
  | QSource of string
  | QWildcard

type query_result =
  | Result_entity of entity_id
  | Result_attr of attr
  | Result_value of value
  | Result_db of db
  | Result_pull of pulled_entity

type query_source =
  | Db_source of db
  | Relation_source of query_result list list

type value_predicate =
  | NumberValue
  | IntegerValue
  | StringValue
  | BooleanValue
  | KeywordValue

type numeric_predicate =
  | ZeroNumber
  | PositiveNumber
  | NegativeNumber
  | EvenInteger
  | OddInteger

type comparison_predicate =
  | LessThan
  | GreaterThan
  | LessOrEqual
  | GreaterOrEqual

type equality_predicate =
  | EqualValues
  | NotEqualValues

type arithmetic_op =
  | AddNumbers
  | SubtractNumbers
  | MultiplyNumbers
  | DivideNumbers
  | IncrementNumber
  | DecrementNumber
  | QuotientNumbers
  | RemainderNumbers
  | ModuloNumbers

type extremum_op =
  | MinimumValue
  | MaximumValue

type boolean_predicate =
  | TrueValue
  | FalseValue
  | NilValue
  | SomeValue

type query_clause =
  | Pattern of query_term * query_term * query_term
  | PatternTx of query_term * query_term * query_term * query_term
  | PatternTxOp of query_term * query_term * query_term * query_term * query_term
  | SourcePattern of string * query_term * query_term * query_term
  | SourcePatternTx of string * query_term * query_term * query_term * query_term
  | SourcePatternTxOp of string * query_term * query_term * query_term * query_term * query_term
  | SourceRelationPattern of string * query_term list
  | Missing of query_term * query_term
  | SourceMissing of string * query_term * query_term
  | GetElse of query_term * query_term * query_term * string
  | SourceGetElse of string * query_term * query_term * query_term * string
  | GetSome of query_term * query_term list * string * string
  | SourceGetSome of string * query_term * query_term list * string * string
  | GetValue of query_term * query_term * string
  | GetDefaultValue of query_term * query_term * query_term * string
  | CountValue of query_term * string
  | EmptyValue of query_term
  | NotEmptyValue of query_term
  | ContainsValue of query_term * query_term
  | ValuePredicate of value_predicate * query_term
  | NumericPredicate of numeric_predicate * query_term
  | ComparisonPredicate of comparison_predicate * query_term * query_term
  | ComparisonPredicateN of comparison_predicate * query_term list
  | EqualityPredicate of equality_predicate * query_term list
  | ArithmeticValue of arithmetic_op * query_term list * string
  | CompareValue of query_term * query_term * string
  | ExtremumValue of extremum_op * query_term list * string
  | BooleanPredicate of boolean_predicate * query_term
  | BooleanNotPredicate of query_term
  | BooleanNotValue of query_term * string
  | IdentityValue of query_term * string
  | BooleanAndPredicate of query_term list
  | BooleanAndValue of query_term list * string
  | BooleanOrPredicate of query_term list
  | BooleanOrValue of query_term list * string
  | RandomValue of string
  | RandomIntValue of query_term * string
  | DifferPredicate of query_term list
  | IdenticalPredicate of query_term * query_term
  | TypeValue of query_term * string
  | MetaValue of query_term * string
  | NameValue of query_term * string
  | NamespaceValue of query_term * string
  | KeywordFromName of query_term * string
  | KeywordFromNamespaceName of query_term * query_term * string
  | StringIncludesValue of query_term * query_term
  | StringStartsWithValue of query_term * query_term
  | StringEndsWithValue of query_term * query_term
  | StringLowerCaseValue of query_term * string
  | StringUpperCaseValue of query_term * string
  | StringCapitalizeValue of query_term * string
  | StringReverseValue of query_term * string
  | StringTrimValue of query_term * string
  | StringTrimLeftValue of query_term * string
  | StringTrimRightValue of query_term * string
  | StringTrimNewlineValue of query_term * string
  | StringIndexOfValue of query_term * query_term * string
  | StringLastIndexOfValue of query_term * query_term * string
  | StringSubstringValue of query_term * query_term * query_term option * string
  | StringBuildValue of query_term list * string
  | PrintStringValue of query_term list * string
  | PrintLineStringValue of query_term list * string
  | PrStringValue of query_term list * string
  | PrnStringValue of query_term list * string
  | StringJoinPlainValue of query_term * string
  | StringJoinValue of query_term * query_term * string
  | StringReplaceValue of query_term * query_term * query_term * string
  | StringReplaceFirstValue of query_term * query_term * query_term * string
  | StringEscapeValue of query_term * query_term * string
  | RePatternValue of query_term * string
  | ReFindValue of query_term * query_term * string
  | ReMatchesValue of query_term * query_term * string
  | ReSeqValue of query_term * query_term * string
  | ReFindPredicate of query_term * query_term
  | ReMatchesPredicate of query_term * query_term
  | StringBlankValue of query_term
  | StringSplitValue of query_term * query_term * string
  | StringSplitLimitValue of query_term * query_term * query_term * string
  | StringSplitLinesValue of query_term * string
  | Ground of value * string
  | GroundCollection of value list * string
  | GroundTuple of value list * string list
  | GroundRelation of value list list * string list
  | GroundTerm of query_term * string
  | GroundTermCollection of query_term * string
  | GroundTermTuple of query_term * string list
  | GroundTermRelation of query_term * string list
  | VectorValue of query_term list * string
  | ListValue of query_term list * string
  | SetValue of query_term list * string
  | HashMapValue of query_term list * string
  | ArrayMapValue of query_term list * string
  | RangeEndValue of query_term * string
  | RangeValue of query_term * query_term * string
  | RangeStepValue of query_term * query_term * query_term * string
  | TupleFunction of query_term list * string
  | UntupleFunction of query_term * string list
  | Predicate of string * query_term list * (query_result list -> bool)
  | Function of string * query_term list * string list * (query_result list -> query_result list option)
  | DynamicPredicate of string * query_term list
  | DynamicFunction of string * query_term list * string list
  | DynamicFunctionCollection of string * query_term list * string
  | DynamicFunctionRelation of string * query_term list * string list
  | SourceClause of string * query_clause
  | Not of query_clause list
  | SourceNot of string * query_clause list
  | NotJoin of string list * query_clause list
  | SourceNotJoin of string * string list * query_clause list
  | Or of query_clause list list
  | SourceOr of string * query_clause list list
  | OrJoin of string list * query_clause list list
  | SourceOrJoin of string * string list * query_clause list list
  | OrJoinRequired of string list * string list * query_clause list list
  | SourceOrJoinRequired of string * string list * string list * query_clause list list
  | Rule of string * query_term list
  | SourceRule of string * string * query_term list

type query_rule =
  { rule_name : string
  ; rule_params : string list
  ; rule_body : query_clause list
  }

type input_binding =
  | Bind_scalar of string
  | Bind_ignore
  | Bind_collection of input_binding
  | Bind_tuple of input_binding list

exception Query_timeout of string

type query_input =
  | Input_scalar of string * query_result
  | Input_entity_ref of string * entity_ref
  | Input_collection of string * query_result list
  | Input_collection_ignore of query_result list
  | Input_nested_collection of input_binding * query_result list
  | Input_tuple of string list * query_result list
  | Input_relation of string list * query_result list list
  | Input_nested_tuple of input_binding list * query_result list
  | Input_nested_relation of input_binding list * query_result list list
  | Input_predicate of string * (query_result list -> bool)
  | Input_function of string * (query_result list -> query_result list option)
  | Input_aggregate of string * (query_result list -> query_result)
  | Input_rules of query_rule list
  | Input_ignore
  | Input_scalar_decl of string
  | Input_collection_decl of string
  | Input_collection_ignore_decl
  | Input_ignore_decl
  | Input_rules_decl
  | Input_nested_collection_decl of input_binding
  | Input_tuple_decl of string list
  | Input_relation_decl of string list
  | Input_nested_tuple_decl of input_binding list
  | Input_nested_relation_decl of input_binding list
  | Input_source_decl of string
  | Input_timeout_ms of int64

type query_arg =
  | Arg_scalar of query_result
  | Arg_entity_ref of entity_ref
  | Arg_collection of query_result list
  | Arg_tuple of query_result list
  | Arg_relation of query_result list list
  | Arg_predicate of (query_result list -> bool)
  | Arg_function of (query_result list -> query_result list option)
  | Arg_aggregate of (query_result list -> query_result)
  | Arg_rules of query_rule list

type query_form =
  | QueryFormNil
  | QueryFormBool of bool
  | QueryFormInt of int64
  | QueryFormFloat of float
  | QueryFormString of string
  | QueryFormKeyword of string
  | QueryFormSymbol of string
  | QueryFormVector of query_form list
  | QueryFormList of query_form list
  | QueryFormSet of query_form list
  | QueryFormTagged of string * query_form
  | QueryFormMap of (query_form * query_form) list

type aggregate =
  | Count
  | CountDistinct
  | Distinct
  | Sum
  | Avg
  | Median
  | Variance
  | Stddev
  | Min
  | Max
  | MinN of int
  | MaxN of int
  | Rand
  | RandN of int
  | Sample of int
  | MinNVar of string
  | MaxNVar of string
  | RandNVar of string
  | SampleVar of string
  | CustomVar of string
  | Custom of (query_result list -> query_result)

type find_spec =
  | Find_var of string
  | Find_pull of string * pull_selector list
  | Find_pull_form of string * query_form
  | Find_pull_var of string * string
  | Find_pull_source of string * string * pull_selector list
  | Find_pull_source_form of string * string * query_form
  | Find_pull_source_var of string * string * string
  | Find_aggregate of aggregate * query_term list

type query =
  { find : find_spec list
  ; inputs : query_input list
  ; with_vars : string list
  ; rules : query_rule list
  ; where : query_clause list
  }

type query_return =
  | Return_relation
  | Return_collection
  | Return_tuple
  | Return_scalar

type query_return_map =
  | Return_keys of string list
  | Return_syms of string list
  | Return_strs of string list

type query_output =
  | Query_relation of query_result list list
  | Query_collection of query_result list
  | Query_tuple of query_result list option
  | Query_scalar of query_result option
  | Query_relation_maps of (value * query_result) list list
  | Query_tuple_map of (value * query_result) list option

type tx_meta = (attr * value) list

type tx_report =
  { db_before : db
  ; db_after : db
  ; tx_data : datom list
  ; tempids : (string * entity_id) list
  ; tx_meta : tx_meta
  }

(* The Melange stdlib compiles List.concat_map/concat/flatten into recursive
   JS calls whose depth grows with the input (concat_map once per element
   mapped to [], concat/flatten once per sublist), which overflows the JS
   call stack on data-sized lists such as query binding sets. js_of_ocaml
   hits the same wall through the OCaml stdlib: List.remove_assoc is not
   tail-recursive there either, and walking a data-sized assoc list (e.g.
   the tempid order list, one entry per transacted entity) overflows the JS
   call stack where native barely notices. These tail-recursive versions
   keep the exact Stdlib.List semantics on every platform. Declared here so
   the universal `open Datascript_types` (and `open Datascript`) shadows
   them module-wide. *)
module List = struct
  include List

  (* Native OCaml uses tail-modulo-cons without the JS fallback
     accumulator and final reverse copies. *)
  let concat_map f l =
    match Sys.backend_type with
    | Native -> List.concat_map f l
    | Bytecode | Other _ ->
      let rec rev_chunks acc = function
        | [] -> acc
        | x :: xs -> rev_chunks (List.rev_append (f x) acc) xs
      in
      List.rev (rev_chunks [] l)

  let concat l = concat_map (fun x -> x) l
  let flatten = concat

  let remove_assoc x l =
    let rec aux rev_prefix = function
      | [] -> List.rev rev_prefix
      | ((a, _) as pair) :: rest ->
        if a = x then List.rev_append rev_prefix rest else aux (pair :: rev_prefix) rest
    in
    aux [] l
end
