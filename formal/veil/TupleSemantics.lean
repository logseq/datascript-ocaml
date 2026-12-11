import Veil

/- Tuple composite semantics of datascript-ocaml (impl/datascript.ml
   refresh_tuple_attrs_for_source_db), matching upstream DataScript:

   a composite tuple attr over source components ta/tb is materialized
   eagerly on every component write; it exists iff at least one source
   component is present — a partial tuple keeps nil holes, but once the
   last component is retracted the composite datom is retracted too. -/
veil module TupleSemantics

type ent

function caSet : ent → Bool
function cbSet : ent → Bool
function compSet : ent → Bool

after_init {
  caSet := fun x => false
  cbSet := fun x => false
  compSet := fun x => false
}

-- write component a: the composite appears (at least this component present)
action writeCompA (e : ent) {
  caSet e := true
  compSet e := true
}

action writeCompB (e : ent) {
  cbSet e := true
  compSet e := true
}

-- retract a component: the composite survives iff the other component remains
action retractCompA (e : ent) {
  caSet e := false
  compSet e := cbSet e
}

action retractCompB (e : ent) {
  cbSet e := false
  compSet e := caSet e
}

-- the composite datom exists exactly when some source component is present
safety [composite_iff_component] compSet E ↔ (caSet E ∨ cbSet E)

#gen_spec

set_option veil.violationIsError false in
#model_check interpreted { ent := Fin 3 } {} (sequential := true)

end TupleSemantics
