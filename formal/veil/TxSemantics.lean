import Veil

/- Run with Veil v4.35.0: copy to the root of a built Veil checkout and run
   `lake env lean TxSemantics.lean` there.

   Core transaction semantics of datascript-ocaml (impl/transact_datoms.ml,
   impl/datascript.ml — both the pure and the index-backed implementations):

   - add: same-fact dedup; cardinality-one replacement; unique conflict
     rejects (modeled as require — the implementation throws, aborting
     the transaction, so no state with a conflict is reachable)
   - retract value / retract attr

   Invariants: cardinality-one attrs hold at most one value per entity;
   unique attrs are injective across entities. -/
veil module TxSemantics

type ent
type val'

-- card-one attrs are modeled as a relation (as the implementation's datom
-- index stores them): single-valuedness is not given by the representation,
-- the transaction logic must enforce it — which is what the invariant checks
relation oneR (e : ent) (v : val')
function uniqVal : ent → val'
function uniqSet : ent → Bool
relation manyR (e : ent) (v : val')

after_init {
  oneR := fun x y => false
  uniqSet := fun x => false
  manyR := fun x y => false
}

-- add to a card-one attr: replacement semantics — the new value displaces
-- any existing one (same-value overwrite collapses into the same update)
action addOne (e : ent) (v : val') {
  oneR := fun x w => if x = e then w = v else oneR x w
}

-- add to a card-many attr: same-fact dedup (a duplicate add is a no-op,
-- modeled by the require — the explorer simply never needs it)
action addMany (e : ent) (v : val') {
  require !(manyR e v)
  manyR e v := true
}

-- add to a unique card-one attr: conflict with a different entity aborts
-- the tx (implementation throws), so only non-conflicting adds happen
action addUniq (e : ent) (v : val') {
  require ∀ x, x ≠ e → !(uniqSet x) ∨ uniqVal x ≠ v
  uniqVal e := v
  uniqSet e := true
}

action retractOne (e : ent) {
  oneR := fun x w => if x = e then false else oneR x w
}

action retractMany (e : ent) (v : val') {
  manyR e v := false
}

action retractUniq (e : ent) {
  uniqSet e := false
}

-- a cardinality-one attr holds at most one value per entity — non-vacuous:
-- it fails if addOne ever leaves the replaced value behind
safety [card_one_single] oneR E V1 ∧ oneR E V2 → V1 = V2
safety [unique_injective] uniqSet X ∧ uniqSet Y ∧ uniqVal X = uniqVal Y → X = Y

#gen_spec

set_option veil.violationIsError false in
#model_check interpreted { ent := Fin 3, val' := Fin 2 } {} (sequential := true)

end TxSemantics
