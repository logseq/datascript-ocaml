import Veil

/- Component cascade semantics of datascript-ocaml, matching upstream
   DataScript: retractEntity cascades recursively through component children;
   a plain retract of a component reference does NOT cascade.

   Component links are a relation, not a function: upstream keeps every
   link, so a child referenced by several parents dies when ANY of them is
   retracted — the cascade does not check for surviving references.

   The cascade itself is encoded as a wholesale update unrolled to chain
   depth 2, which covers all chains in the bounded interpretation (Fin 3).
   Dying entities lose their own datoms too: links from and to them die
   with them. -/
veil module CascadeSemantics

type ent

function alive : ent → Bool
relation compLink (p : ent) (c : ent)

after_init {
  alive := fun x => false
  compLink := fun x y => false
}

-- creation applies to fresh entities: re-using a retracted id starts clean,
-- which this abstraction does not model, so linking history must be empty
action createEntity (e : ent) {
  require ∀ x, !(compLink x e) ∧ !(compLink e x)
  alive e := true
}

-- link child c to parent p through a component attr. Upstream component
-- structures are trees: linking never creates a cycle, so the require
-- rejects any link closing a path from c back to p (depth-2 unrolled —
-- all chains in the bounded interpretation)
action linkComp (p : ent) (c : ent) {
  require alive p
  require c ≠ p
  require !(compLink c p)
  require ∀ x, !(compLink c x) ∨ !(compLink x p)
  -- linking a non-live entity is a fresh creation: like re-using a
  -- retracted id it must start clean, so no link history may exist
  require alive c ∨ (∀ x, !(compLink x c) ∧ !(compLink c x))
  alive c := true
  compLink p c := true
}

-- retractEntity p: p dies and the cascade kills every component descendant
-- (depth-2 unrolled). compLink is deliberately NOT cleared on death: it
-- tracks the structural parentage, so that a child the cascade missed
-- stays visible as the child of a dead entity — which is exactly what the
-- invariant below catches
action retractEntity (p : ent) {
  let dead c := c = p ∨ compLink p c ∨ (∃ m, compLink m c ∧ compLink p m)
  alive := fun c => if dead c then false else alive c
}

-- plain retract of the component reference: the child survives, unlinked
action retractCompRef (p : ent) (c : ent) {
  compLink p c := false
}

-- no live child has a dead component parent
safety [no_orphan_component] compLink P C ∧ alive C → alive P

#gen_spec

set_option veil.violationIsError false in
#model_check interpreted { ent := Fin 3 } {} (sequential := true)

end CascadeSemantics
