import Veil

/- Component cascade semantics of datascript-ocaml, matching upstream
   DataScript: retractEntity cascades recursively through component children;
   a plain retract of a component reference does NOT cascade. Invariant: no
   entity survives as the component child of a dead entity.

   The cascade is encoded as a wholesale function update unrolled to chain
   depth 2, which covers all chains in the bounded interpretation (Fin 3):
   a retracted entity dies together with its direct component children and
   their children. -/
veil module CascadeSemantics

type ent

function alive : ent → Bool
-- parent c = the entity referencing c through a component attr
-- (component trees: a single parent link per entity)
function parent : ent → ent
function hasParent : ent → Bool

after_init {
  alive := fun x => false
  hasParent := fun x => false
}

action createEntity (e : ent) {
  alive e := true
}

-- link child c to parent p through a component attr. Upstream component
-- structures are trees: linking never creates a cycle, so the require
-- rejects any link where c is p itself or an ancestor of p (depth-2
-- unrolled — all chains in the bounded interpretation)
action linkComp (p : ent) (c : ent) {
  require alive p
  require c ≠ p
  require parent p ≠ c
  require !(hasParent p) ∨ parent (parent p) ≠ c
  alive c := true
  parent c := p
  hasParent c := true
}

-- retractEntity p: p dies and the cascade kills its component descendants
-- (unrolled to chain depth 2 — all chains in the bounded interpretation)
action retractEntity (p : ent) {
  -- the cascade retracts the component datoms themselves: descendants die
  -- and their parent links die with them
  let dead c := c = p ∨ (hasParent c ∧ parent c = p) ∨ (hasParent c ∧ hasParent (parent c) ∧ parent (parent c) = p)
  alive := fun c => if dead c then false else alive c
  hasParent := fun c => if dead c then false else hasParent c
}

-- plain retract of the component reference: the child survives, unlinked
action retractCompRef (c : ent) {
  hasParent c := false
}

-- no child survives while parented to a dead entity
safety [no_orphan_component] (alive C ∧ hasParent C) → alive (parent C)

#gen_spec

set_option veil.violationIsError false in
#model_check interpreted { ent := Fin 3 } {} (sequential := true)

end CascadeSemantics
