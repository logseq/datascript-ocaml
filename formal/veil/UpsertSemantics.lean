import Veil

/- Upsert semantics of datascript-ocaml (impl/transact.ml), matching upstream
   DataScript retry-with-tempid:

   a write of unique-identity value v on a fresh entity converges onto the
   existing holder of v — the entities merge rather than conflict. Only an
   explicit-id write of v on a different entity is a conflict (the
   implementation throws, aborting the transaction — modeled as require). -/
veil module UpsertSemantics

type ent
type val'

function uniqVal : ent → val'
function uniqSet : ent → Bool

after_init {
  uniqSet := fun x => false
}

-- explicit-id write: conflict with a different holder aborts the tx
action addUniqExplicit (e : ent) (v : val') {
  require ∀ x, x ≠ e → !(uniqSet x) ∨ uniqVal x ≠ v
  uniqVal e := v
  uniqSet e := true
}

-- upsert (tempid/write without a fixed id): a converging write is absorbed
-- by the existing holder — the unique attr itself is unchanged, the rest of
-- the entity merges there. A non-converging write binds a fresh entity.
action upsertUniq (e : ent) (v : val') {
  if ∀ x, !(uniqSet x) ∨ uniqVal x ≠ v then
    uniqVal e := v
    uniqSet e := true
}

-- retract the unique attr entirely
action retractUniq (e : ent) {
  uniqSet e := false
}

safety [unique_injective] uniqSet X ∧ uniqSet Y ∧ uniqVal X = uniqVal Y → X = Y

#gen_spec

set_option veil.violationIsError false in
#model_check interpreted { ent := Fin 3, val' := Fin 2 } {} (sequential := true)

end UpsertSemantics
