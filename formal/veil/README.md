# Veil formal models of transact semantics

Executable [Veil](https://github.com/veil-org/veil) specifications of the
transaction semantics this implementation must satisfy, each with safety
invariants checked by exhaustive bounded model checking.

- `TxSemantics.lean` — base datom semantics: cardinality-one replacement,
  unique-identity conflicts, retraction. Invariants: a cardinality-one
  attribute holds at most one value per entity; a unique value is held by
  at most one entity.
- `UpsertSemantics.lean` — upsert convergence: a tempid write of an
  existing unique value merges onto its holder instead of conflicting;
  explicit-id duplicates abort the transaction.
- `TupleSemantics.lean` — composite tuple materialization: the composite
  exists iff at least one source component is present; retracting the last
  component retracts the composite.
- `CascadeSemantics.lean` — component cascade: `retractEntity` recursively
  kills component descendants and their links, while a plain reference
  retract does not cascade. Invariant: no entity survives as the component
  child of a dead entity.

## Running

Requires a built checkout of Veil at the Lean toolchain version in
`lean-toolchain` (currently v4.35.0, installable via elan):

```sh
git clone https://github.com/veil-org/veil.git
cd veil && lake build
cp /path/to/datascript-ocaml/formal/veil/*.lean .
lake env lean TxSemantics.lean    # ✅ No violation (explored 792000 states)
lake env lean UpsertSemantics.lean
lake env lean TupleSemantics.lean
lake env lean CascadeSemantics.lean
```

Each module prints `✅ No violation` when its invariants hold across the
bounded interpretation. The models document upstream DataScript semantics
as established by the differential oracle (`~/oracle` harness); they are
specifications of intent, not extracted from the implementation.
