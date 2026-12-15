# Veil formal models of transaction and query semantics

Executable [Veil](https://github.com/verse-lab/veil) specifications of the
semantics this implementation must satisfy, each with safety
invariants checked by exhaustive bounded model checking.

## Coverage matrix

| Module | Encodes | Invariant | States | Sensitivity |
| --- | --- | --- | --- | --- |
| `TxSemantics.lean` | card-one replacement, unique conflicts, retraction, card-many dedup | `card_one_single`: at most one card-one value per entity; `unique_injective` | 171072 | replacement removed → violation; conflict require removed → violation |
| `UpsertSemantics.lean` | tempid upsert convergence onto the existing holder; explicit-id duplicates abort | `unique_injective` | 99 | convergence guard removed → violation |
| `TupleSemantics.lean` | composite tuple exists iff some source component is present; retracting the last component removes it | `composite_iff_component` | 64 | write not materializing composite → violation; unconditional clearing → violation |
| `CascadeSemantics.lean` | `retractEntity` recursively kills component descendants; a plain reference retract does not cascade | `no_orphan_component` | 122 | depth-1-only cascade → violation |
| `QueryTimeout.lean` | fresh budgets, nested deadlines, return checks and exception cleanup | `earliest_deadline`, `timeout_at_return` | 1373 | ignoring the start time, overriding an earlier parent, skipping exception cleanup or checking `>` instead of `≥` → violation |

For each module, deliberately breaking the modeled behavior produced a
counterexample.

The timeout model compares an absolute deadline and its saved parents
against independent countdowns for all active calls. It explores one thread,
up to three active calls, clock values 0 through 4, and omitted timeouts or
durations of 1 through 3 ticks. Time may advance during a callback.
Polling frequency, wall-clock latency and thread isolation are outside
this model.

Cascade notes, surfaced by model checking itself: the cascade must kill
component descendants recursively (a depth-1 cascade leaves orphans that
the invariant catches); links are kept as structural witnesses of death,
otherwise a missed cascade step erases its own evidence; linking a non-live
entity is a fresh creation and must start without history. The acyclicity
require documents that upstream component structures are trees — within
the bounded interpretation the cascade is correct even for cyclic input,
so the require is conservative, not load-bearing.

## What state invariants cannot cover

The oracle-validated semantics that are inherently temporal or
order-dependent do not reduce to safety invariants over the state and are
deliberately not modeled: tempid allocation order (first-mention,
positional), nested entity map explosion order, upsert-retry id collision
behavior, tx_data emission ordering. Those properties are covered by the
differential oracle instead, which compares observable behavior against
upstream directly.

## Running

Requires a built checkout of Veil at the Lean toolchain version in
`lean-toolchain` (currently v4.35.0, installable via elan):

```sh
git clone --branch v4.35.0 https://github.com/verse-lab/veil.git
cd veil && lake build Veil
cp /path/to/datascript-ocaml/formal/veil/*.lean .
lake env lean TxSemantics.lean     # ✅ No violation (explored 171072 states)
lake env lean UpsertSemantics.lean # ✅ No violation (explored 99 states)
lake env lean TupleSemantics.lean  # ✅ No violation (explored 64 states)
lake env lean CascadeSemantics.lean # ✅ No violation (explored 122 states)
lake env lean QueryTimeout.lean     # ✅ No violation (explored 1373 states)
```

Each module prints `✅ No violation` when its invariants hold across the
bounded interpretation. These handwritten models specify intended behavior.
The differential oracle checks transaction semantics against upstream DataScript.
