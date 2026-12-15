# MuVM: roadmap

Design decisions are in [DESIGN.md](DESIGN.md).

## State

- Lake project with two libraries: `Monda` and `Examples`
- Machine in `Machine.lean`: `Register`, `Grain`, `Pointer`, `State`
- `State`: `alloc`, `free`, `peek`, `poke`
- Proved: `alloc` and `free` preserve `State.WF`; `alloc` gives a fresh block
- Proved: unsigned `add` is addition on `Nat`
- `Signature`, `Frame`, `Stmt`, `Fn.Raw`/`Fn` in `Machine.lean`: instruction signatures, function frame/body, well-formedness via `decide`
- `#fn` builds a `Fn` from frame, `legend` and body, with cell names in `#inst`; examples use it
- Semantics: `plan` in the `VM` monad, `Fn.plan` for functions; only `add` is implemented.
- Example: `Examples/Double_Gen.lean` — `double_u32` with `double_u32_pre` as `Fn.Pre`; `double_u32_spec_wp`, `double_u32_spec_sp`, `double_u32_ahalts` proved; `double_u32_total_via_wp` and `double_u32_correct_via_wp` derived from the triple
- Example: `Examples/Triple_Gen.lean` — same shape as `Double_Gen.lean`, for `triple_u32` (two sequenced `add` instructions)
- Partial triples (wp and sp) and separate `AHalts` for frames and functions, all over `plan`; total from both.
- `Inventory` rules for function entry, unsigned `add` and function exit
- Tactics `step_enter`, `step_next`, `step_leave`
- `double_u32_spec_inventory` and `triple_u32_spec_inventory` are proved with these tactics and `omega`

## Next steps

- [ ] `Instruction` with `ret`
- [ ] Migration of the rest of the old code (migration section in DESIGN.md)
- [ ] `natAdd` on the new MuVM
- [ ] Cell names in proofs instead of numbers

## Deferred

- `call`
- The condition type of `ite` and the width of the `add` overflow flag
- Polymorphic functions
- The Monda language
