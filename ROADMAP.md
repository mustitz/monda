# MuVM: roadmap

Design decisions are in [DESIGN.md](DESIGN.md).

## State

- Lake project with two libraries: `Monda` and `Examples`
- Machine in `Machine.lean`: `Register`, `Grain`, `Pointer`, `State`
- `State`: `alloc`, `free`, `peek`, `poke`
- Proved: `alloc` and `free` preserve `State.WF`; `alloc` gives a fresh block
- Proved: unsigned `add` is addition on `Nat`
- Old `Tick` with rules `add`, `allocOk`, `allocNull`, `load`, `store`
- `Signature`, `Frame`, `Stmt`, `Fn.Raw`/`Fn` in `Machine.lean`: instruction signatures, function frame/body, well-formedness via `decide`
- Example: `Examples/Double_Gen.lean` — `double_u32`, `double_u32_pre`, `double_u32_correct` and `double_u32_total` (both proved)
- Example: `Examples/Triple_Gen.lean` — `triple_u32`, `triple_u32_pre`, `triple_u32_correct` and `triple_u32_total` (both proved)
- Proved: `Register.add_unsigned`, `Frame.run_singleton` and `Frame.run_cons` (and `_inv`/`_intro` for both)

## Next steps

- [ ] `Instruction` with `ret`
- [ ] Migration of the rest of the old code (migration section in DESIGN.md)
- [ ] `natAdd` on the new MuVM

## Deferred

- `call`
- The condition type of `ite` and the width of the `add` overflow flag
- Polymorphic functions
- The Monda language
