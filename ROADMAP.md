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
- Example: `Examples/Double_Gen.lean` — `double_u32` (no spec/proof yet)

## Next steps

- [ ] Goal: `double(a) = add(a, a)` as a MuVM function and `double_spec`
- [ ] `Instruction` with `add` and `ret`
- [ ] `Tick` with a rule for `add`
- [ ] Proof of `double_spec`
- [ ] Migration of the rest of the old code (migration section in DESIGN.md)
- [ ] `natAdd` on the new MuVM

## Deferred

- `call`
- The condition type of `ite` and the width of the `add` overflow flag
- Polymorphic functions
- The Monda language
