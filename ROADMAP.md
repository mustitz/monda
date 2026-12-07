# MuVM: roadmap

Design decisions are in [DESIGN.md](DESIGN.md).

## State

- Lake project with two libraries: `Monda` and `Examples`
- Machine in `Machine.lean`: `Register`, `Grain`, `Pointer`, `State`
- `State`: `alloc`, `free`, `peek`, `poke`
- Proved: `alloc` and `free` preserve `State.WF`; `alloc` gives a fresh block
- Proved: unsigned `add` is addition on `Nat`
- Old `Tick` with rules `add`, `allocOk`, `allocNull`, `load`, `store`
- Old AST and semantics (`Stmt`, `Block`, `BigStep`) are not migrated yet
- `natAdd` is written for the old core; `natAdd_correct` is `sorry`

## Next steps

- [ ] Goal: `double(a) = add(a, a)` as a MuVM function and `double_spec`
- [ ] `Instruction` with `add` and `ret`
- [ ] `Tick` with a rule for `add`
- [ ] Function: signature and body
- [ ] Proof of `double_spec`
- [ ] Migration of the rest of the old code (migration section in DESIGN.md)
- [ ] `natAdd` on the new MuVM

## Deferred

- `call`
- The condition type of `ite` and the width of the `add` overflow flag
- Polymorphic functions
- The Monda language
