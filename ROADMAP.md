# MuVM: roadmap

Design decisions are in [DESIGN.md](DESIGN.md).

## State

- Lake project with two libraries: `Monda` and `Examples`
- Machine in `Machine.lean`: `Register`, `Grain`, `Pointer`, `State`
- `State`: `alloc`, `free`, `peek`, `poke`
- `Oracle` next to `State`, a `Tape` each for random, alloc and poison; only poison is used so far
- Proved: `alloc` and `free` preserve `State.WF`; `alloc` gives a fresh block
- Proved for add, sub and carry, unsigned and signed: an exact equation on numbers and the range of the overflow
- `Signature`, `Frame`, `Stmt`, `Fn.Raw`/`Fn` in `Machine.lean`: instruction signatures, function frame/body, well-formedness via `decide`
- `#fn` builds a `Fn` from frame, `legend` and body, with cell names in `#inst`; examples use it
- Semantics: `plan` in the `VM` monad, `Fn.plan` for functions.
  `copy`, `uadd`, `iadd`, `usub`, `isub`, `ucarry` and `icarry` are implemented.
- `Inventory` rules for function entry, `copy`, instructions with two inputs and function exit
- Tactics `step_enter`, `step_next`, `step_finalize`
- Example: `Examples/Id_Gen.lean`, function `id_u32`, one `copy`
- Example: `Examples/Double_Gen.lean`, function `double_u32`, one `uadd`
- Example: `Examples/Triple_Gen.lean`, function `triple_u32`, two `uadd` in sequence
- Example: `Examples/Swap_Gen.lean`, function `swap_i32`, one `iadd` and two `isub`
- Example: `Examples/LongAdd_Gen.lean`, function `add_u64`, a sum of two numbers of two `u32` each, with `ucarry`
- Each example has `_pre`, `_post` and `_spec`.
  `_spec` is proved with the step tactics, then `omega` or `rfl`.
  `double_u32` and `triple_u32` also have `_ahalts`, `_total` and `_correct`.
  `_ahalts` is proved by hand.
- Partial triples and separate `AHalts` for bodies and functions, all over `plan`
- Machine numbers of `n` bytes in `Word.lean`: add, sub, carry and compare, unsigned and signed, with theorems

## Next steps

- [ ] `Instruction` with `ret`
- [ ] Migration of the rest of the old code (migration section in DESIGN.md)
- [ ] `natAdd` on the new MuVM
- [ ] Cell names in proofs instead of numbers

## Deferred

- `call`
- The condition type of `ite`
- Polymorphic functions
- The Monda language
