# MuVM: roadmap

Design decisions are in [DESIGN.md](DESIGN.md).

## State

- Lake project with two libraries: `Monda` and `Examples`
- Machine in `Machine.lean`: `Register`, `Grain`, `Pointer`, `State`
- `State`: `alloc`, `free`, `peek`, `poke`
- `Oracle` next to `State`, a `Tape` each for random, alloc and poison; only poison is used so far
- Proved: `alloc` and `free` preserve `State.WF`; `alloc` gives a fresh block
- Proved for add, sub and carry, unsigned and signed: an exact equation on numbers and the range of the overflow
- `Signature`, `Frame`, `Op`, `Stmt`, `Fn` in `Machine.lean`: instruction signatures, function frame/body, well-formedness of each `Op` via `decide`
- `ite` in `Stmt` and in `plan`, `#if` in `#fn`
- `loop`, `break` and `continue` in `Stmt`, `#loop`, `#break` and `#continue` in `#fn`.
  The loop depth is in the type of `Stmt` and `Body`.
  They have no semantics, rules or tactics yet.
- `#fn` builds a `Fn` from frame, `legend` and body, with cell names in `#inst`; examples use it
- Semantics: `plan` in the `VM` monad, `Fn.plan` for functions.
  `copy`, `uadd`, `iadd`, `usub`, `isub`, `ucarry` and `icarry` are implemented.
- `Inventory` rules for function entry, `copy`, instructions with two inputs, function exit, `ite` last in a body, `ite` followed by code, the end of a branch
- Tactics `step_enter`, `step_next`, `step_if`, `step_if with`, `step_finalize`
- Example: `Examples/Id_Gen.lean`, function `id_u32`, one `copy`
- Example: `Examples/Double_Gen.lean`, function `double_u32`, one `uadd`
- Example: `Examples/Triple_Gen.lean`, function `triple_u32`, two `uadd` in sequence
- Example: `Examples/Swap_Gen.lean`, function `swap_i32`, one `iadd` and two `isub`
- Example: `Examples/LongAdd_Gen.lean`, function `add_u64`, a sum of two numbers of two `u32` each, with `ucarry`
- Example: `Examples/Min_Gen.lean`, function `min_u32`, one `ite` at the end
- Example: `Examples/Max_Gen.lean`, function `max_i32`, nested `ite` followed by code
- Example: `Examples/Distance_Gen.lean`, function `distance_u32`, a cell forgotten after `ite`
- Example: `Examples/GCD_Gen.lean`, function `gcd_u32`, a `loop` with nested `ite`, no specification yet
- Each example except `gcd_u32` has `_pre`, `_post` and `_spec`.
  `_spec` is proved with the step tactics, then `omega` or `rfl`.
  `double_u32` and `triple_u32` also have `_ahalts`, `_total` and `_correct`.
  `_ahalts` is proved by hand.
- Partial triples and separate `AHalts` for bodies and functions, all over `plan`
- Machine numbers of `n` bytes in `Word.lean`: add, sub, carry and compare, unsigned and signed, with theorems

## Next steps

- [ ] Semantics of `loop`, `break` and `continue`, with fuel
- [ ] Tactic `step_loop with`
- [ ] Specification of `gcd_u32`
- [ ] Migration of the rest of the old code (migration section in DESIGN.md)
- [ ] `natAdd` on the new MuVM
- [ ] Cell names in proofs instead of numbers

## Deferred

- `call`
- Polymorphic functions
- The Monda language
