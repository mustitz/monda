# MuVM: roadmap

Design decisions are in [DESIGN.md](DESIGN.md).

## State

- Lake project with two libraries: `Monda` and `Examples`
- Machine in `Machine.lean`: `Register`, `Grain`, `Pointer`, `State`
- `State`: `alloc`, `free`, `peek`, `poke`
- `Oracle` next to `State`, a `Tape` each for random, alloc and poison; only poison is used so far
- Proved: `alloc` and `free` preserve `State.WF`; `alloc` gives a fresh block
- Proved for add, sub and carry, unsigned and signed: an exact equation on numbers and the range of the overflow
- Proved for mul, unsigned and signed: an exact equation on numbers
- `Signature`, `Frame`, `Op`, `Stmt`, `Fn` in `Machine.lean`: instruction signatures, function frame/body, well-formedness of each `Op` via `decide`
- `ite` in `Stmt` and in `plan`, `#if` in `#fn`
- `loop`, `break` and `continue` in `Stmt`, `#loop`, `#break` and `#continue` in `#fn`.
  The loop depth is in the type of `Stmt` and `Body`.
  They have semantics in `plan`, with fuel.
  `continue` of the function is tail recursion.
- `call` in `Instruction` and in `plan`, `#call` in `#fn`.
  Every function has its own list of callees in `Frame`.
- `Program` is built by `#build_program` from a list of functions.
- `#fn` builds a `Fn` from frame, `legend` and body, with cell names in `#inst`; examples use it
- Semantics: `plan` in the `VM` monad, `Fn.plan` for functions.
  `copy`, `set`, `uadd`, `iadd`, `usub`, `isub`, `ucarry`, `icarry`, `umul` and `imul` are implemented.
- `Inventory` rules for function entry, `copy`, `set`, instructions with two inputs, function exit, `ite` last in a body, `ite` followed by code, the end of a branch, `loop`, `continue` of the function, `call`
- Tactics `step_enter`, `step_next`, `step_if`, `step_if with`, `step_loop with`, `step_break`, `step_continue`, `step_finalize`, `step_call`, `link_program`
- Example: `Examples/Id_Gen.lean`, function `id_u32`, one `copy`
- Example: `Examples/Double_Gen.lean`, function `double_u32`, one `uadd`
- Example: `Examples/Triple_Gen.lean`, function `triple_u32`, two `uadd` in sequence
- Example: `Examples/Swap_Gen.lean`, function `swap_i32`, one `iadd` and two `isub`
- Example: `Examples/LongAdd_Gen.lean`, function `add_u64`, a sum of two numbers of two `u32` each, with `ucarry`
- Example: `Examples/Min_Gen.lean`, function `min_u32`, one `ite` at the end
- Example: `Examples/Max_Gen.lean`, function `max_i32`, nested `ite` followed by code
- Example: `Examples/Distance_Gen.lean`, function `distance_u32`, a cell forgotten after `ite`
- Example: `Examples/GCD_Gen.lean`, function `gcd_u32`, a `loop` with nested `ite` and a `break`
- Example: `mod_u32` in `Mod_Gen.lean`, `Mod_Spec.lean` and `Mod_Proof.lean`, tail recursion by `continue` of the function
- Example: `euclid_u32` in `Euclid_Gen.lean`, `Euclid_Spec.lean` and `Euclid_Proof.lean`, recursion and a call of `mod_u32`
- Example: `euclid_program` in `Euclid_Prog.lean`, a program of `euclid_u32` and `mod_u32`
- Example: `max_fraction_u32` in `MaxFraction_Gen.lean`, `MaxFraction_Spec.lean` and `MaxFraction_Proof.lean`.
  It compares two fractions by `umul`, with early returns.
- Example: `Examples/Factorial_Gen.lean`, function `factorial_u32`, constants by `set` and a return from inside a `loop`
- Each function has `_pre` and `_post`.
  In `mod_u32`, `euclid_u32`, `max_fraction_u32` and `factorial_u32` the `_spec` is a `Spec`, the theorem is `_satisfies`.
  In the other examples the theorem is `_spec`.
  Theorems are proved with the step tactics, then `omega` or `rfl`.
  `gcd_u32` and `euclid_u32` also need lemmas about `Nat.gcd`.
  `factorial_u32` also needs lemmas about `factorial`, which is defined next to it.
  `mod_u32` also has `_invariant`, its entry and jump are proved without step tactics.
- Partial triples for bodies and functions, all over `plan`
- Proved: if every function satisfies its `Spec` assuming the specs of its callees, the whole program does, with no assumptions
- Machine numbers of `n` bytes in `Word.lean`: add, sub, carry, mul and compare, unsigned and signed, with theorems

## Next steps

- [ ] Migration of the rest of the old code (migration section in DESIGN.md)
- [ ] `natAdd` on the new MuVM
- [ ] Cell names in proofs instead of numbers

## Deferred

- Polymorphic functions
- The Monda language
