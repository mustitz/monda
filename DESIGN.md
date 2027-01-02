# MuVM: design

## Goal

A verified analogue of LLVM.
Compilers of languages (Monda, C, Java) generate MuVM code for proofs.
For now we write code by hand: `double`, then `natAdd`.

MuVM is a language of its own with its own big-step semantics.
Other languages are built on top of it.
They have their own AST, semantics and primitives on top of MuVM.

## Language

- Structured AST: `loop`, `ite`, no goto
- No `Lang` parameter: there is one MuVM
- `Instruction` is a machine operation, its `Signature` gives the types of inputs and outputs.
- `Op` is an instruction with its parameters and cells, checked against the signature.
- `Stmt` is an `Op`, an `ite`, a `loop`, a `break` or a `continue`.
- `Body` is empty or a `Stmt` and the rest.
  It is a type of its own.
  Lean does not accept a list inside `Stmt` with the loop depth in the type.
  In code it is written in square brackets.
- `ite` compares one cell with zero: `=`, `<`, `>`, `≤` or `≥`.
  Its branches are bodies over the same frame.
  A `raw` cell is not allowed in the condition.
  In `#fn` it is written `#if %cell < 0 then [...] else [...]`.
  Poison in the condition does not stop the machine, the proof rules do not let it through.
- `loop` has no condition.
  Only `break`, or `continue` of an outer loop, leaves it.
  The end of its body is an implicit `continue`.
  In `#fn` it is written `#loop [...]`.
- `break` and `continue` may stand anywhere in a body.
  In `#fn` they are written `#break 0` and `#continue 0`.
  The number says which loop: 0 is the innermost one, 1 is the one around it.
  The last number is the function itself.
  `break` of the function is a return, `continue` of it is tail recursion.
  An `ite` has no number, both pass through it.
- Depth is the number of loops around a statement.
  It is in the type of `Stmt` and `Body`, the body of a function has depth 0.
  A number above the depth cannot be written.
- Execution is `plan`, a function in the `VM` monad: `ExceptT Abort` over `StateM (State × Oracle)`.
`Fn.plan` puts the arguments into the frame, runs the body with `plan` and takes the results out.
- A body returns an `Outcome`: the registers and an `Exit`, how the body ended.
  `Exit` is `finish`, or `break` or `continue` with a number.
  Statements after a `break` or a `continue` are skipped.
- `planLoop` runs a `loop`, `Progress` is its decision after an iteration.
  `finish` and `continue 0` start the next iteration.
  `break 0` ends the loop.
  A larger number goes outside, less by one.
- Fuel limits the number of iterations.
  Every loop counts its own, a nested loop starts with the full amount each time.
  A run without enough fuel stops with `fuel`.
  Every entry into a function takes one unit, the body gets the rest.
- Variables are numbered: `Fin q`
- Cells may have names: `legend` in `Fn`, one optional name per variable.
  Names do not affect semantics.
  `#fn` resolves `%name` to a number at compile time; `#inst` alone accepts numbers only.
- A literal is a `Register`.
  `Width` and `Facet` of a register are the value types of MuVM.
- An ill-typed program cannot be constructed.
  Type checks are proof fields in constructors.

## Functions

- `qin` input and `qout` output registers, the shape of an instruction
- The signature fixes `Width` and `Facet` of all `q` locals.
  Inputs go first, then outputs, then temporaries.
- Inputs are filled by the caller; all other locals start as poison
- The body runs; `break` of the function exits without a value.
  The end of the body does the same, like `Result` in Pascal.
- Functions are monomorphic (for now)

## Calls

- `call` is an instruction.
  Its parameters are the number of a callee and the parameters of that callee.
- Every function has its own list of callees in `Frame`, a list of `Signature`.
  A function does not know which program it is part of.
- In `#fn` a call is written `#call %remainder := mod_u32 %left %right`.
  `#fn` collects the callees by name.
  Number 0 is the function itself, the others follow in order of appearance.
  A function without calls has an empty list.
- `Linkage` gives an implementation for every callee, a body takes it as a parameter.
- `Program` is a list of functions and a table `resolve`.
  The table says which function of the program stands behind a callee.
  Their signatures must be equal.
  `#build_program [euclid_u32, mod_u32]` builds the table by name.
- `Program.linkage` makes a `Linkage` from the functions of a program.
  Every nested call gets less fuel.
- The macros do not support mutual recursion yet.

## Machine

- `CWord n`: `n` clean bytes, a machine number.
  Operations on it and their theorems are in `Word.lean`.
- `Taint n`: a poison mark for each of `n` bytes
- `TWord n`: a `CWord` plus a `Taint`.
  Poison is a number nothing may rely on.
- `Register`: `Width`, `Facet` and `TWord w.size`.
  Least significant byte first, independent of `Endian`.
  Registers hold no pointers yet.
- `Grain`: a cell of memory, a `Byte` or a pointer fragment.
  `Byte` is a number and a poison mark.
- `Pointer`: a `Provenance` (`null` or `heap b`) plus an offset.
  Memory is numbered blocks.
  `qHeapAllocs` hands out fresh uids, never reused; `State.WF`.
- `Oracle` is the source of everything a program does not control.
  It gives random bytes, the outcome of `alloc` and the contents of poison.
  Each of the three is a `Tape`: answers with a counter of its own.
  It is separate from `State`, so a precondition cannot refer to it.
  Function entry takes the contents of poison from it.
  Random bytes and `alloc` are not used yet.
- `copy`, `set`, `uadd`, `iadd`, `usub`, `isub`, `ucarry`, `icarry`, `umul` and `imul` have semantics in `plan`.
`load`, `store` and `alloc` stop with `ub` for now.
  `call` runs the implementation from `Linkage`.
- `loop`, `break` and `continue` have semantics in `plan`.
  `continue` of the function jumps to its start, from any depth of loops.
  Argument cells keep what the code put there.
  All other cells become poison again, as on the first entry.
- `Endian` is a parameter of a run and does not change during it
- `copy` moves a register of any type as is.
  Poison marks go with it.
- `set` puts a constant into a cell.
  It has no inputs, its parameters are a type and a number.
  A number that does not fit the type is an error at compile time.
  A pointer type accepts no number.
  The result is never poisoned.
  In `#fn` it is written as `#inst %one := set Ty.u32, 1`.
- Arithmetic computes through `Word.lean`, on poisoned bytes as on any other.
  The sign is in the name of the instruction, its only parameter is the width.
  Add, sub and carry return a word and an `i8` overflow.
  The overflow is 1 above the range, -1 below it and 0 if the result fits.
  The word is poisoned from the first poisoned byte up.
  The overflow is poisoned if any input byte is.
- `uadd`, `iadd`, `usub` and `isub` take two words of the same type.
- `ucarry` and `icarry` add an `i8` carry to a word.
  A poisoned carry poisons the whole word.
  Together with the four above they add and subtract numbers of any length.
- `umul` and `imul` multiply two words of the same type and return two words of that type.
  The first is the result, the second is the high word.
  Together they give the exact product: `a * b = word + 256 ^ size * high`.
  The high word is 0 exactly when the product fits the type.
  In `imul` both words are signed.
  The result is poisoned from the first poisoned byte up.
  The whole high word is poisoned if any input byte is.

## Proofs

- A function is proved step by step: entry, one step per instruction, exit.
- `Inventory` is what we know about the registers at a given step of a proof.
  It holds one optional register per cell, `none` means nothing is known.
- `Inventory.Describes` links an `Inventory` to the registers of the machine.
- What a register holds is a separate fact, `Register.HoldsNat` or `Register.HoldsInt`.
  `Inventory` does not depend on the kind of these facts.
- The postcondition of a body is a set, `Posts`.
  It has one for `finish` and one for every number of `break` and `continue`.
  In a function `finish` and `break 0` both prove its postcondition.
  `continue 0` proves the precondition for the new arguments.
- `step_enter` enters a function and splits its precondition into facts.
  The precondition must contain `args = #v[...]`.
  It also derives the range of every argument.
  It works for `Fn.Triple` and `Fn.Satisfies`.
  For `Fn.Satisfies` the logical variables are named as in the precondition.
- `step_next` steps over the next instruction.
  New values are named after `legend` cells: `doubled`, `doubled'`, `hDoubled`.
  `copy` makes no new values.
  Its output cell gets what is known about the input.
  `set` makes no new number, the fact holds the constant itself: `one`, `hOne`.
  It supports every instruction with semantics in `plan`, except `call`.
- `step_call` steps over a call.
  It finds the `Witness` itself, from the known facts about the inputs.
  A number that no fact gives is an error.
  What is left of the callee's precondition becomes goals.
  The output is named after its cell: `remainder`, `hRemainder`.
  There is no new number, the fact holds the expression from the postcondition.
  The callee's precondition cannot depend on `State` yet.
- `step_if` splits a proof into the two branches of an `ite`.
  The number in the condition must be known.
  Without `with` the `ite` must be the last statement, each branch proves the postcondition.
- `step_if with fact` is for an `ite` followed by code.
  It leaves three goals: the two branches and the code after the `ite`.
  Both branches prove the fact, the code after the `ite` is proved once from it.
  A cell written by a branch and mentioned in the fact holds a new number.
  A cell written by a branch and not mentioned is unknown after the `ite`.
  Cells that no branch writes stay as they were.
  The fact cannot mention a `raw` cell.
  The range of a new number is not derived.
- `step_loop with fact` is for a `loop`, the fact is its invariant.
  It leaves two goals: the invariant before the loop and the body.
  In the body the invariant is named `hInvariant`.
  A cell written by the loop and mentioned in the fact holds a new number.
  The range of this number is derived.
  A cell written by the loop and not mentioned is unknown.
  The code after the loop is proved at every `break 0`.
- `step_break` and `step_continue` step over `break` and `continue`.
  After a `break` out of a loop the goal is the code after it.
  Otherwise the goal is the end of a body, `step_finalize` finishes it.
- `step_finalize` finishes a function, a branch or an iteration.
  In a function each `Holds` in the postcondition becomes an equality of numbers.
  In a branch or an iteration only the fact from `with` is left to prove.
- A function with tail recursion needs an invariant on its arguments.
  The precondition does not fit, it is tied to the initial arguments.
  `Fn.satisfies_of_inventory` takes the invariant at the entry.
  `Body.triple_nil_arguments` finishes a branch that jumps to the start.
  There are no tactics for these two steps yet.
- The triple of a function is partial: every finished run satisfies the postcondition.
  It holds for any fuel, so specifications do not mention fuel.
  Termination will be a separate statement.
- `Spec` is a precondition and a postcondition over a common `Witness`.
  `Witness` holds the logical variables: registers and numbers.
  `#build_spec mod_u32_pre mod_u32_post` builds it from the two conditions.
- `Fn.Satisfies` says that a function with a given `Linkage` satisfies its `Spec`.
  `Fn.Triple` is stronger, it holds for every `Linkage`.
- A function with calls is proved from the specs of its callees, not from their bodies.
  The assumption is `linkage.Satisfies (#callee_specs euclid_u32)`.
  A recursive function assumes its own `Spec`.
- `Program.Satisfies` says that every function of a program satisfies its `Spec`.
  It has no assumptions about callees.
  `link_program` proves it from the theorems about single functions.
- The macros find specs and theorems by name.
  For `mod_u32` they are `mod_u32_spec` and `mod_u32_satisfies`.
  In the examples without `Spec` the theorem itself is named `_spec`.

## Migration from the old code

### Obsolete

- Generic core with a `Lang` parameter, binding `Sem L` (`lit`, `asm`)
- Separation of `Core` and `Machine` through imports
- `Stmt` separate from the machine `Instruction`.
  `assign xs f args` with `Vector`s of any arity, checked by typing.
- `Tick` for machine instructions, indexed by `k`/`m`.
  It was separate from `Stmt.BigStep`/`Block.BigStep`.
- Variables `L.Var` with `DecidableEq`
- `Locals : Var → Option Register`
- `Term` with a literal without width (`MondaLit := Nat`)
- `ret` with a value, `Outcome.ret V`
- Extrinsic typing
- `MondaVal`: replaced by `Register`, unused
- Relational semantics `Tick`, `Frame.Run`, `Fn.Exec`: replaced by `plan`.

### Deferred

- The Monda language:
  - Pascal/Ada-like syntax, no UB
  - contracts in code, proofs separate, simple facts discharged by SMT
  - errors through monads
  - reference counting for memory and strings, as in Delphi
  - `Ptr A` and `FieldPtr A B`
  - a doubly linked circular list must be ordinary code
  - math layer linked to Lean
  - the full old text is in git history: `DESIGN.md` before this commit
- The Monda instance in `Basic.lean`: `MondaVar`, `MondaHeap`, `isNull`
- Polymorphic functions

### Not migrated

- Rules `add`, `allocOk`, `allocNull`, `load`, `store` → `plan`
- `natAdd` and `natAdd_spec` in `Examples/` → after `double`
