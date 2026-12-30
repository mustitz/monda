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
- `Instruction` is a single type: machine operations and control flow.
  The arity of each operation is fixed in its constructor.
- Execution is `plan`, a function in the `VM` monad: `ExceptT Stop` over `StateM (State × Oracle)`.
`Fn.plan` puts the arguments into the frame, runs the body with `plan` and takes the results out.
- Variables are numbered: `Fin q`
- Cells may have names: `legend` in `Fn.Raw`, one optional name per variable.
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
- The body runs; `ret` exits without a value.
  The end of the body is an implicit `ret`, like `Result` in Pascal.
- Functions are monomorphic (for now)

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
- Only `copy` and `add` have semantics in `plan` so far.
`load`, `store` and `alloc` stop with `ub` for now.
- `Endian` is a parameter of a run and does not change during it
- `copy` moves a register of any type as is.
  Poison marks go with it.
- `add` computes through `Word.lean`, on poisoned bytes as on any other.
  The sum is poisoned from the first poisoned byte up.
  The overflow is a word of the same type as the arguments.
  It is 0 or 1 for unsigned `add`, and 0, 1 or -1 for signed.
  All of it is poisoned if any input byte is.

## Proofs

- A function is proved step by step: entry, one step per instruction, exit.
- `Inventory` is what we know about the registers at a given step of a proof.
  It holds one optional register per cell, `none` means nothing is known.
- `Inventory.Describes` links an `Inventory` to the registers of the machine.
- What a register holds is a separate fact, `Register.Holds`.
  `Inventory` does not depend on the kind of these facts.
- `step_enter` enters a function and splits its precondition into facts.
  The precondition must contain `args = #v[...]`.
- `step_next` steps over the next instruction.
  New values are named after `legend` cells: `doubled`, `doubled'`, `hDoubled`.
  `copy` makes no new values.
  Its output cell gets what is known about the input.
  Only `copy` and unsigned `add` are supported so far.
- `step_finalize` leaves a function.
  Each `Holds` in the postcondition becomes an equality of numbers.
- The triple of a function is partial: every finished run satisfies the postcondition.
  Termination is a separate statement, `AHalts`.
  `correct` follows from the triple alone, `total` needs both.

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
- `call`
- The condition type of `ite` and the width of the `add` overflow flag
- Polymorphic functions

### Not migrated

- Rules `add`, `allocOk`, `allocNull`, `load`, `store` → `plan`
- Control flow `ite`, `loop`, `brk`, `cont` with the loop depth index.
  Target: the new `Instruction` and `plan`.
- `Outcome.exitLoop`, rules `loopExit`/`loopAgain`
- Rules `consNormal`/`consAbrupt` → `plan`
- `natAdd` and `natAdd_spec` in `Examples/` → after `double`
