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
- Execution: `Tick` for an instruction, `Block.Tick` for a block.
  They are mutually recursive.
- Variables are numbered: `Fin q`
- A literal is a `Register`.
  `Width` and `Sign` of a register are the value types of MuVM.
- An ill-typed program cannot be constructed.
  Type checks are proof fields in constructors.

## Functions

- `qin` input and `qout` output registers, the shape of an instruction
- The signature fixes `Width` and `Sign` of all `q` locals.
  Inputs go first, then outputs, then temporaries.
- Inputs are filled by the caller; all other locals start as poison
- The body runs; `ret` exits without a value.
  The end of the body is an implicit `ret`, like `Result` in Pascal.
- Functions are monomorphic (for now)

## Machine

- `Register`: `Width`, `Sign` and `Vector Grain w.size`.
  Least significant byte first, independent of `Endian`.
- `Grain`: a byte, poison, or a pointer fragment
- `Pointer`: a `Provenance` (`null` or `heap b`) plus an offset Memory is numbered blocks.
  `qHeapAllocs` hands out fresh uids, never reused; `State.WF`.
- `alloc` may return a pointer or null; both are valid runs
- `load`/`store`: the block is allocated, the access is in bounds.
  The access is aligned.
- `Endian` is a parameter of a run and does not change during it
- `add` on poison gives poison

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

- Rules `add`, `allocOk`, `allocNull`, `load`, `store` → the new `Tick`
- Control flow `ite`, `loop`, `brk`, `cont` with the loop depth index.
  Target: the new `Instruction`, `Tick` and `Block.Tick`.
- `Outcome.exitLoop`, rules `loopExit`/`loopAgain`
- Rules `consNormal`/`consAbrupt` → `Block.Tick`
- `natAdd` and `natAdd_spec` in `Examples/` → after `double`

### Unchanged

- `Register`, `Grain`, `Pointer`, `State`
- `alloc`/`free`/`WF`, `peek`/`poke`, `loadVal`/`storeVal`
- `Register.add` and the lemmas proved about the above
