# Monda: design

Decisions and their rationale. Current state and plans are in
[ROADMAP.md](ROADMAP.md). Implementation details live in module docstrings.

## Language

- Pascal/Ada-like syntax, no undefined behaviour (wrapping or checked arithmetic)
- Contracts (`requires`, `ensures`, `invariant`) are written in the code
- No proofs in `.monda` files; proofs are written separately, in the prover's language
- `function` is total and pure and can be translated to the prover;
  `procedure` may have effects and may not terminate
- Reference counting for strings and memory, as in Delphi
- `Ptr A` and `FieldPtr A B` (pointer to a field of `A`, with a safe `container_of`)
- Doubly linked circular lists must be expressible as ordinary code, not `unsafe`

## Math layer

- Inductive types, records, `Prop` fields
- Mathematical types may be borrowed from the prover's standard library
- Proof fields are erased at compile time (zero overhead)

## Monads and errors

- Errors are tied to monads: each monad carries its own error type
- `Heap` has a single error, OOM, so it is a Maybe monad
- `monad` syntax removes manual checks (`if ptr = Null ...`): `bind` inserts
  them, and codegen turns them into `if (!p) goto fail`
- The compiler stacks monads
- Only order-invariant stacks are allowed. Canonical form: all states as a
  product, all errors as a sum, state survives an error
  (`OptionT (StateM Heap)`, because that is how the runtime behaves)
- Rollback (transactions) only explicitly, by hand
- Postconditions hold only on the success path; guarantees like
  "`none` only if `Alloc` returned `none`" are not needed for now
- Contracts may call only pure functions
- Monads exist only in the source language: the frontend expands `bind`
  into explicit checks, the core AST and its semantics have no monads
- For refinement of pure mathematical types the only runtime failures are
  resource exhaustion: heap (bytes, allocations) and stack (call depth).
  A result too large to represent is a heap error too: that much cannot be
  allocated. Sizes are limited by `MAX_UINT64`
- Budgets: correctness is proved under the assumption that the heap and
  stack budgets suffice, plus a practical estimate. Within budgets `null`
  is impossible; until budgets exist, specs allow it

## Verification

- Prover: Lean first
- Deep embedding: heap, code and semantics are formalised in Lean, and
  program correctness is proved against that semantics
- Shallow embedding rejected
- Simple facts are eventually discharged by a built-in SMT solver, hard ones go to the prover

### Generic core

The semantic core is independent of Monda, so that C, Pascal, Java and
others could map onto it. Monda is the only instance so far.

Layers:

1. Generic core: AST, control-flow semantics, WP/Hoare, separation logic
   over an abstract resource algebra
2. Machine: one concrete virtual machine (registers, memory, instructions)
   shared by all languages, like the JVM
3. Binding `Sem L` of a language to the machine: literals, instruction names
4. Frontend: translation of a concrete language into the core

The machine is not a parameter of the semantics: there is one, and a
language may use only part of it. The memory model belongs to the machine.
AST and semantics are defined separately.

In code this is enforced by imports: `Core` and `Machine` import nothing
and know nothing of each other; they meet in `Semantics`. Dependencies go
core, machine ← semantics ← Monda instance ← examples.

### Core AST

- ANF: arguments are atoms only (variable or constant), no nested expressions
- Arithmetic, memory access and `Alloc` are machine instructions, called
  like functions; field access goes through generated getters and setters
- `break`/`continue` outside a loop are unrepresentable
- No compound values. `assign` has several destinations, `xs := f(args)`,
  and the AST holds destinations and arguments as `Vector`s: an instruction
  with two results (`addCU8`: sum and carry) writes two registers, one with
  no results (`store`) writes none
- No call statement: `f(args)` is `[] := f(args)`, fewer cases in every proof
- No goto: proofs get too hard. No Wasm-style `block`:
  `block body = loop (body ++ [brk 0])`
- Extrinsic typing: the AST is untyped, types are a separate predicate
- Arity is not checked by the AST types, because the core knows nothing
  about the machine. A call with a wrong number of arguments or results is
  representable and has no derivation; typing rules it out

### Semantics

- Big-step, as a relation: `Stmt.BigStep` and `Block.BigStep` (mutual)
- A non-terminating run has no derivation, so the semantics covers
  terminating runs only. The same holds for a stuck run (an unassigned
  variable, a wrong arity, an instruction without a rule): it has no
  derivation either, so a statement about all derivations says nothing
  about runs that get stuck. Safety (progress) has to be part of WP
- `Outcome` (`normal`, `brk`, `cont`, `ret`) is indexed by loop depth, like
  the AST: a function body can only finish with `normal` or `ret`
- Blocks pass any outcome except `normal` upwards; only `loop` consumes
  signals, through `Outcome.exitLoop`, so a loop needs just two rules
- No `fail` outcome: OOM is a null pointer returned by the function,
  monads may change this later
- The semantics is parameterised by a binding `S : Sem L`, which holds only
  what belongs to the language: literals (`lit`) and which function names
  are machine instructions (`asm`)
- State is split: `Locals L` belong to the core
  (`L.Var → Option Register`), `State` is changed only by instructions
- Atoms have no effects and do not read memory; global variables are
  accessed through instructions, as in Clight
- `xs := f(args)` with `S.asm f = some instr`: `args` evaluate to `k`
  registers, `Tick instr` gives `m` results, which are assigned to `xs`
  (`Locals.setMany`; if a variable repeats, the last assignment wins)

### Machine

One concrete virtual machine shared by all languages, an analogue of the
JVM or LLVM: a verified assembler. It knows nothing about the AST. A
language may use only part of it; a GC may be added later.

- `Register`, `State`, `HeapBlock`, `Grain`, `Provenance`, `Pointer`,
  `Width`, `Sign`, `Instruction`, `Tick`, `Register.truthy`
- Control flow is not the machine's: `ite`, `loop` and calls live in the
  core AST. The machine only says whether a register leads into `then`
  (`truthy`), like a branch instruction
- `Tick` is a relation, not a function: `alloc` may return a pointer or
  null, both are valid runs. It is indexed by the number of arguments `k`
  and results `m`; each rule fixes its own, so arity is stored nowhere else
- Wrapping and checked arithmetic are different instructions
- Registers are machine words: a record of a `Width`, a `Sign` and a
  `Vector Grain w.size`. Its bytes are least significant first,
  independent of `Endian`; unsigned and signed of the same width are the
  same bytes, interpreted differently. One record parameterised by
  `Width` and `Sign` instead of a separate shape per width×sign
  combination: `load` and `store` take width and bytes straight from the
  register, with no eight-way case split. `sz`/`ptr` are not
  constructors but functions building the address-width register for a
  size or a pointer; a flag (carry, comparison) is a plain `b1` register
  holding `0`/`1`
- Poison is per byte (`Grain`), not per register: making a whole register
  poison would force copying a partially-written word (e.g. a struct
  field written byte by byte, later read back as a word) to be
  all-or-nothing, which it is not. `load` copies poison bytes as they
  are; only *using* a poison byte gets stuck (`addCU8` on poison). A read
  must never get stuck: that would rule out correct code, and reworking
  `Register` later would break every match on it
- `Pointer` is a `Provenance` (`null` or `heap b`) plus an offset; `null`
  carries an offset too, so pointer arithmetic is uniform across both
  cases, and bounds/validity are checked only where a pointer is used
  (`peek`/`poke`/`load`), not where it is built or moved. New kinds of
  memory (stack, static data, GC-managed) extend `Provenance` with more
  variants, not `Pointer`. When this lowers to C, arithmetic on a
  possibly-null pointer has to go through an integer type, since pointer
  arithmetic on `NULL` is undefined behaviour in C
- `isNull p` is exactly `p = ⟨.null, 0⟩`, checked by equality: that is
  what `alloc` returns on out-of-memory (`allocNull`), and what a
  translation to C produces as well
- Language values are not machine values: a `Nat`, `String`, structure or
  closure is lowered by the frontend and related to the model by refinement
- Memory: numbered blocks, as in CompCert: `State.heap : BlockUid →
  Option HeapBlock`. A `HeapBlock` is an array of `Grain`, a byte,
  poison, or a pointer fragment (never written). A counter `qHeapAllocs`
  hands out fresh uids;
  `State.WF` says no allocated block's uid is at or past the counter,
  preserved by `alloc` and `free`. The machine does not know what a block
  holds, only that it is allocated and how big it is. `Pointer.Valid`
  requires the block named by a `.heap` provenance to be allocated and the
  offset in range; `peek`/`poke` read and write one grain at a valid pointer
- Storing a pointer in memory: CompCert-style, a third `Grain` variant
  (`frag`) holding fragment `i` of a pointer, so `peek`/`poke` round-trip
  it byte by byte without encoding it as bits
- `load` takes its `Width` (in grains, `b1`…`b8`, the same unit as a
  layout) and `Sign` as part of the instruction; `Endian` is a parameter
  of `Tick`, shared by the whole run, and only reverses bytes for `.big`.
  Its side conditions: the pointer's block is allocated (`blockAt`), the
  accessed range stays within it (`inbound`), and the access is aligned
  to `Width.size` — strict, because an unaligned access is undefined
  behaviour in C
- `store` is `load`'s mirror: its width comes from the register's own
  `Width`, not a separate parameter, and it ignores `Sign`.
  Side conditions are the same (`blockAt`, `inbound`, `aligned`). Poison
  is written as is — copying a partially-filled structure is correct,
  only *using* a poison byte gets stuck. There is no separate
  instruction for constants. `storeVal` is defined pointwise, like
  `loadVal`, so lemmas about the byte at a given index hold without
  induction
- The heap as a language sees it (`MondaHeap`) is a different thing: a
  value may consist of several allocations. It is related to machine memory
  by abstraction (`IsT`, see Operations)
- The allocator is ideal: proofs assume it does not fail within the
  budget. A real allocator that needs more is the allocator's problem;
  the same goes for the stack
- The machine can be built and verified on its own: lemmas about
  instructions (load after store, `alloc` gives a fresh block) are what
  program proofs use

### References

- Iris-Lean: HeapLang as a template for "AST + semantics + WP + SL"
- CSLib: general infrastructure for operational semantics (LTS, reduction systems)
- Loom / Velvet: shallow, but a reference for SMT + interactive proofs
- `mvcgen` (Std.Do): WP calculator design

## Refinement instead of isomorphism

Runtime types relate to mathematical ones by refinement, not isomorphism.
Example: `MondaNat ≃ ℕ` is impossible, because large numbers are not
representable and different capacities give different objects with the same
value.

`refinement MondaNat → ℕ via ℕ_from_Nat for n < 256^MAX_UINT32`
produces two obligations:

1. `∀ x : MondaNat, ℕ_from_Nat x < 256^MAX_UINT32`
2. `∀ n < 256^MAX_UINT32, ∃ x, ℕ_from_Nat x = n`

Injectivity is not required.

### Operations

Refinement of a type says how to read `MondaNat` as `ℕ`, not that
`natAdd` is `+`. Each operation is bound to a model operation
(`implementation ℕ.add in Nat`, syntax not fixed): minimal declarations,
never a hand-written `ensures`. For `f : T₁…Tₙ → R` bound to
`F : M₁…Mₙ → M_R` the compiler generates the commuting square

    IsTᵢ g₀ pᵢ mᵢ → run of f returns r → IsR g₁ r (F m₁ … mₙ)

Composition is proved once in the core (simulation), not per program.

- `IsT g p m` (the object at `p` in memory `g` is a valid `T` with model
  value `m`) is generated from the layout, the type invariants and the
  abstraction function
- For now `g` is the whole memory; frame conditions and separation logic
  come with WP

## Examples

Files in `Examples/` stand for what the compiler would generate from
`.monda` sources (written by hand for now): `Nat_Gen.lean` comes from
`Nat.monda`. Type definitions with invariants, abstraction functions and
function bodies in core AST are all generated.

The generated file holds statements as `def …_spec : Prop`; proofs are
written by hand in a separate file (`Nat_Proof.lean`) as
`theorem … : …_spec`. Regenerating does not erase proofs, and a proof
cannot weaken its statement.

Field access is generated too: getters and setters for each field
(`MondaNat$used`, `MondaNat!used`) as ordinary functions over memory
instructions, with lemmas about them and their proofs. Nothing
type-specific is trusted.
