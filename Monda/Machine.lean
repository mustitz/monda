import Lean
import Monda.Word

/-!
# Machine

The abstract virtual machine shared by all languages: registers, memory and
instructions. A language maps onto it through `Sem` and may use only part of
it. Memory model, allocator and later GC live here.
-/

namespace Monda

/-- Width of an address in bits: offsets and sizes are `usize`. Irreducible,
so a proof cannot depend on the concrete value without saying so. -/

@[irreducible] def ADDR_BITS : Nat := 64


/-- A zero-width address is meaningless; this breaks the build if
`ADDR_BITS` is absurdly small. -/

theorem ADDR_BITS_ge8 : 8 ≤ ADDR_BITS := by
  unfold ADDR_BITS
  decide


/-- Number of grains (bytes) an address spans. -/

def ADDR_SIZE : Nat := ADDR_BITS / 8


/-- Identity of an allocated block. Only equality is meaningful. -/

structure BlockUid where
  uid : Nat
  deriving DecidableEq


/-- Where a pointer's address space comes from: nowhere (`null`) or an
allocated block. -/

inductive Provenance
  | null : Provenance
  | heap : BlockUid → Provenance


/-- A machine pointer: a provenance and an offset into it. Every
pointer, including `null`, carries an offset. -/

structure Pointer where
  provenance : Provenance
  offset     : Nat


/-- The null pointer. -/

def Pointer.null : Pointer := ⟨.null, 0⟩


/-- Shift a pointer forward by `d` grains; only the offset moves. -/

instance : HAdd Pointer Nat Pointer where
  hAdd p d := { p with offset := p.offset + d }


/-- Answers read one after another; `counter` is the number of the
next one. -/

structure Tape (α : Type) where
  answer  : Nat → α
  counter : Nat


/-- The next `n` answers, and the tape moved past them. -/

def Tape.ask {α : Type} (tape : Tape α) (n : Nat) : Tape α × Vector α n :=
  ({ tape with counter := tape.counter + n },
    Vector.ofFn fun i => tape.answer (tape.counter + i.val))


/-- Source of everything a program does not control: random bytes,
allocation success, the contents of poison. -/

structure Oracle where
  random : Tape UInt8
  alloc  : Tape Bool
  poison : Tape UInt8


/-- A number and a mark: nothing may rely on the number if it is
poisoned. -/

structure Byte where
  val      : UInt8
  poisoned : Bool


/-- A byte of memory: an ordinary byte, or fragment `i` of a pointer,
CompCert-style. -/

inductive Grain
  | byte (b : Byte)
  | frag (p : Pointer) (i : Fin ADDR_SIZE)


/-- `n` grains, in memory. -/

@[ext] structure Grains (n : Nat) where
  data : Vector Grain n

def Grains.reverse {n : Nat} (g : Grains n) : Grains n := ⟨g.data.reverse⟩


def Grains.ofBytes {n : Nat} (bytes : Vector Byte n) : Grains n :=
  ⟨bytes.map Grain.byte⟩

def Grains.poison {n : Nat} (bytes : Vector UInt8 n) : Grains n :=
  Grains.ofBytes (bytes.map fun val => ⟨val, true⟩)

/-- Width of a memory access. -/

inductive Width
  | b1 | b2 | b4 | b8 | sz
  deriving DecidableEq


/-- Number of grains (bytes) a width spans. -/

def Width.size : Width → Nat
  | .b1 => 1
  | .b2 => 2
  | .b4 => 4
  | .b8 => 8
  | .sz => ADDR_SIZE

instance Width.size_neZero (w : Width) : NeZero w.size where
  out := by
    have hAddress := ADDR_BITS_ge8
    cases w <;> simp only [Width.size, ADDR_SIZE] <;> omega


/-- Facet carried by a register, independent of its bytes. `store`
ignores it. -/

inductive Facet
  | unsigned | signed | raw
  deriving DecidableEq


/-- The type of a machine value: a width and a facet. -/

structure Ty where
  w : Width
  f : Facet
  deriving DecidableEq


abbrev Ty.ptr : Ty := ⟨.sz, .raw⟩

abbrev Ty.unsigned (w : Width) : Ty := ⟨w, .unsigned⟩
abbrev Ty.signed (w : Width) : Ty := ⟨w, .signed⟩

abbrev Ty.u8  : Ty := .unsigned .b1
abbrev Ty.u16 : Ty := .unsigned .b2
abbrev Ty.u32 : Ty := .unsigned .b4
abbrev Ty.u64 : Ty := .unsigned .b8

abbrev Ty.i8  : Ty := .signed .b1
abbrev Ty.i16 : Ty := .signed .b2
abbrev Ty.i32 : Ty := .signed .b4
abbrev Ty.i64 : Ty := .signed .b8


structure Signature where
  Params : Type
  guard  : Params → Prop
  [guardDec : DecidablePred guard]
  inps   : Params → List Ty
  outs   : Params → List Ty

attribute [instance] Signature.guardDec

def Signature.copy : Signature where
  Params := Ty
  guard  := fun _ => True
  inps   := fun t => [t]
  outs   := fun t => [t]

def Signature.arithmetic (facet : Facet) : Signature where
  Params := Width
  guard  := fun _ => True
  inps   := fun w => [⟨w, facet⟩, ⟨w, facet⟩]
  outs   := fun w => [⟨w, facet⟩, .i8]

def Signature.carry (facet : Facet) : Signature where
  Params := Width
  guard  := fun _ => True
  inps   := fun w => [⟨w, facet⟩, .i8]
  outs   := fun w => [⟨w, facet⟩, .i8]


/-- A register value: a machine word, its bytes least significant
first, regardless of `Endian` — `Endian` only governs the order
`load`/`store` use between memory and a register. -/

structure Register where
  ty   : Ty
  word : TWord ty.w.size


/-- One all-poison register per type in `tys`, each byte read off `tape`
in turn, and the tape moved past all of them. -/

def poisonRegisters (tape : Tape UInt8)
: (tys : List Ty) → Tape UInt8 × Vector Register tys.length
  | [] => (tape, #v[])
  | ty :: tys =>
    let (tape₁, bytes) := tape.ask ty.w.size
    let (tape₂, regs) := poisonRegisters tape₁ tys
    (tape₂, (#v[(⟨ty, ⟨bytes, Vector.replicate _ true⟩⟩ : Register)] ++ regs).cast (Nat.add_comm 1 tys.length))


/-- `r` is of type `t`, carries no poison and denotes the number `n`. -/

structure Register.HoldsNat (r : Register) (t : Ty) (n : Nat) : Prop where
  same_ty    : r.ty = t
  clean      : r.word.poisoned.isClean = true
  same_value : r.word.values.toNat = n

theorem Register.HoldsNat.of_eq
  {r : Register} {t : Ty} {n m : Nat}
  (hHolds : r.HoldsNat t n)
  (hEq : n = m)
:
  r.HoldsNat t m
:= hEq ▸ hHolds

theorem Register.HoldsNat.range
  {r : Register} {t : Ty} {n : Nat}
  (hHolds : r.HoldsNat t n)
:
  n < 256 ^ t.w.size
:= by
  obtain ⟨hTy, _, hValue⟩ := hHolds
  subst hTy
  subst hValue
  exact CWord.toNat_lt _


structure Register.HoldsInt (r : Register) (t : Ty) (n : Int) : Prop where
  same_ty    : r.ty = t
  clean      : r.word.poisoned.isClean = true
  same_value : r.word.values.toInt = n

theorem Register.HoldsInt.of_eq
  {r : Register} {t : Ty} {n m : Int}
  (hHolds : r.HoldsInt t n)
  (hEq : n = m)
:
  r.HoldsInt t m
:= hEq ▸ hHolds

theorem Register.HoldsInt.range
  {r : Register} {t : Ty} {n : Int}
  (hHolds : r.HoldsInt t n)
:
  CWord.minInt t.w.size ≤ n ∧ n ≤ CWord.maxInt t.w.size
:= by
  obtain ⟨hTy, _, hValue⟩ := hHolds
  subst hTy
  subst hValue
  exact ⟨CWord.minInt_le_toInt _, CWord.toInt_le_maxInt _⟩


def Register.toInt (reg : Register) (hNumeric : reg.ty.f ≠ .raw) : Int :=
  match reg.ty.f, hNumeric with
  | .unsigned, _        => reg.word.values.toNat
  | .signed,   _        => reg.word.values.toInt
  | .raw,      hNumeric => absurd rfl hNumeric


theorem Register.HoldsInt.toInt_eq
  {reg : Register} {w : Width} {number : Int}
  (hHolds : reg.HoldsInt (.signed w) number)
  (hNumeric : reg.ty.f ≠ .raw)
:
  reg.toInt hNumeric = number
:= by
  obtain ⟨hTy, _, hValue⟩ := hHolds
  subst hValue
  have hF : reg.ty.f = Facet.signed := by rw [hTy]
  unfold Register.toInt
  split
  · next heq _ => exact absurd (hF.symm.trans heq) (by decide)
  · rfl
  · next heq _ => exact absurd heq hNumeric

theorem Register.HoldsNat.toInt_eq
  {reg : Register} {w : Width} {number : Nat}
  (hHolds : reg.HoldsNat (.unsigned w) number)
  (hNumeric : reg.ty.f ≠ .raw)
:
  reg.toInt hNumeric = number
:= by
  obtain ⟨hTy, _, hValue⟩ := hHolds
  subst hValue
  have hF : reg.ty.f = Facet.unsigned := by rw [hTy]
  unfold Register.toInt
  split
  · rfl
  · next heq _ => exact absurd (hF.symm.trans heq) (by decide)
  · next heq _ => exact absurd heq hNumeric


structure Register.Fits (r : Register) (t : Ty) : Prop where
  same_ty : r.ty = t


def SameTypes (tys : List Ty) (regs : Vector Register tys.length) : Prop :=
  ∀ i : Fin tys.length, regs[i].Fits tys[i]


theorem SameTypes.pair
  {firstTy secondTy : Ty} {first second : Register}
  (hFirst : first.Fits firstTy) (hSecond : second.Fits secondTy)
:
  SameTypes [firstTy, secondTy] #v[first, second]
:= by
  intro i
  match i with
  | ⟨0, _⟩ => exact hFirst
  | ⟨1, _⟩ => exact hSecond
  | ⟨_ + 2, hBound⟩ =>
    simp only [List.length_cons, List.length_nil] at hBound
    omega


theorem SameTypes.append
  {tys₁ tys₂ : List Ty}
  {regs₁ : Vector Register tys₁.length} {regs₂ : Vector Register tys₂.length}
  (h₁ : SameTypes tys₁ regs₁) (h₂ : SameTypes tys₂ regs₂)
:
  SameTypes (tys₁ ++ tys₂) ((regs₁ ++ regs₂).cast (by rw [List.length_append]))
:= by
  intro i
  simp only [Fin.getElem_fin, Vector.getElem_cast]
  by_cases h : i.val < tys₁.length
  · simp only [Vector.getElem_append, h, dif_pos]
    rw [List.getElem_append_left h]
    exact h₁ ⟨i.val, h⟩
  · have hlt : i.val - tys₁.length < tys₂.length := by
      have := i.isLt
      simp only [List.length_append] at this
      omega
    simp only [Vector.getElem_append, h, dif_neg, not_false_iff]
    rw [List.getElem_append_right (by omega)]
    exact h₂ ⟨i.val - tys₁.length, hlt⟩


theorem SameTypes.cast
  {tys₁ tys₂ : List Ty} {regs : Vector Register tys₁.length}
  (hTys : tys₁ = tys₂) (hRegs : SameTypes tys₁ regs)
:
  SameTypes tys₂ (regs.cast (by rw [hTys]))
:= by
  subst hTys
  exact hRegs


/-- `poisonRegisters` builds one register per type in `tys`, in order. -/

theorem poisonRegisters_sameTypes (tape : Tape UInt8) (tys : List Ty) :
    SameTypes tys (poisonRegisters tape tys).2 := by
  induction tys generalizing tape with
  | nil =>
    intro i
    exact absurd i.isLt (by simp)
  | cons ty tys ih =>
    simp only [poisonRegisters]
    exact SameTypes.append
      (tys₁ := [ty])
      (fun i => match i with
        | ⟨0, _⟩ => ⟨rfl⟩
        | ⟨_ + 1, hBound⟩ => by simp at hBound)
      (ih (tape := (tape.ask ty.w.size).1))


def Register.apply
  (firstTy secondTy resultTy : Ty)
  (op : TWord firstTy.w.size → TWord secondTy.w.size → TWord resultTy.w.size × TWord 1)
  (r₁ r₂ : Register)
  (hTy₁ : r₁.ty = firstTy) (hTy₂ : r₂.ty = secondTy)
: Vector Register 2 :=
  let word₁ : TWord firstTy.w.size := hTy₁ ▸ r₁.word
  let word₂ : TWord secondTy.w.size := hTy₂ ▸ r₂.word
  let result := op word₁ word₂
  #v[⟨resultTy, result.1⟩, ⟨.i8, result.2⟩]


def Register.uadd
  (w : Width) (r₁ r₂ : Register)
  (hTy₁ : r₁.ty = .unsigned w) (hTy₂ : r₂.ty = .unsigned w)
: Vector Register 2 :=
  Register.apply (.unsigned w) (.unsigned w) (.unsigned w) TWord.uadd r₁ r₂ hTy₁ hTy₂


def Register.iadd
  (w : Width) (r₁ r₂ : Register)
  (hTy₁ : r₁.ty = .signed w) (hTy₂ : r₂.ty = .signed w)
: Vector Register 2 :=
  Register.apply (.signed w) (.signed w) (.signed w) TWord.iadd r₁ r₂ hTy₁ hTy₂


def Register.usub
  (w : Width) (r₁ r₂ : Register)
  (hTy₁ : r₁.ty = .unsigned w) (hTy₂ : r₂.ty = .unsigned w)
: Vector Register 2 :=
  Register.apply (.unsigned w) (.unsigned w) (.unsigned w) TWord.usub r₁ r₂ hTy₁ hTy₂


def Register.isub
  (w : Width) (r₁ r₂ : Register)
  (hTy₁ : r₁.ty = .signed w) (hTy₂ : r₂.ty = .signed w)
: Vector Register 2 :=
  Register.apply (.signed w) (.signed w) (.signed w) TWord.isub r₁ r₂ hTy₁ hTy₂


def Register.ucarry
  (w : Width) (word carry : Register)
  (hWordTy : word.ty = .unsigned w) (hCarryTy : carry.ty = .i8)
: Vector Register 2 :=
  Register.apply (.unsigned w) .i8 (.unsigned w) TWord.ucarry word carry hWordTy hCarryTy


def Register.icarry
  (w : Width) (word carry : Register)
  (hWordTy : word.ty = .signed w) (hCarryTy : carry.ty = .i8)
: Vector Register 2 :=
  Register.apply (.signed w) .i8 (.signed w) TWord.icarry word carry hWordTy hCarryTy


/-- One allocated block of memory: an array of grains. An unwritten
grain is poison. -/

structure HeapBlock where
  grains : Array Grain


/-- State of the machine: `heap` maps a block uid to its block, `none`
meaning the uid is not allocated or was freed. `qHeapAllocs` hands out
fresh uids; once given out, a uid is never reused. -/

structure State where
  heap        : BlockUid → Option HeapBlock
  qHeapAllocs : Nat


def State.empty : State := {
  heap        := fun _ => none
  qHeapAllocs := 0
}


/-- `st` with block `b` set to `v`; `none` removes the block. -/

def State.updateBlock (st : State) (b : BlockUid) (v : Option HeapBlock) : State :=
  { st with heap := fun c => if c = b then v else st.heap c }


/-- `updateBlock` sets the block it is given: reading that same block back
yields exactly what was written. -/

@[simp] theorem State.updateBlock_same (st : State) (b : BlockUid) (v : Option HeapBlock) :
    (st.updateBlock b v).heap b = v := by
  simp [State.updateBlock]


/-- `updateBlock` touches only the block it is given: every other block is
unaffected. -/

@[simp] theorem State.updateBlock_other (st : State) (b c : BlockUid) (v : Option HeapBlock) :
    c ≠ b → (st.updateBlock b v).heap c = st.heap c := by
  intro h
  simp [State.updateBlock, h]


def State.alloc (st : State) {n : Nat} (bytes : Vector UInt8 n) : State × BlockUid :=
  let b : BlockUid := ⟨st.qHeapAllocs⟩
  let newState : State :=
    { st.updateBlock b (some ⟨(Grains.poison bytes).data.toArray⟩) with
      qHeapAllocs := st.qHeapAllocs + 1 }
  (newState, b)

/-- Block `b` is allocated. -/

def State.Allocated (st : State) (b : BlockUid) : Prop :=
  (st.heap b).isSome = true


instance (st : State) (b : BlockUid) : Decidable (st.Allocated b) := by
  unfold State.Allocated; infer_instance


def State.free (st : State) (b : BlockUid) (_ : st.Allocated b) : State :=
  st.updateBlock b none


/-- An allocated block's uid is always below `qHeapAllocs`: the counter is
a valid source of fresh block ids. -/

def State.WF (st : State) : Prop :=
  ∀ b : BlockUid, st.qHeapAllocs ≤ b.uid → st.heap b = none


/-- The empty state has no allocated blocks, so it is trivially
well-formed. -/

theorem State.empty_WF : State.empty.WF := by
  intro b _
  rfl


/-- `alloc` only touches the fresh block and bumps the counter past it,
so well-formedness is preserved. -/

theorem State.alloc_WF (st : State) {n : Nat} (bytes : Vector UInt8 n) :
    st.WF → (st.alloc bytes).1.WF := by
  intro hwf c hc
  simp only [State.alloc] at hc ⊢
  by_cases h : c = (⟨st.qHeapAllocs⟩ : BlockUid)
  · exfalso
    have : c.uid = st.qHeapAllocs := by rw [h]
    omega
  · rw [State.updateBlock_other _ _ _ _ h]
    exact hwf c (by omega)


/-- `free` only clears a block, never allocates one, so well-formedness
is preserved. -/

theorem State.free_WF (st : State) (b : BlockUid) (hb : st.Allocated b) :
    st.WF → (st.free b hb).WF := by
  intro hwf c hc
  simp only [State.free] at hc ⊢
  by_cases h : c = b
  · rw [h, State.updateBlock_same]
  · rw [State.updateBlock_other _ _ _ _ h]
    exact hwf c hc


/-- After `free` the block is dead: a second `free` has no precondition
to discharge. -/

theorem State.free_not_allocated (st : State) (b : BlockUid) (hb : st.Allocated b) :
    ¬ (st.free b hb).Allocated b := by
  simp [State.Allocated, State.free]


/-- `alloc` never hands out the uid of a live block: the fresh id it
returns is unallocated right before the allocation happens. -/

theorem State.alloc_fresh (st : State) {n : Nat} (bytes : Vector UInt8 n) :
    st.WF → st.heap (st.alloc bytes).2 = none := by
  intro hwf
  have h2 : (st.alloc bytes).2 = (⟨st.qHeapAllocs⟩ : BlockUid) := by simp [State.alloc]
  rw [h2]
  exact hwf _ (Nat.le_refl _)


/-- Valid pointer: `null` never is; a `heap b` pointer is valid when block
`b` is allocated and the pointer's offset is inside it. -/

def Pointer.Valid (p : Pointer) (st : State) : Prop :=
  match p.provenance with
  | .null   => False
  | .heap b =>
    match st.heap b with
    | none       => False
    | some block => p.offset < block.grains.size


instance (p : Pointer) (st : State) : Decidable (p.Valid st) := by
  unfold Pointer.Valid
  split <;> first | infer_instance | (split <;> infer_instance)


/-- Byte at pointer `p`. -/

def State.peek (st : State) (p : Pointer) (h : p.Valid st) : Grain :=
  match hprov : p.provenance, h with
  | .null, h   => absurd h (by simp [Pointer.Valid, hprov])
  | .heap b, h =>
    match hb : st.heap b with
    | none       => absurd h (by simp [Pointer.Valid, hprov, hb])
    | some block => block.grains[p.offset]'(by simpa [Pointer.Valid, hprov, hb] using h)


/-- Write the byte at pointer `p`. -/

def State.poke (st : State) (p : Pointer) (v : Grain) (h : p.Valid st) : State :=
  match hprov : p.provenance, h with
  | .null, h   => absurd h (by simp [Pointer.Valid, hprov])
  | .heap b, h =>
    match hb : st.heap b with
    | none       => absurd h (by simp [Pointer.Valid, hprov, hb])
    | some block =>
      have h' : p.offset < block.grains.size := by simpa [Pointer.Valid, hprov, hb] using h
      let newBlk : HeapBlock := ⟨block.grains.set p.offset v h'⟩
      st.updateBlock b (some newBlk)


/-- `p` points into `block`: `null` never does. -/

def State.blockAt (st : State) (p : Pointer) (block : HeapBlock) : Prop :=
  match p.provenance with
  | .null   => False
  | .heap b => st.heap b = some block


/-- `p`'s offset does not run past the end of `block`. Meant to be read
at `p + w.size`: the pointer one past the accessed range. -/

def inbound (p : Pointer) (block : HeapBlock) : Prop :=
  match p.provenance with
  | .null   => False
  | .heap _ => p.offset ≤ block.grains.size


/-- `p`'s offset is a multiple of `w.size`. -/

def aligned (p : Pointer) (w : Width) : Prop :=
  match p.provenance with
  | .null   => False
  | .heap _ => p.offset % w.size = 0


/-- Byte order of multi-byte memory access. A parameter of the machine,
not part of the state: it never changes during a run. -/

inductive Endian
  | little | big
  deriving DecidableEq


/-- `block` with its `w.size` grains at `p.offset` replaced by `regGrains`,
mirroring the load path: `little` writes `regGrains` in memory order, `big`
reverses it first. -/

def storeVal
  (e : Endian) (p : Pointer) (w : Width)
  (regGrains : Grains w.size) (block : HeapBlock)
: HeapBlock :=
  let memGrains : Grains w.size :=
    match e with
    | .little => regGrains
    | .big    => regGrains.reverse
  let grains' : Array Grain :=
    Array.ofFn (fun i : Fin block.grains.size =>
      if h : p.offset ≤ i.val ∧ i.val < p.offset + w.size then
        memGrains.data[i.val - p.offset]'(by omega)
      else
        block.grains[i])
  ⟨grains'⟩


/-- `st` with the block at `p`'s provenance replaced by `block`; a no-op
if `p` is `null`, unreachable whenever `st.blockAt p _` holds. -/

def setBlockAt (st : State) (p : Pointer) (block : HeapBlock) : State :=
  match p.provenance with
  | .null   => st
  | .heap b => st.updateBlock b (some block)


inductive Abort
  | ub
  | fuel
  deriving Repr, DecidableEq


abbrev VM := ExceptT Abort (StateM $ State × Oracle)


def VM.run {α : Type} (m : VM α) (st : State) (oracle : Oracle)
: Except Abort α × State × Oracle :=
  (ExceptT.run m).run (st, oracle)


theorem VM.run_bind
  {α β : Type} (action : VM α) (continuation : α → VM β)
  (st : State) (oracle : Oracle)
:
  (action >>= continuation).run st oracle = match action.run st oracle with
    | (.ok value, st₁, oracle₁) => (continuation value).run st₁ oracle₁
    | (.error abort, st₁, oracle₁) => (.error abort, st₁, oracle₁)
:= by
  simp only [VM.run, ExceptT.run_bind, StateT.run_bind]
  obtain ⟨result, st₁, oracle₁⟩ := StateT.run (ExceptT.run action) (st, oracle)
  cases result <;> rfl


/-- `get` returns the state and the oracle and changes nothing. -/

theorem VM.run_get (st : State) (oracle : Oracle) :
    (get : VM (State × Oracle)).run st oracle = (.ok (st, oracle), st, oracle) := rfl


/-- `set` replaces both the state and the oracle. -/

theorem VM.run_set (s : State × Oracle) (st : State) (oracle : Oracle) :
    (set s : VM Unit).run st oracle = (.ok (), s.1, s.2) := rfl


/-- `pure` returns the value and changes nothing. -/

theorem VM.run_pure {α : Type} (value : α) (st : State) (oracle : Oracle) :
    (pure value : VM α).run st oracle = (.ok value, st, oracle) := rfl


/-- Instructions of the machine. -/

inductive Instruction
  | load | store | alloc | copy | uadd | iadd | usub | isub | ucarry | icarry


def Instruction.signature : Instruction → Signature
  | .load => {
      Params := Ty
      guard  := fun _ => True
      inps   := fun _ => [.ptr]
      outs   := fun t => [t]
    }
  | .store => {
      Params := Ty
      guard  := fun _ => True
      inps   := fun t => [.ptr, t]
      outs   := fun _ => []
    }
  | .alloc => {
      Params := Unit
      guard  := fun _ => True
      inps   := fun _ => [⟨.sz, .unsigned⟩]
      outs   := fun _ => [.ptr]
    }
  | .copy => Signature.copy
  | .uadd => Signature.arithmetic .unsigned
  | .iadd => Signature.arithmetic .signed
  | .usub => Signature.arithmetic .unsigned
  | .isub => Signature.arithmetic .signed
  | .ucarry => Signature.carry .unsigned
  | .icarry => Signature.carry .signed


def Instruction.plan.apply
  {firstTy secondTy resultTy : Ty}
  (op : TWord firstTy.w.size → TWord secondTy.w.size → TWord resultTy.w.size × TWord 1)
  (inps : Vector Register 2)
  (hInpTypes : SameTypes [firstTy, secondTy] inps)
: VM { outs : Vector Register 2 // SameTypes [resultTy, .i8] outs } :=
  let hFirst  := (hInpTypes ⟨0, by simp⟩).same_ty
  let hSecond := (hInpTypes ⟨1, by simp⟩).same_ty
  let results := Register.apply firstTy secondTy resultTy op inps[0] inps[1] hFirst hSecond
  have hOutTypes : SameTypes [resultTy, .i8] results := SameTypes.pair ⟨rfl⟩ ⟨rfl⟩
  pure ⟨results, hOutTypes⟩


def Instruction.plan (_e : Endian)
  (instr : Instruction) (params : instr.signature.Params)
  (hGuard : instr.signature.guard params)
  (inps : Vector Register (instr.signature.inps params).length)
  (hInpTypes : SameTypes (instr.signature.inps params) inps)
: VM { outs : Vector Register (instr.signature.outs params).length //
       SameTypes (instr.signature.outs params) outs } :=
  match instr, params, hGuard, inps, hInpTypes with
  | .copy, _, _,      inps, hInpTypes => pure ⟨inps, hInpTypes⟩
  | .uadd, _, _,      inps, hInpTypes => Instruction.plan.apply TWord.uadd inps hInpTypes
  | .iadd, _, _,      inps, hInpTypes => Instruction.plan.apply TWord.iadd inps hInpTypes
  | .usub, _, _,      inps, hInpTypes => Instruction.plan.apply TWord.usub inps hInpTypes
  | .isub, _, _,      inps, hInpTypes => Instruction.plan.apply TWord.isub inps hInpTypes
  | .ucarry, _, _,    inps, hInpTypes => Instruction.plan.apply (secondTy := .i8) TWord.ucarry inps hInpTypes
  | .icarry, _, _,    inps, hInpTypes => Instruction.plan.apply (secondTy := .i8) TWord.icarry inps hInpTypes
  | _,    _, _,      _,    _         => throw .ub


structure Frame where
  args : List Ty
  rets : List Ty
  auxs : List Ty


def Frame.vars (frame : Frame) : List Ty := frame.args ++ frame.rets ++ frame.auxs

abbrev Slot (frame : Frame) : Type := Fin frame.vars.length


structure Op.Raw (frame : Frame) where
  instr  : Instruction
  params : instr.signature.Params
  inps   : List (Slot frame)
  outs   : List (Slot frame)


structure Op.Raw.WF {frame : Frame} (s : Op.Raw frame) : Prop where
  valid_params : s.instr.signature.guard s.params
  same_inps    : s.inps.map frame.vars.get = s.instr.signature.inps s.params
  same_outs    : s.outs.map frame.vars.get = s.instr.signature.outs s.params


instance {frame : Frame} (s : Op.Raw frame) : Decidable s.WF :=
  decidable_of_iff
    (s.instr.signature.guard s.params ∧
      s.inps.map frame.vars.get = s.instr.signature.inps s.params ∧
      s.outs.map frame.vars.get = s.instr.signature.outs s.params)
    ⟨fun ⟨g, i, o⟩ => ⟨g, i, o⟩, fun ⟨g, i, o⟩ => ⟨g, i, o⟩⟩


def Op (frame : Frame) := { s : Op.Raw frame // s.WF }

abbrev Op.instr {frame : Frame} (s : Op frame) : Instruction := s.val.instr
abbrev Op.params {frame : Frame} (s : Op frame) : s.instr.signature.Params := s.val.params
abbrev Op.inps {frame : Frame} (s : Op frame) : List (Slot frame) := s.val.inps
abbrev Op.outs {frame : Frame} (s : Op frame) : List (Slot frame) := s.val.outs


def Frame.gather {frame : Frame} {α : Type} (contents : Vector α frame.vars.length)
  (slots : List (Slot frame)) : Vector α slots.length :=
  Vector.ofFn fun i => contents[slots[i]]

def Frame.scatter {frame : Frame} {α : Type} (contents : Vector α frame.vars.length)
  (slots : List (Slot frame)) (values : Vector α slots.length)
: Vector α frame.vars.length :=
  match slots, values with
  | [], _ => contents
  | slot :: slots, values =>
    Frame.scatter (contents.set slot.val values[0] slot.isLt) slots values.tail

@[simp] theorem Frame.scatter_get_of_not_mem {frame : Frame}
  (regs : Vector Register frame.vars.length) (slots : List (Slot frame))
  (values : Vector Register slots.length) (slot : Slot frame) (hNotMem : slot ∉ slots)
:
  (Frame.scatter regs slots values)[slot] = regs[slot]
:= by
  induction slots generalizing regs with
  | nil => rfl
  | cons head slots ih =>
    have hNotMemTail : slot ∉ slots := fun h => hNotMem (List.mem_cons_of_mem head h)
    have hNeHead : slot ≠ head := fun h => hNotMem (h ▸ List.mem_cons_self)
    unfold Frame.scatter
    rw [ih (regs.set head.val values[0] head.isLt) values.tail hNotMemTail]
    exact Vector.getElem_set_ne head.isLt slot.isLt (Fin.val_ne_of_ne hNeHead.symm)

@[simp] theorem Frame.scatter_get_of_mem {frame : Frame}
  (regs : Vector Register frame.vars.length) (slots : List (Slot frame))
  (values : Vector Register slots.length) (slot : Slot frame)
  (hNodup : slots.Nodup) (hMem : slot ∈ slots)
:
  (Frame.scatter regs slots values)[slot] = values[slots.idxOf slot]'(List.idxOf_lt_length_of_mem hMem)
:= by
  induction slots generalizing regs with
  | nil => simp at hMem
  | cons head slots ih =>
    have hNodupTail : slots.Nodup := hNodup.of_cons
    have hHeadNotMemTail : head ∉ slots := (List.nodup_cons.mp hNodup).1
    unfold Frame.scatter
    by_cases heq : slot = head
    · subst heq
      rw [Frame.scatter_get_of_not_mem (regs.set slot.val values[0] slot.isLt) slots values.tail slot hHeadNotMemTail]
      simp [List.idxOf_cons_self]
    · have hMemTail : slot ∈ slots := (List.mem_cons.mp hMem).resolve_left heq
      rw [ih (regs.set head.val values[0] head.isLt) values.tail hNodupTail hMemTail]
      have hbeq : (head == slot) = false := beq_eq_false_iff_ne.mpr (Ne.symm heq)
      simp [List.idxOf_cons, hbeq, Nat.add_comm]

theorem Frame.scatter_sameTypes {frame : Frame}
  (regs : Vector Register frame.vars.length)
  (slots : List (Slot frame))
  (values : Vector Register slots.length)
  (hRegs : SameTypes frame.vars regs)
  (hVals : ∀ i : Fin slots.length, values[i].Fits frame.vars[slots[i]])
: SameTypes frame.vars (Frame.scatter regs slots values)
:= by
  induction slots generalizing regs with
  | nil => exact hRegs
  | cons slot slots ih =>
    unfold Frame.scatter
    apply ih (regs.set slot.val values[0] slot.isLt) values.tail
    · intro other
      by_cases heq : other = slot
      · have hset : (regs.set slot.val values[0] slot.isLt)[other] = values[0] := by
          simp only [heq]; exact Vector.getElem_set_self slot.isLt
        rw [hset, heq]
        simpa using hVals ⟨0, Nat.succ_pos _⟩
      · have hset : (regs.set slot.val values[0] slot.isLt)[other] = regs[other] :=
          Vector.getElem_set_ne slot.isLt other.isLt (Fin.val_ne_of_ne (fun h => heq h.symm))
        rw [hset]
        exact hRegs other
    · intro i
      simpa [Fin.succ, Nat.add_comm] using hVals i.succ

abbrev Frame.Assert (frame : Frame) : Type := Vector Register frame.vars.length → State → Prop


abbrev Inventory (frame : Frame) : Type := Vector (Option Register) frame.vars.length

def Inventory.Describes
  {frame : Frame}
  (inventory : Inventory frame)
  (regs : Vector Register frame.vars.length)
: Prop :=
  ∀ (slot : Slot frame) (reg : Register), inventory[slot] = some reg → regs[slot] = reg

theorem Inventory.describes_set
  {frame : Frame}
  (inventory : Inventory frame)
  (regs : Vector Register frame.vars.length)
  (slot : Slot frame)
  (reg : Register)
  (hDescribes : inventory.Describes regs)
:
  Inventory.Describes
    (inventory.set slot.val (some reg) slot.isLt)
    (regs.set slot.val reg slot.isLt)
:= by
  intro other val hval
  by_cases heq : other = slot
  · have hWritten : (inventory.set slot.val (some reg) slot.isLt)[other] = some reg := by
      rw [heq]; exact Vector.getElem_set_self slot.isLt
    rw [hWritten] at hval
    have hvalEq : val = reg := (Option.some.inj hval).symm
    rw [hvalEq, heq]
    exact Vector.getElem_set_self slot.isLt
  · have hInvUnchanged : (inventory.set slot.val (some reg) slot.isLt)[other] = inventory[other] :=
      Vector.getElem_set_ne slot.isLt other.isLt (Fin.val_ne_of_ne (fun h => heq h.symm))
    rw [hInvUnchanged] at hval
    have hRegsUnchanged : (regs.set slot.val reg slot.isLt)[other] = regs[other] :=
      Vector.getElem_set_ne slot.isLt other.isLt (Fin.val_ne_of_ne (fun h => heq h.symm))
    rw [hRegsUnchanged]
    exact hDescribes other val hval

theorem Inventory.describes_scatter
  {frame : Frame}
  (inventory : Inventory frame)
  (regs : Vector Register frame.vars.length)
  (slots : List $ Slot frame)
  (values : Vector Register slots.length)
  (hDescribes : inventory.Describes regs)
:
  Inventory.Describes
    (Frame.scatter inventory slots $ values.map some)
    (Frame.scatter regs slots values)
:= by
  induction slots generalizing inventory regs with
  | nil => exact hDescribes
  | cons head slots ih =>
    unfold Frame.scatter
    have hHead : (values.map some)[0] = some values[0] := by simp
    have hTail : (values.map some).tail = values.tail.map some := by
      apply Vector.ext
      intro i hi
      simp
    rw [hHead, hTail]
    exact ih (inventory.set head.val (some values[0]) head.isLt) (regs.set head.val values[0] head.isLt)
      values.tail (Inventory.describes_set inventory regs head values[0] hDescribes)


theorem Op.outs_length {frame : Frame} (s : Op frame) :
    (s.instr.signature.outs s.params).length = s.outs.length := by
  simpa using (congrArg List.length s.property.same_outs).symm


theorem Op.outs_fit {frame : Frame} (s : Op frame)
  (outs : Vector Register (s.instr.signature.outs s.params).length)
  (hOutTypes : SameTypes (s.instr.signature.outs s.params) outs)
: ∀ i : Fin s.outs.length,
    (outs.cast s.outs_length)[i].Fits frame.vars[s.outs[i]]
:= by
  intro i
  have hOutsLenEq := s.outs_length.symm
  have hIdxLt : i.val < (s.instr.signature.outs s.params).length := by omega
  have hFit := hOutTypes ⟨i.val, hIdxLt⟩
  have hCast : (outs.cast s.outs_length)[i] = _ :=
    Vector.getElem_cast i.isLt
  rw [hCast]
  have hMap : (s.outs.map frame.vars.get)[i.val]'(by simp) = frame.vars[s.outs[i.val]] :=
    List.getElem_map frame.vars.get
  have hMapElemEq := List.getElem_of_eq s.property.same_outs (i := i.val) (by simp)
  simpa [hMapElemEq.symm.trans hMap] using hFit


theorem Op.inps_length {frame : Frame} (s : Op frame) :
    s.inps.length = (s.instr.signature.inps s.params).length := by
  simpa using congrArg List.length s.property.same_inps


theorem Op.inps_fit {frame : Frame} (s : Op frame)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: SameTypes (s.instr.signature.inps s.params) ((Frame.gather regs s.inps).cast s.inps_length)
:= by
  intro i
  have hCast : ((Frame.gather regs s.inps).cast s.inps_length)[i] = _ :=
    Vector.getElem_cast i.isLt
  rw [hCast]
  have hIdxLt : (i : Nat) < s.inps.length := by
    have hLenEq := s.inps_length
    have hIdxSig := i.isLt
    omega
  have hGather : (Frame.gather regs s.inps)[(i : Nat)]'hIdxLt
      = regs[s.inps[(i : Nat)]'hIdxLt] := by
    simp [Frame.gather, Vector.getElem_ofFn]
  rw [hGather]
  have hFits := hTypes (s.inps[(i : Nat)]'hIdxLt)
  have hMap : (s.inps.map frame.vars.get)[(i : Nat)]'(by simpa using hIdxLt)
      = frame.vars[s.inps[(i : Nat)]'hIdxLt] :=
    List.getElem_map frame.vars.get
  have hMapElemEq := List.getElem_of_eq s.property.same_inps (i := (i : Nat)) (by simpa using hIdxLt)
  simpa [hMap.symm.trans hMapElemEq] using hFits


def Op.plan
  (e : Endian) {frame : Frame} (s : Op frame)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: VM { regs₁ : Vector Register frame.vars.length // SameTypes frame.vars regs₁ } := do
  let inps := (Frame.gather regs s.inps).cast s.inps_length
  let ⟨outs, hOutTypes⟩ ←
    Instruction.plan e s.instr s.params s.property.valid_params inps (s.inps_fit regs hTypes)
  have hOutsFit := s.outs_fit outs hOutTypes
  let outs := outs.cast s.outs_length
  pure ⟨Frame.scatter regs s.outs outs,
    Frame.scatter_sameTypes regs s.outs outs hTypes hOutsFit⟩


inductive Relation where
  | eq | lt | gt | le | ge


def Relation.Accepts : Relation → Int → Prop
  | .eq, number => number = 0
  | .lt, number => number < 0
  | .gt, number => number > 0
  | .le, number => number ≤ 0
  | .ge, number => number ≥ 0


instance (relation : Relation) (number : Int) : Decidable (relation.Accepts number) :=
  match relation with
  | .eq => inferInstanceAs (Decidable (number = 0))
  | .lt => inferInstanceAs (Decidable (number < 0))
  | .gt => inferInstanceAs (Decidable (number > 0))
  | .le => inferInstanceAs (Decidable (number ≤ 0))
  | .ge => inferInstanceAs (Decidable (number ≥ 0))


inductive Stmt (frame : Frame) where
  | op (op : Op frame)
  | ite (slot : Slot frame) (hNumeric : frame.vars[slot].f ≠ .raw)
      (relation : Relation) (thenBody elseBody : List (Stmt frame))


abbrev Body (frame : Frame) : Type := List (Stmt frame)


mutual

def Stmt.plan
  (e : Endian) {frame : Frame} (stmt : Stmt frame)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: VM { regs₁ : Vector Register frame.vars.length // SameTypes frame.vars regs₁ } :=
  match stmt with
  | .op operation => operation.plan e regs hTypes
  | .ite slot hNumeric relation thenBody elseBody =>
    let number := regs[slot].toInt (by rw [(hTypes slot).same_ty]; exact hNumeric)
    if relation.Accepts number
      then plan e thenBody regs hTypes
      else plan e elseBody regs hTypes
termination_by structural stmt


def plan
  (e : Endian) {frame : Frame}
  (body : Body frame)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: VM { regs₁ : Vector Register frame.vars.length // SameTypes frame.vars regs₁ } :=
  match body with
  | [] => pure ⟨regs, hTypes⟩
  | stmt :: rest => do
    let regs₁ ← stmt.plan e regs hTypes
    plan e rest regs₁.val regs₁.property
termination_by structural body

end


mutual

def Stmt.outs {frame : Frame} (stmt : Stmt frame) : List (Slot frame) :=
  match stmt with
  | .op operation => operation.outs
  | .ite _ _ _ thenBody elseBody => Body.outs thenBody ++ Body.outs elseBody
termination_by structural stmt


def Body.outs {frame : Frame} (body : Body frame) : List (Slot frame) :=
  match body with
  | [] => []
  | stmt :: rest => stmt.outs ++ Body.outs rest
termination_by structural body

end


def Body.Triple
  (e : Endian) {frame : Frame}
  (P : Frame.Assert frame) (body : Body frame) (Q : Frame.Assert frame)
: Prop :=
  ∀ regs (hTypes : SameTypes frame.vars regs) st oracle, P regs st →
    (∀ regs' st' oracle', (plan e body regs hTypes).run st oracle = (.ok regs', st', oracle') → Q regs'.val st')


def Body.AHalts
  (e : Endian) {frame : Frame}
  (P : Frame.Assert frame) (body : Body frame)
: Prop :=
  ∀ regs (hTypes : SameTypes frame.vars regs) st oracle, P regs st →
    ∃ regs' st' oracle', (plan e body regs hTypes).run st oracle = (.ok regs', st', oracle')


theorem Body.ahalts_nil
  (e : Endian) {frame : Frame} (P : Frame.Assert frame)
:
  Body.AHalts e P []
:= by
  intro regs hTypes st oracle hP
  exact ⟨⟨regs, hTypes⟩, st, oracle, rfl⟩


theorem Body.ahalts_cons
  (e : Endian) {frame : Frame} (P R : Frame.Assert frame)
  (stmt : Stmt frame) (body : Body frame)
:
  Body.AHalts e P [stmt] →
  Body.Triple e P [stmt] R →
  Body.AHalts e R body →
  Body.AHalts e P (stmt :: body)
:= by
  intro hAHalts1 hPR hAHalts2 regs hTypes st oracle hP
  rcases hStep : (stmt.plan e regs hTypes).run st oracle with ⟨stepResult, st₁, oracle₁⟩
  cases stepResult with
  | ok regs₁ =>
    have hSingletonRun : (plan e [stmt] regs hTypes).run st oracle = (.ok regs₁, st₁, oracle₁) := by
      simp only [plan, VM.run_bind, hStep]
      rfl
    have hR := hPR regs hTypes st oracle hP regs₁ st₁ oracle₁ hSingletonRun
    obtain ⟨regs', st', oracle', hrun2⟩ := hAHalts2 regs₁.val regs₁.property st₁ oracle₁ hR
    refine ⟨regs', st', oracle', ?_⟩
    simp only [plan, VM.run_bind, hStep]
    exact hrun2
  | error abort =>
    exfalso
    obtain ⟨regs₁', st₁', oracle₁', hrun1⟩ := hAHalts1 regs hTypes st oracle hP
    have hErrorRun : (plan e [stmt] regs hTypes).run st oracle = (.error abort, st₁, oracle₁) := by
      simp only [plan, VM.run_bind, hStep]
    rw [hErrorRun] at hrun1
    simp at hrun1


theorem Body.ahalts_conseq
  (e : Endian) {frame : Frame} (P P' : Frame.Assert frame)
  (body : Body frame)
:
  (∀ regs st, P regs st → P' regs st) →
  Body.AHalts e P' body →
  Body.AHalts e P body
:= by
  intro hPP' hAHalts regs hTypes st oracle hP
  exact hAHalts regs hTypes st oracle (hPP' regs st hP)


theorem Body.triple_nil
  (e : Endian) {frame : Frame} (P Q : Frame.Assert frame)
:
  (∀ regs st, P regs st → Q regs st) →
  Body.Triple e P [] Q
:= by
  intro hPQ regs hTypes st oracle hP regs' st' oracle' hrun
  simp [plan, VM.run] at hrun
  obtain ⟨rfl, rfl, rfl⟩ := hrun
  exact hPQ regs st hP

theorem Body.triple_cons
  (e : Endian) {frame : Frame} (P R Q : Frame.Assert frame)
  (stmt : Stmt frame) (body : Body frame)
:
  Body.Triple e P [stmt] R →
  Body.Triple e R body Q →
  Body.Triple e P (stmt :: body) Q
:= by
  intro hPR hRQ regs hTypes st oracle hP regs' st' oracle' hrun
  simp only [plan] at hrun
  rw [VM.run_bind] at hrun
  rcases hStep : (stmt.plan e regs hTypes).run st oracle with ⟨stepResult, st₁, oracle₁⟩
  cases stepResult with
  | ok regs₁ =>
    rw [hStep] at hrun
    have hSingletonRun : (plan e [stmt] regs hTypes).run st oracle = (.ok regs₁, st₁, oracle₁) := by
      simp only [plan, VM.run_bind, hStep]
      rfl
    have hR := hPR regs hTypes st oracle hP regs₁ st₁ oracle₁ hSingletonRun
    exact hRQ regs₁.val regs₁.property st₁ oracle₁ hR regs' st' oracle' hrun
  | error abort =>
    rw [hStep] at hrun
    simp at hrun

theorem Body.triple_conseq
  (e : Endian) {frame : Frame} (P P' Q Q' : Frame.Assert frame)
  (body : Body frame)
:
  (∀ regs st, P regs st → P' regs st) →
  Body.Triple e P' body Q' →
  (∀ regs st, Q' regs st → Q regs st) →
  Body.Triple e P body Q
:= by
  intro hPP' hTriple hQ'Q regs hTypes st oracle hP
  intro regs' st' oracle' hrun
  exact hQ'Q regs' st' (hTriple regs hTypes st oracle (hPP' regs st hP) regs' st' oracle' hrun)

theorem Body.triple_unwritten
  (e : Endian)
  {frame : Frame}
  {slot : Slot frame}
  {reg : Register}
  (body : Body frame)
  (hUnwritten : slot ∉ Body.outs body)
:
  Body.Triple e (fun regs _ => regs[slot] = reg) body (fun regs _ => regs[slot] = reg)
:= by
  match body with
  | [] => exact Body.triple_nil e _ _ fun _ _ hReg => hReg
  | .op _ :: rest =>
    simp only [Body.outs, Stmt.outs, List.mem_append, not_or] at hUnwritten
    refine Body.triple_cons e _ _ _ _ _ ?_ (Body.triple_unwritten e rest hUnwritten.2)
    grind [Body.Triple, plan, Stmt.plan, Op.plan, VM.run_bind, VM.run_pure,
      Frame.scatter_get_of_not_mem]
  | .ite _ _ _ thenBody elseBody :: rest =>
    simp only [Body.outs, Stmt.outs, List.mem_append, not_or] at hUnwritten
    refine Body.triple_cons e _ _ _ _ _ ?_ (Body.triple_unwritten e rest hUnwritten.2)
    intro regs hTypes
    simp only [plan, Stmt.plan, Subtype.eta, bind_pure]
    split
    · exact Body.triple_unwritten e thenBody hUnwritten.1.1 regs hTypes
    · exact Body.triple_unwritten e elseBody hUnwritten.1.2 regs hTypes

structure Fn where
  frame  : Frame
  legend : Vector (Option String) frame.vars.length
  body   : Body frame

def Fn.outputNames (f : Fn) (op : Op f.frame) : List (Option String) :=
  op.outs.map fun slot => f.legend[slot]


/-- Arguments fill the leading cells; `rets` and `auxs` start as poison,
each byte read off `oracle.poison` in turn. Only `oracle` changes. -/

def Fn.enter (f : Fn) (args : Vector Register f.frame.args.length) (oracle : Oracle)
: Oracle × Vector Register f.frame.vars.length :=
  let (poison, locals) := poisonRegisters oracle.poison (f.frame.rets ++ f.frame.auxs)
  ({ oracle with poison := poison },
    (args ++ locals).cast (by simp only [Frame.vars, List.length_append]; omega))

def Fn.leave (f : Fn) (regs' : Vector Register f.frame.vars.length)
  (i : Fin f.frame.rets.length) : Register :=
  regs'[f.frame.args.length + i.val]'(by have := i.isLt; simp [Frame.vars]; omega)


theorem Fn.enter_types
  (f : Fn)
  (args : Vector Register f.frame.args.length)
  (hArgTypes : SameTypes f.frame.args args)
  (oracle : Oracle)
:
  SameTypes f.frame.vars (f.enter args oracle).2
:= SameTypes.cast (List.append_assoc ..).symm
    (SameTypes.append hArgTypes (poisonRegisters_sameTypes oracle.poison _))


def Fn.plan
  (e : Endian) (f : Fn)
  (args : Vector Register f.frame.args.length)
  (hArgTypes : SameTypes f.frame.args args)
: VM (Vector Register f.frame.rets.length) := do
  let (st, oracle) ← get
  let entered := f.enter args oracle
  set (st, entered.1)
  let regs' ← Monda.plan e f.body entered.2 (Fn.enter_types f args hArgTypes oracle)
  pure (Vector.ofFn (Fn.leave f regs'.val))


abbrev Fn.Pre (f : Fn) : Type :=
  Vector Register f.frame.args.length → State → Prop

abbrev Fn.Post (f : Fn) : Type :=
  Vector Register f.frame.rets.length → State → Prop

def Fn.Triple
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
  (Q : Vector Register f.frame.rets.length → State → Prop)
: Prop :=
  ∀ args (hArgTypes : SameTypes f.frame.args args) st oracle, P args st →
    (∀ rets st' oracle', (f.plan e args hArgTypes).run st oracle = (.ok rets, st', oracle') → Q rets st')

def Fn.AHalts
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
: Prop :=
  ∀ args (hArgTypes : SameTypes f.frame.args args) st oracle, P args st →
    ∃ rets st' oracle', (f.plan e args hArgTypes).run st oracle = (.ok rets, st', oracle')

theorem Fn.ahalts_of_body
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
:
  Body.AHalts e
    (fun regs st => ∃ args oracle, regs = (f.enter args oracle).2 ∧ P args st)
    f.body →
  Fn.AHalts e f P
:= by
  intro hFrameAHalts args hArgTypes st oracle hP
  have hTypes := Fn.enter_types f args hArgTypes oracle
  obtain ⟨regs', st', oracle', hrun⟩ :=
    hFrameAHalts (f.enter args oracle).2 hTypes st (f.enter args oracle).1 ⟨args, oracle, rfl, hP⟩
  refine ⟨Vector.ofFn (Fn.leave f regs'), st', oracle', ?_⟩
  simp only [Fn.plan, VM.run_bind, VM.run_get, VM.run_set, hrun]
  rfl

theorem Fn.triple_of_body
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
  (Q : Vector Register f.frame.rets.length → State → Prop)
:
  Body.Triple e
    (fun regs st => ∃ args oracle, regs = (f.enter args oracle).2 ∧ P args st)
    f.body
    (fun regs st => Q (Vector.ofFn (Fn.leave f regs)) st) →
  Fn.Triple e f P Q
:= by
  intro hFrameTriple args hArgTypes st oracle hP rets st' oracle' hrun
  have hTypes := Fn.enter_types f args hArgTypes oracle
  rcases hStep : (Monda.plan e f.body (f.enter args oracle).2 hTypes).run st (f.enter args oracle).1
    with ⟨stepResult, st₁, oracle₁⟩
  cases stepResult with
  | ok regs' =>
    have hFullRun :
        (f.plan e args hArgTypes).run st oracle
          = (.ok (Vector.ofFn (Fn.leave f regs')), st₁, oracle₁) := by
      simp only [Fn.plan, VM.run_bind, VM.run_get, VM.run_set, hStep]
      rfl
    rw [hFullRun] at hrun
    injection hrun with hv hRest
    injection hRest with hst hOracle
    injection hv with hv
    subst hv
    subst hst
    subst hOracle
    exact hFrameTriple (f.enter args oracle).2 hTypes st (f.enter args oracle).1
      ⟨args, oracle, rfl, hP⟩ regs' st₁ oracle₁ hStep
  | error abort =>
    have hFullRun : (f.plan e args hArgTypes).run st oracle = (.error abort, st₁, oracle₁) := by
      simp only [Fn.plan, VM.run_bind, VM.run_get, VM.run_set, hStep]
    rw [hFullRun] at hrun
    simp at hrun


def Inventory.enter
  (f : Fn)
  (args : Vector Register f.frame.args.length)
: Inventory f.frame :=
  Vector.ofFn fun slot =>
    if h : slot.val < f.frame.args.length
      then some args[slot.val]
      else none

theorem Inventory.describes_enter
  (f : Fn)
  (args : Vector Register f.frame.args.length)
  (oracle : Oracle)
:
  (Inventory.enter f args).Describes (f.enter args oracle).2
:= by
  intro slot reg hslot
  unfold Inventory.enter at hslot
  simp only [Fin.getElem_fin, Vector.getElem_ofFn] at hslot
  simp only [Fn.enter, Fin.getElem_fin, Vector.getElem_cast]
  by_cases hIsArg : slot.val < f.frame.args.length
  · rw [dif_pos hIsArg] at hslot
    rw [Vector.getElem_append_left hIsArg]
    exact Option.some.inj hslot
  · rw [dif_neg hIsArg] at hslot
    simp at hslot

theorem Fn.triple_of_inventory
  (e : Endian) (f : Fn)
  (P : f.Pre)
  (Q : Vector Register f.frame.rets.length → State → Prop)
  (hBody : ∀ args st, P args st →
    Body.Triple e
      (fun regs _ => (Inventory.enter f args).Describes regs)
      f.body
      (fun regs st' => Q (Vector.ofFn $ Fn.leave f regs) st'))
:
  Fn.Triple e f P Q
:= by
  apply Fn.triple_of_body
  intro regs hTypes st oracle hP
  obtain ⟨args, oracle', rfl, hPargs⟩ := hP
  exact hBody args st hPargs (f.enter args oracle').2 hTypes st oracle (Inventory.describes_enter f args oracle')

open Lean Meta in
partial def readEntries (list : Expr) : MetaM (List Expr) := do
  let_expr List.cons _ entry rest := (← whnf list) | return []
  let entry ← whnf entry
  let entry ← if entry.isAppOf ``Option.some
    then pure (mkApp entry.appFn! (← whnf entry.appArg!))
    else pure entry
  return entry :: (← readEntries rest)

open Lean Meta Elab Tactic in
elab "compute_inventory" : tactic => withMainContext do
  let triple ← whnfCore (← getMainTarget)
  let some describes := triple.find? (·.isAppOf ``Inventory.Describes)
    | throwError "compute_inventory: no inventory in the goal"
  let inventory := describes.getArg! 1
  let_expr Vector entryType size := (← whnfR (← inferType inventory))
    | throwError "compute_inventory: inventory is not a vector"
  let entries ← readEntries (← mkAppM ``Vector.toList #[inventory])
  let array ← mkArrayLit entryType entries
  let computed ← mkAppOptM ``Vector.mk #[some entryType, some size, some array, some (← mkEqRefl size)]
  let target := triple.replace fun part => if part == inventory then some computed else none
  replaceMainGoal [← (← getMainGoal).change target]

open Lean Elab Tactic in
elab "derive_ranges" : tactic => withMainContext do
  for fact in ← getLCtx do
    let type ← instantiateMVars fact.type
    let holds ← Term.exprToSyntax fact.toExpr
    if type.isAppOf ``Register.HoldsNat then
      evalTactic (← `(tactic| (
        have hRange := Register.HoldsNat.range $holds
        simp [Width.size] at hRange)))
    else if type.isAppOf ``Register.HoldsInt then
      evalTactic (← `(tactic| (
        have hRange := Register.HoldsInt.range $holds
        simp [Width.size, CWord.minInt, CWord.maxInt] at hRange)))

macro "step_enter" : tactic => `(tactic| (
  apply Fn.triple_of_inventory
  intro args st pre
  repeat obtain ⟨_, pre⟩ : _ ∧ _ := pre
  subst args
  try clear st
  compute_inventory
  derive_ranges))


def Inventory.leave
  (f : Fn)
  (inventory : Inventory f.frame)
  (i : Fin f.frame.rets.length)
: Option Register :=
  inventory[f.frame.args.length + i.val]'(by have := i.isLt; simp [Frame.vars]; omega)

theorem Body.triple_nil_inventory
  (e : Endian) (f : Fn)
  (Q : Vector Register f.frame.rets.length → State → Prop)
  {inventory : Inventory f.frame}
  (hPost : ∀ (rets : Vector Register f.frame.rets.length) st,
    Q (Vector.ofFn fun i => (Inventory.leave f inventory i).getD rets[i]) st)
:
  Body.Triple e
    (fun regs _ => inventory.Describes regs)
    []
    (fun regs st => Q (Vector.ofFn $ Fn.leave f regs) st)
:= by
  apply Body.triple_nil
  intro regs st hDescribes
  have hQ := hPost (Vector.ofFn (Fn.leave f regs)) st
  have hEq : Vector.ofFn (fun i => (Inventory.leave f inventory i).getD (Vector.ofFn (Fn.leave f regs))[i])
      = Vector.ofFn (Fn.leave f regs) := by
    congr 1
    funext i
    simp only [Fin.getElem_fin, Vector.getElem_ofFn, Fin.eta]
    cases hcase : Inventory.leave f inventory i with
    | none => simp
    | some reg =>
      simp only [Option.getD_some]
      unfold Inventory.leave at hcase
      unfold Fn.leave
      exact (hDescribes ⟨f.frame.args.length + i.val, by have := i.isLt; simp [Frame.vars]; omega⟩ reg hcase).symm
  rwa [hEq] at hQ

theorem Body.triple_nil_known
  (e : Endian)
  {frame : Frame}
  {inventory : Inventory frame}
  {Known : Inventory frame → Prop}
  (hKnown : Known inventory)
:
  Body.Triple e
    (fun regs _ => inventory.Describes regs)
    []
    (fun regs _ => ∃ inventory₁, Known inventory₁ ∧ inventory₁.Describes regs)
:= Body.triple_nil e _ _ fun _ _ hDescribes => ⟨inventory, hKnown, hDescribes⟩

macro "step_finalize" : tactic => `(tactic| first
  | (apply Body.triple_nil_inventory
     intro rets st
     and_intros
     all_goals try refine Register.HoldsNat.of_eq (by assumption) ?_
     all_goals try refine Register.HoldsInt.of_eq (by assumption) ?_
     all_goals (try clear st; try clear rets))
  | (apply Body.triple_nil_known
     repeat apply Exists.intro
     refine And.intro rfl ?_
     repeat refine And.intro (by assumption) ?_
     and_intros))


theorem Fn.total_of_triple_ahalts
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
  (Q : Vector Register f.frame.rets.length → State → Prop)
  (hTriple : Fn.Triple e f P Q)
  (hAHalts : Fn.AHalts e f P)
:
  ∀ args (hArgTypes : SameTypes f.frame.args args) st oracle, P args st →
    ∃ rets st' oracle', (f.plan e args hArgTypes).run st oracle = (.ok rets, st', oracle') ∧ Q rets st'
:= by
  intro args hArgTypes st oracle hP
  obtain ⟨rets, st', oracle', hrun⟩ := hAHalts args hArgTypes st oracle hP
  exact ⟨rets, st', oracle', hrun, hTriple args hArgTypes st oracle hP rets st' oracle' hrun⟩


declare_syntax_cat cell

syntax "%" num   : cell
syntax (name := cellName) "%" ident : cell

syntax "#inst " sepBy(cell, ", ") " := " ident term:max (cell)* : term

def cellSlot : Lean.TSyntax `cell → Lean.MacroM (Lean.TSyntax `term)
  | `(cell| % $slot:num)   => `(⟨$slot, by decide⟩)
  | `(cell| % $name:ident) => Lean.Macro.throwErrorAt name "cell names are only allowed inside #fn"
  | _                      => Lean.Macro.throwUnsupported


macro_rules
  | `(#inst $[$outs:cell],* := $i:ident $p $[$inps:cell]*) => do
    let instr := Lean.mkIdentFrom i (`Instruction ++ i.getId)
    let outs ← outs.mapM cellSlot
    let inps ← inps.mapM cellSlot
    `(Stmt.op ⟨⟨$instr, $p, [$inps,*], [$outs,*]⟩, by decide⟩)


declare_syntax_cat relation

syntax "=" : relation
syntax "<" : relation
syntax ">" : relation
syntax "≤" : relation
syntax "≥" : relation


def relationTerm : Lean.TSyntax `relation → Lean.MacroM (Lean.TSyntax `term)
  | `(relation| =) => `(Relation.eq)
  | `(relation| <) => `(Relation.lt)
  | `(relation| >) => `(Relation.gt)
  | `(relation| ≤) => `(Relation.le)
  | `(relation| ≥) => `(Relation.ge)
  | _              => Lean.Macro.throwUnsupported


syntax "#if " cell relation num " then " term " else " term : term

macro_rules
  | `(#if $cell:cell $relation:relation $number:num then $thenBody else $elseBody) => do
    if number.getNat ≠ 0 then
      Lean.Macro.throwErrorAt number "condition can only compare with 0"
    let slot ← cellSlot cell
    let relation ← relationTerm relation
    `(Stmt.ite $slot (by decide) $relation $thenBody $elseBody)


open Lean Elab Term in
partial def resolveCellNames (legend : Array $ Option String) : Syntax → TermElabM Syntax
  | .node info kind args => do
    if kind == ``cellName then
      let name := args[1]!
      let slot ← match legend.findIdx? (· == some name.getId.eraseMacroScopes.toString) with
        | some slot => pure slot
        | none =>
          logErrorAt name m!"unknown cell name {name.getId}"
          pure 0
      let literal := Syntax.mkNumLit (toString slot)
      return (← `(cell| % $literal:num)).raw
    else
      return .node info kind (← args.mapM (resolveCellNames legend))
  | other => return other

open Lean Elab Term in
def readLegendEntry : TSyntax `term → TermElabM (Option String)
  | `($text:str) => return some text.getString
  | `(none)      => return none
  | entry        => throwErrorAt entry "legend entry must be a string or none"

syntax "#fn " &"frame" " := " term:max &"legend" " := " "#v[" term,* "]" &"body" " := " term:max : term

open Lean Elab Term in
elab_rules : term
  | `(#fn frame := $frame legend := #v[$entries,*] body := $body) => do
    let mut legend : Array (Option String) := #[]
    for entry in entries.getElems do
      let name ← readLegendEntry entry
      if name.isSome && legend.contains name then
        logErrorAt entry m!"duplicate name in legend"
      legend := legend.push name
    let body : TSyntax `term := ⟨← resolveCellNames legend body⟩
    elabTerm (← `(({ frame := $frame, legend := #v[$entries,*], body := $body } : Fn))) none


def Register.SpillsNat (w : Width) (total : Int) (results : Vector Register 2) : Prop :=
  ∃ (word overflow : Register) (word' : Nat) (overflow' : Int),
    results = #v[word, overflow]
    ∧ word.HoldsNat (.unsigned w) word'
    ∧ overflow.HoldsInt .i8 overflow'
    ∧ total = word' + (256 ^ w.size : Nat) * overflow'
    ∧ word' < 256 ^ w.size
    ∧ -1 ≤ overflow'
    ∧ overflow' ≤ 1


def Register.SpillsInt (w : Width) (total : Int) (results : Vector Register 2) : Prop :=
  ∃ (word overflow : Register) (word' overflow' : Int),
    results = #v[word, overflow]
    ∧ word.HoldsInt (.signed w) word'
    ∧ overflow.HoldsInt .i8 overflow'
    ∧ total = word' + (256 ^ w.size : Nat) * overflow'
    ∧ (CWord.minInt w.size ≤ word' ∧ word' ≤ CWord.maxInt w.size)
    ∧ -1 ≤ overflow'
    ∧ overflow' ≤ 1


theorem Register.uadd_holds
  {w : Width} {r₁ r₂ : Register} {a b : Nat}
  (hHolds₁ : r₁.HoldsNat (.unsigned w) a)
  (hHolds₂ : r₂.HoldsNat (.unsigned w) b)
:
  Register.SpillsNat w ((a : Int) + b)
    (Register.uadd w r₁ r₂ hHolds₁.same_ty hHolds₂.same_ty)
:= by
  obtain ⟨ty₁, word₁⟩ := r₁
  obtain ⟨ty₂, word₂⟩ := r₂
  obtain ⟨hTy₁, hClean₁, hValue₁⟩ := hHolds₁
  obtain ⟨hTy₂, hClean₂, hValue₂⟩ := hHolds₂
  cases hTy₁
  cases hTy₂
  subst hValue₁
  subst hValue₂
  have hClean := TWord.ripple_clean CWord.uadd hClean₁ hClean₂
  have hOverflow := CWord.uadd_overflow_range word₁.values word₂.values
  exact ⟨_, _, _, _, rfl, ⟨rfl, hClean.1, rfl⟩, ⟨rfl, hClean.2, rfl⟩, CWord.toNat_uadd _ _,
    CWord.toNat_lt _, hOverflow.1, hOverflow.2⟩


theorem Register.iadd_holds
  {w : Width} {r₁ r₂ : Register} {a b : Int}
  (hHolds₁ : r₁.HoldsInt (.signed w) a)
  (hHolds₂ : r₂.HoldsInt (.signed w) b)
:
  Register.SpillsInt w (a + b)
    (Register.iadd w r₁ r₂ hHolds₁.same_ty hHolds₂.same_ty)
:= by
  obtain ⟨ty₁, word₁⟩ := r₁
  obtain ⟨ty₂, word₂⟩ := r₂
  obtain ⟨hTy₁, hClean₁, hValue₁⟩ := hHolds₁
  obtain ⟨hTy₂, hClean₂, hValue₂⟩ := hHolds₂
  cases hTy₁
  cases hTy₂
  subst hValue₁
  subst hValue₂
  have hClean := TWord.ripple_clean CWord.iadd hClean₁ hClean₂
  have hOverflow := CWord.iadd_overflow_range word₁.values word₂.values
  exact ⟨_, _, _, _, rfl, ⟨rfl, hClean.1, rfl⟩, ⟨rfl, hClean.2, rfl⟩, CWord.toInt_iadd _ _,
    ⟨CWord.minInt_le_toInt _, CWord.toInt_le_maxInt _⟩, hOverflow.1, hOverflow.2⟩


theorem Register.usub_holds
  {w : Width} {r₁ r₂ : Register} {a b : Nat}
  (hHolds₁ : r₁.HoldsNat (.unsigned w) a)
  (hHolds₂ : r₂.HoldsNat (.unsigned w) b)
:
  Register.SpillsNat w ((a : Int) - b)
    (Register.usub w r₁ r₂ hHolds₁.same_ty hHolds₂.same_ty)
:= by
  obtain ⟨ty₁, word₁⟩ := r₁
  obtain ⟨ty₂, word₂⟩ := r₂
  obtain ⟨hTy₁, hClean₁, hValue₁⟩ := hHolds₁
  obtain ⟨hTy₂, hClean₂, hValue₂⟩ := hHolds₂
  cases hTy₁
  cases hTy₂
  subst hValue₁
  subst hValue₂
  have hClean := TWord.ripple_clean CWord.usub hClean₁ hClean₂
  have hOverflow := CWord.usub_overflow_range word₁.values word₂.values
  exact ⟨_, _, _, _, rfl, ⟨rfl, hClean.1, rfl⟩, ⟨rfl, hClean.2, rfl⟩, CWord.toNat_usub _ _,
    CWord.toNat_lt _, hOverflow.1, hOverflow.2⟩


theorem Register.isub_holds
  {w : Width} {r₁ r₂ : Register} {a b : Int}
  (hHolds₁ : r₁.HoldsInt (.signed w) a)
  (hHolds₂ : r₂.HoldsInt (.signed w) b)
:
  Register.SpillsInt w (a - b)
    (Register.isub w r₁ r₂ hHolds₁.same_ty hHolds₂.same_ty)
:= by
  obtain ⟨ty₁, word₁⟩ := r₁
  obtain ⟨ty₂, word₂⟩ := r₂
  obtain ⟨hTy₁, hClean₁, hValue₁⟩ := hHolds₁
  obtain ⟨hTy₂, hClean₂, hValue₂⟩ := hHolds₂
  cases hTy₁
  cases hTy₂
  subst hValue₁
  subst hValue₂
  have hClean := TWord.ripple_clean CWord.isub hClean₁ hClean₂
  have hOverflow := CWord.isub_overflow_range word₁.values word₂.values
  exact ⟨_, _, _, _, rfl, ⟨rfl, hClean.1, rfl⟩, ⟨rfl, hClean.2, rfl⟩, CWord.toInt_isub _ _,
    ⟨CWord.minInt_le_toInt _, CWord.toInt_le_maxInt _⟩, hOverflow.1, hOverflow.2⟩


theorem Register.ucarry_holds
  {w : Width} {word carry : Register} {word' : Nat} {carry' : Int}
  (hWord : word.HoldsNat (.unsigned w) word')
  (hCarry : carry.HoldsInt .i8 carry')
:
  Register.SpillsNat w ((word' : Int) + carry')
    (Register.ucarry w word carry hWord.same_ty hCarry.same_ty)
:= by
  obtain ⟨wordTy, word⟩ := word
  obtain ⟨carryTy, carry⟩ := carry
  obtain ⟨hWordTy, hWordClean, hWordValue⟩ := hWord
  obtain ⟨hCarryTy, hCarryClean, hCarryValue⟩ := hCarry
  cases hWordTy
  cases hCarryTy
  have hByteValue := (CWord.toInt_byte carry.values).symm.trans hCarryValue
  subst hWordValue
  subst hByteValue
  have hClean := TWord.flood_clean CWord.ucarry hWordClean hCarryClean
  have hOverflow := CWord.ucarry_overflow_range word.values carry.values[0]
  exact ⟨_, _, _, _, rfl, ⟨rfl, hClean.1, rfl⟩, ⟨rfl, hClean.2, rfl⟩, CWord.toNat_ucarry _ _,
    CWord.toNat_lt _, hOverflow.1, hOverflow.2⟩


theorem Register.icarry_holds
  {w : Width} {word carry : Register} {word' carry' : Int}
  (hWord : word.HoldsInt (.signed w) word')
  (hCarry : carry.HoldsInt .i8 carry')
:
  Register.SpillsInt w (word' + carry')
    (Register.icarry w word carry hWord.same_ty hCarry.same_ty)
:= by
  obtain ⟨wordTy, word⟩ := word
  obtain ⟨carryTy, carry⟩ := carry
  obtain ⟨hWordTy, hWordClean, hWordValue⟩ := hWord
  obtain ⟨hCarryTy, hCarryClean, hCarryValue⟩ := hCarry
  cases hWordTy
  cases hCarryTy
  have hByteValue := (CWord.toInt_byte carry.values).symm.trans hCarryValue
  subst hWordValue
  subst hByteValue
  have hClean := TWord.flood_clean CWord.icarry hWordClean hCarryClean
  have hOverflow := CWord.icarry_overflow_range word.values carry.values[0]
  exact ⟨_, _, _, _, rfl, ⟨rfl, hClean.1, rfl⟩, ⟨rfl, hClean.2, rfl⟩, CWord.toInt_icarry _ _,
    ⟨CWord.minInt_le_toInt _, CWord.toInt_le_maxInt _⟩, hOverflow.1, hOverflow.2⟩


theorem Body.ahalts_pure
  (e : Endian) {frame : Frame} (P : Frame.Assert frame) (op : Op frame)
  (hPure : ∀ inps hInpTypes, ∃ outs,
    Instruction.plan e op.instr op.params op.property.valid_params inps hInpTypes = pure outs)
:
  Body.AHalts e P [.op op]
:= by
  intro regs hTypes st oracle hP
  obtain ⟨outs, hOuts⟩ := hPure _ (op.inps_fit regs hTypes)
  have hOutsFit := op.outs_fit outs.val outs.property
  have hRun : (plan e [.op op] regs hTypes).run st oracle
      = (.ok ⟨Frame.scatter regs op.outs (outs.val.cast op.outs_length),
          Frame.scatter_sameTypes regs op.outs (outs.val.cast op.outs_length) hTypes hOutsFit⟩,
          st, oracle) := by
    simp only [plan, Stmt.plan, Op.plan, VM.run_bind, hOuts]
    rfl
  exact ⟨_, st, oracle, hRun⟩

theorem Body.triple_pure_inventory
  (e : Endian)
  {frame : Frame}
  {Q : Frame.Assert frame}
  {rest : Body frame}
  {inventory : Inventory frame}
  {op : Op frame}
  (outs : List (Slot frame))
  (results : Vector Register outs.length)
  (hRun : ∀ regs hTypes st oracle, inventory.Describes regs →
    ∃ hTypes', (plan e [.op op] regs hTypes).run st oracle
      = (.ok ⟨Frame.scatter regs outs results, hTypes'⟩, st, oracle))
  (hRest :
    let updated := Frame.scatter inventory outs (results.map some)
    Body.Triple e (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e (fun regs _ => inventory.Describes regs) (.op op :: rest) Q
:= by
  refine Body.triple_cons e _
    (fun regs' _ => Inventory.Describes (Frame.scatter inventory outs (results.map some)) regs')
    Q _ rest ?hPR hRest
  case hPR =>
    intro regs hTypes st oracle hDescribes regs' st' oracle' hrun
    obtain ⟨hTypes', hEq⟩ := hRun regs hTypes st oracle hDescribes
    rw [hEq] at hrun
    injection hrun with hok _
    injection hok with hregs
    subst hregs
    exact Inventory.describes_scatter inventory regs outs results hDescribes

theorem Body.triple_binary_inventory
  (e : Endian)
  {frame : Frame}
  {Q : Frame.Assert frame}
  {rest : Body frame}
  {inventory : Inventory frame}
  {op : Op frame}
  {first second : Slot frame}
  {outs : List (Slot frame)}
  {firstTy secondTy : Ty}
  {a b : Register}
  (_hInps : op.inps = [first, second])
  (_hOuts : op.outs = outs)
  (apply : (r₁ r₂ : Register) → r₁.ty = firstTy → r₂.ty = secondTy → Vector Register outs.length)
  (Facts : Vector Register outs.length → Prop)
  (ha : inventory[first] = some a)
  (hb : inventory[second] = some b)
  (hTy₁ : a.ty = firstTy)
  (hTy₂ : b.ty = secondTy)
  (hRun : ∀ regs hTypes st oracle
    (hFirst : regs[first].ty = firstTy) (hSecond : regs[second].ty = secondTy),
    ∃ hTypes', (plan e [.op op] regs hTypes).run st oracle
      = (.ok ⟨Frame.scatter regs outs (apply regs[first] regs[second] hFirst hSecond), hTypes'⟩, st, oracle))
  (hFacts : Facts (apply a b hTy₁ hTy₂))
  (hRest : ∀ results, Facts results →
    let updated := Frame.scatter inventory outs (Vector.ofFn fun i => some results[i])
    Body.Triple e (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e (fun regs _ => inventory.Describes regs) (.op op :: rest) Q
:= by
  have hSome : (apply a b hTy₁ hTy₂).map some = Vector.ofFn fun i => some (apply a b hTy₁ hTy₂)[i]
  := by
    apply Vector.ext
    intro i hi
    simp

  refine Body.triple_pure_inventory e outs (apply a b hTy₁ hTy₂) ?_
    (by rw [hSome]; exact hRest _ hFacts)
  intro regs hTypes st oracle hDescribes
  have hEq₁ : regs[first] = a := hDescribes first a ha
  have hEq₂ : regs[second] = b := hDescribes second b hb
  subst hEq₁
  subst hEq₂
  exact hRun regs hTypes st oracle hTy₁ hTy₂

theorem plan_copy
  (e : Endian) {frame : Frame}
  (t : Ty) (source target : Slot frame)
  (hwf : (⟨.copy, t, [source], [target]⟩ : Op.Raw frame).WF)
  (regs : Vector Register frame.vars.length) (hTypes : SameTypes frame.vars regs)
  (st : State) (oracle : Oracle)
:
  ∃ hTypes' : SameTypes frame.vars (Frame.scatter regs [target] #v[regs[source]]),
    (plan e [.op ⟨⟨.copy, t, [source], [target]⟩, hwf⟩] regs hTypes).run st oracle
      = (.ok ⟨Frame.scatter regs [target] #v[regs[source]], hTypes'⟩, st, oracle)
:= ⟨_, rfl⟩

theorem Inventory.describes_copy
  {frame : Frame}
  (inventory : Inventory frame)
  (regs : Vector Register frame.vars.length)
  (source target : Slot frame)
  (hDescribes : inventory.Describes regs)
:
  Inventory.Describes
    (Frame.scatter inventory [target] #v[inventory[source]])
    (Frame.scatter regs [target] #v[regs[source]])
:= by
  intro slot reg hval
  simp only [Frame.scatter] at hval ⊢
  by_cases heq : slot = target
  · rw [heq] at hval ⊢
    simp at hval ⊢
    exact hDescribes source reg hval
  · have hne : (target : Nat) ≠ (slot : Nat) := Fin.val_ne_of_ne (Ne.symm heq)
    simp only [Fin.getElem_fin] at hval ⊢
    rw [Vector.getElem_set_ne target.isLt slot.isLt hne] at hval
    rw [Vector.getElem_set_ne target.isLt slot.isLt hne]
    exact hDescribes slot reg hval

theorem Body.triple_copy_inventory
  (e : Endian)
  {frame : Frame}
  {Q : Frame.Assert frame}
  {rest : Body frame}
  {inventory : Inventory frame}
  {op : Op frame}
  {t : Ty}
  {source target : Slot frame}
  (hCopy : op.val = ⟨.copy, t, [source], [target]⟩)
  (hRest :
    let updated := Frame.scatter inventory [target] #v[inventory[source]]
    Body.Triple e (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e (fun regs _ => inventory.Describes regs) (.op op :: rest) Q
:= by
  obtain ⟨raw, hwf⟩ := op
  subst hCopy
  refine Body.triple_cons e _
    (fun regs' _ => Inventory.Describes (Frame.scatter inventory [target] #v[inventory[source]]) regs')
    Q _ rest ?hPR hRest
  intro regs hTypes st oracle hDescribes regs' st' oracle' hrun
  obtain ⟨hTypes', hEq⟩ := plan_copy e t source target hwf regs hTypes st oracle
  rw [hEq] at hrun
  injection hrun with hok _
  injection hok with hregs
  subst hregs
  exact Inventory.describes_copy inventory regs source target hDescribes

theorem Body.triple_ite_inventory
  (e : Endian)
  {frame : Frame}
  {Q : Frame.Assert frame}
  {inventory : Inventory frame}
  {slot : Slot frame}
  {hNumeric : frame.vars[slot].f ≠ .raw}
  {relation : Relation}
  {thenBody elseBody : Body frame}
  {condition : Register}
  {number : Int}
  (hCondition : inventory[slot] = some condition)
  (hNumber : ∀ hNotRaw, condition.toInt hNotRaw = number)
  (hThen : relation.Accepts number →
    Body.Triple e (fun regs _ => inventory.Describes regs) thenBody Q)
  (hElse : ¬ relation.Accepts number →
    Body.Triple e (fun regs _ => inventory.Describes regs) elseBody Q)
:
  Body.Triple e (fun regs _ => inventory.Describes regs)
    [.ite slot hNumeric relation thenBody elseBody] Q
:= by
  intro regs hTypes st oracle hDescribes regs' st' oracle' hrun
  obtain rfl := hDescribes slot condition hCondition
  simp only [plan, Stmt.plan, hNumber, Subtype.eta, bind_pure] at hrun
  by_cases hAccepts : relation.Accepts number
  · rw [if_pos hAccepts] at hrun
    exact hThen hAccepts regs hTypes st oracle hDescribes regs' st' oracle' hrun
  · rw [if_neg hAccepts] at hrun
    exact hElse hAccepts regs hTypes st oracle hDescribes regs' st' oracle' hrun

theorem Body.triple_ite_rest_inventory
  (e : Endian)
  {frame : Frame}
  {Q : Frame.Assert frame}
  {rest : Body frame}
  {inventory : Inventory frame}
  {slot : Slot frame}
  {hNumeric : frame.vars[slot].f ≠ .raw}
  {relation : Relation}
  {thenBody elseBody : Body frame}
  {condition : Register}
  {number : Int}
  (Known : Inventory frame → Prop)
  (hCondition : inventory[slot] = some condition)
  (hNumber : ∀ hNotRaw, condition.toInt hNotRaw = number)
  (hThen : relation.Accepts number →
    Body.Triple e (fun regs _ => inventory.Describes regs) thenBody
      (fun regs _ => ∃ inventory₁, Known inventory₁ ∧ inventory₁.Describes regs))
  (hElse : ¬ relation.Accepts number →
    Body.Triple e (fun regs _ => inventory.Describes regs) elseBody
      (fun regs _ => ∃ inventory₁, Known inventory₁ ∧ inventory₁.Describes regs))
  (hRest : ∀ inventory₁, Known inventory₁ →
    Body.Triple e (fun regs _ => inventory₁.Describes regs) rest Q)
:
  Body.Triple e (fun regs _ => inventory.Describes regs)
    (.ite slot hNumeric relation thenBody elseBody :: rest) Q
:= by
  refine Body.triple_cons e _
    (fun regs _ => ∃ inventory₁, Known inventory₁ ∧ inventory₁.Describes regs)
    Q _ rest ?hIf ?hRest
  case hIf =>
    exact Body.triple_ite_inventory e hCondition hNumber hThen hElse
  case hRest =>
    intro regs hTypes st oracle ⟨inventory₁, hKnown, hDescribes⟩ regs' st' oracle' hrun
    exact hRest inventory₁ hKnown regs hTypes st oracle hDescribes regs' st' oracle' hrun

open Lean Elab Tactic in
def factIdents (cellName : Option String) (fallback : String)
: TacticM (Ident × Ident × Ident) := do
  let base := cellName.getD fallback
  let toIdent (text : String) : TacticM Ident := do
    let name := Name.mkSimple text
    if cellName.isSome
      then return mkIdent name
      else return mkIdent (← MonadQuotation.addMacroScope name)
  return (← toIdent base, ← toIdent (base ++ "'"), ← toIdent ("h" ++ base.capitalize))

open Lean Meta in
def readNextStmt (goal : Expr) : MetaM (Name × Array (Option String)) := do
  let_expr Body.Triple _ frame _ body _ := (← whnfCore goal)
    | throwError "step_next: the goal is not a body triple"
  let_expr Fn.frame function := frame
    | throwError "step_next: no function in the goal"
  let_expr List.cons _ stmt _ := (← whnf body)
    | throwError "step_next: no instructions left, use step_finalize"
  let_expr Stmt.op _ op := (← whnf stmt)
    | throwError "step_next: the next statement is not an instruction"
  let some instr := (← whnf (mkApp2 (mkConst ``Op.instr) frame op)).constName?
    | throwError "step_next: cannot read the instruction"
  let names ← reduce (← mkAppM ``Fn.outputNames #[function, op])
  let some (_, entries) := names.listLit?
    | throwError "step_next: cannot read output names"
  return (instr, entries.toArray.map fun
    | .app (.app (.const ``Option.some _) _) (.lit (.strVal text)) => some text
    | _ => none)

open Lean Meta in
def readCellName (frame slot : Expr) : MetaM (Option String) := do
  let_expr Fn.frame function := frame
    | throwError "no function in the goal"
  let legend ← mkAppM ``Fn.legend #[function]
  let name ← whnf (← mkAppM ``Vector.get #[legend, slot])
  match name with
  | .app (.app (.const ``Option.some _) _) (.lit (.strVal text)) => return some text
  | _ => return none

open Lean Meta in
def readCellText (frame slot : Expr) : MetaM MessageData := do
  match ← readCellName frame slot with
  | some name => return m!"%{name}"
  | none =>
    let_expr Fin.mk _ number _ := (← whnf slot)
      | return m!"%{slot}"
    return m!"%{← whnf number}"

open Lean Elab Tactic in
def stepSpill
  (cellNames : Array (Option String)) (fallback : String)
  (op holds : Name)
: TacticM Unit := do
  let op := mkCIdent op
  let holds := mkCIdent holds
  let (word, word', hWord) ← factIdents cellNames[0]! fallback
  let (overflow, overflow', hOverflow) ← factIdents cellNames[1]! "overflow"
  evalTactic (← `(tactic| (
    refine Body.triple_binary_inventory _ rfl rfl ($op _) _
      rfl rfl _ _ ?_ ($holds (by assumption) (by assumption)) ?_
    · intros; exact ⟨_, rfl⟩
    rintro _ ⟨$word, $overflow, $word', $overflow', hResults, $hWord, $hOverflow, hRel, hRange,
      hOverflowMin, hOverflowMax⟩
    subst hResults
    simp [Width.size, CWord.minInt, CWord.maxInt] at hRel hRange
    compute_inventory)))

open Lean Elab Tactic in
elab "step_next" : tactic => withMainContext do
  let (instr, cellNames) ← readNextStmt (← getMainTarget)
  match instr with
  | ``Instruction.uadd => stepSpill cellNames "sum" ``Register.uadd ``Register.uadd_holds
  | ``Instruction.iadd => stepSpill cellNames "sum" ``Register.iadd ``Register.iadd_holds
  | ``Instruction.usub => stepSpill cellNames "diff" ``Register.usub ``Register.usub_holds
  | ``Instruction.isub => stepSpill cellNames "diff" ``Register.isub ``Register.isub_holds
  | ``Instruction.ucarry => stepSpill cellNames "sum" ``Register.ucarry ``Register.ucarry_holds
  | ``Instruction.icarry => stepSpill cellNames "sum" ``Register.icarry ``Register.icarry_holds
  | ``Instruction.copy =>
    evalTactic (← `(tactic| (
      refine Body.triple_copy_inventory _ rfl ?_
      compute_inventory)))
  | _ => throwError "step_next: no rule for {instr}"

structure NextIf where
  frame     : Lean.Expr
  stmt      : Lean.Expr
  inventory : Lean.Expr
  rest      : Lean.Expr
  hNumber   : Lean.Term


open Lean Meta Elab Tactic in
def readNextIf : TacticM NextIf := do
  let_expr Body.Triple _ frame pre body _ := (← whnfCore (← getMainTarget))
    | throwError "step_if: the goal is not a body triple"
  let_expr List.cons _ stmt rest := (← whnf body)
    | throwError "step_if: no instructions left, use step_finalize"
  let_expr Stmt.ite _ slot _ _ _ _ := (← whnf stmt)
    | throwError "step_if: the next statement is not #if"
  let some describes := pre.find? (·.isAppOf ``Inventory.Describes)
    | throwError "step_if: no inventory in the goal"
  let inventory := describes.getArg! 1
  let cell ← readCellText frame slot
  let_expr Option.some _ condition := (← whnf (← mkAppM ``Vector.get #[inventory, slot]))
    | throwError "step_if: {cell} is unknown"
  let condition ← Term.exprToSyntax condition
  let findNumber (toIntEq : Name) : TacticM Expr := do
    elabTerm (← `($(mkCIdent toIntEq) (reg := $condition) (by assumption))) none
  let hNumber ← findNumber ``Register.HoldsInt.toInt_eq
    <|> findNumber ``Register.HoldsNat.toInt_eq
    <|> throwError "step_if: no known number in {cell}"
  return { frame, stmt, inventory, rest, hNumber := ← Term.exprToSyntax hNumber }


structure WrittenCell where
  slot      : Nat
  name      : Option String
  mentioned : Bool


open Lean Meta Elab Tactic in
def readWrittenCells (frame stmt : Expr) (fact : Lean.Term) : TacticM (List WrittenCell) := do
  let mut cells : List WrittenCell := []
  for slot in ← readEntries (← mkAppM ``Stmt.outs #[stmt]) do
    let_expr Fin.mk _ number _ := slot
      | throwError "step_if: cannot read a cell written by #if"
    let .lit (.natVal number) := (← whnf number)
      | throwError "step_if: cannot read a cell written by #if"
    if cells.any (·.slot == number) then
      continue
    let name ← readCellName frame slot
    let (_, factNumber, _) ← factIdents name "cell"
    let mention := fact.raw.find? fun part =>
      part.isIdent && part.getId.getRoot == factNumber.getId
    cells := cells ++ [{ slot := number, name, mentioned := mention.isSome }]
  return cells


open Lean Elab Tactic in
def unknownIdent (cell : WrittenCell) : TacticM Ident := do
  let base := cell.name.getD s!"cell{cell.slot}"
  return mkIdent (← MonadQuotation.addMacroScope (Name.mkSimple base))

open Lean Meta Elab Tactic in
def buildKnown
  (frame inventory : Expr) (cells : List WrittenCell) (fact : Lean.Term)
: TacticM Lean.Term := do
  let types ← readEntries (← mkAppM ``Frame.vars #[frame])
  let current ← readEntries (← mkAppM ``Vector.toList #[inventory])
  let mut entries ← current.toArray.mapM fun entry => Term.exprToSyntax entry
  let mut facts := fact
  let mut binders : Array Ident := #[]
  for cell in cells.reverse do
    unless cell.mentioned do
      let content ← unknownIdent cell
      entries := entries.set! cell.slot content
      binders := #[content] ++ binders
      continue
    let (register, number, _) ← factIdents cell.name "cell"
    let_expr Ty.mk width facet := types[cell.slot]!
      | throwError "step_if: cannot read the type of %{register}"
    let width ← Term.exprToSyntax width
    let holds ← match (← whnf facet).constName? with
      | some ``Facet.unsigned => `(Register.HoldsNat $register (.unsigned $width) $number)
      | some ``Facet.signed => `(Register.HoldsInt $register (.signed $width) $number)
      | _ => throwError "step_if: %{register} holds no number"
    entries := entries.set! cell.slot (← `(some $register))
    binders := #[register, number] ++ binders
    facts ← `($holds ∧ $facts)
  let frame ← Term.exprToSyntax frame
  let body ← `(known = (#v[$entries,*] : Inventory $frame) ∧ $facts)
  let body ← binders.foldrM (init := body) fun binder body => `(∃ $binder:ident, $body)
  `(fun known => $body)

open Lean Meta Elab Tactic in
elab "step_if" : tactic => withMainContext do
  let nextIf ← readNextIf
  let_expr List.nil _ := (← whnf nextIf.rest)
    | throwError "step_if: there is code after #if, use step_if with"
  let hNumber := nextIf.hNumber
  evalTactic (← `(tactic| (
    refine Body.triple_ite_inventory _ rfl $hNumber
      (fun hCondition => ?_) (fun hCondition => ?_)
    <;> simp only [Relation.Accepts] at hCondition)))

open Lean Meta Elab Tactic in
elab "step_if" " with " fact:term : tactic => focus <| withMainContext do
  let nextIf ← readNextIf
  let cells ← readWrittenCells nextIf.frame nextIf.stmt fact
  let known ← buildKnown nextIf.frame nextIf.inventory cells fact
  let hNumber := nextIf.hNumber
  let mut binders : Array (TSyntax `rcasesPat) := #[]
  let mut holds : Array (TSyntax `rcasesPat) := #[]
  for cell in cells do
    if cell.mentioned then
      let (register, number, hHolds) ← factIdents cell.name "cell"
      binders := (binders.push (← `(rcasesPat| $register:ident))).push (← `(rcasesPat| $number:ident))
      holds := holds.push (← `(rcasesPat| $hHolds:ident))
    else
      let content ← unknownIdent cell
      binders := binders.push (← `(rcasesPat| $content:ident))
  let patterns := binders.push (← `(rcasesPat| hInventory)) ++ holds.push (← `(rcasesPat| hKnown))
  evalTactic (← `(tactic| (
    refine Body.triple_ite_rest_inventory _ $known rfl $hNumber
      (fun hCondition => ?_) (fun hCondition => ?_) ?_
    all_goals try simp only [Relation.Accepts] at hCondition
    rotate_left 2
    rintro _ ⟨$[$patterns],*⟩
    subst hInventory
    compute_inventory
    rotate_right 2)))

end Monda
