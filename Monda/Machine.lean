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


def Ty.Accepts : Ty → Int → Prop
  | ⟨w, .unsigned⟩, number => 0 ≤ number ∧ number < (256 ^ w.size : Nat)
  | ⟨w, .signed⟩, number => CWord.minInt w.size ≤ number ∧ number ≤ CWord.maxInt w.size
  | ⟨_, .raw⟩, _ => False

instance (ty : Ty) (number : Int) : Decidable (ty.Accepts number) :=
  match ty with
  | ⟨w, .unsigned⟩ => inferInstanceAs (Decidable (0 ≤ number ∧ number < (256 ^ w.size : Nat)))
  | ⟨w, .signed⟩ => inferInstanceAs (Decidable (CWord.minInt w.size ≤ number ∧ number ≤ CWord.maxInt w.size))
  | ⟨_, .raw⟩ => inferInstanceAs (Decidable False)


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

def Signature.mul (facet : Facet) : Signature where
  Params := Width
  guard  := fun _ => True
  inps   := fun w => [⟨w, facet⟩, ⟨w, facet⟩]
  outs   := fun w => [⟨w, facet⟩, ⟨w, facet⟩]

def Signature.set : Signature where
  Params := Ty × Int
  guard  := fun params => params.1.Accepts params.2
  inps   := fun _ => []
  outs   := fun params => [params.1]

def Signature.fixed (args rets : List Ty) : Signature where
  Params := Unit
  guard  := fun _ => True
  inps   := fun _ => args
  outs   := fun _ => rets

def Signature.call (callees : List Signature) : Signature where
  Params := (callee : Fin callees.length) × callees[callee].Params
  guard  := fun params => callees[params.1].guard params.2
  inps   := fun params => callees[params.1].inps params.2
  outs   := fun params => callees[params.1].outs params.2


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


def Register.umul
  (w : Width) (r₁ r₂ : Register)
  (hTy₁ : r₁.ty = .unsigned w) (hTy₂ : r₂.ty = .unsigned w)
: Vector Register 2 :=
  let word₁ : TWord (Ty.unsigned w).w.size := hTy₁ ▸ r₁.word
  let word₂ : TWord (Ty.unsigned w).w.size := hTy₂ ▸ r₂.word
  let result := TWord.umul word₁ word₂
  #v[⟨.unsigned w, result.1⟩, ⟨.unsigned w, result.2⟩]


def Register.imul
  (w : Width) (r₁ r₂ : Register)
  (hTy₁ : r₁.ty = .signed w) (hTy₂ : r₂.ty = .signed w)
: Vector Register 2 :=
  let word₁ : TWord (Ty.signed w).w.size := hTy₁ ▸ r₁.word
  let word₂ : TWord (Ty.signed w).w.size := hTy₂ ▸ r₂.word
  let result := TWord.imul word₁ word₂
  #v[⟨.signed w, result.1⟩, ⟨.signed w, result.2⟩]


def Register.set (t : Ty) (number : Int) : Register :=
  ⟨t, ⟨CWord.iwrap t.w.size number, Vector.replicate _ false⟩⟩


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
  | load | store | alloc | copy | uadd | iadd | usub | isub | ucarry | icarry | umul | imul | set | call


structure Frame where
  args    : List Ty
  rets    : List Ty
  auxs    : List Ty
  callees : List Signature := []


def Frame.vars (frame : Frame) : List Ty := frame.args ++ frame.rets ++ frame.auxs

def Frame.signature (frame : Frame) : Signature :=
  Signature.fixed frame.args frame.rets


def Instruction.signature (frame : Frame) : Instruction → Signature
  | .call => Signature.call frame.callees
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
  | .umul => Signature.mul .unsigned
  | .imul => Signature.mul .signed
  | .set => Signature.set


abbrev Signature.Plan (signature : Signature) : Type :=
  (params : signature.Params) → signature.guard params →
  (inps : Vector Register (signature.inps params).length) →
  SameTypes (signature.inps params) inps →
  VM { outs : Vector Register (signature.outs params).length //
       SameTypes (signature.outs params) outs }


structure Spec (signature : Signature) where
  Witness : Type
  pre  : (params : signature.Params) → Witness →
    Vector Register (signature.inps params).length → State → Prop
  post : (params : signature.Params) → Witness →
    Vector Register (signature.outs params).length → State → Prop


def Spec.SatisfiedBy {signature : Signature}
  (spec : Spec signature) (implementation : signature.Plan)
: Prop :=
  ∀ params hGuard witness inps hInpTypes st oracle, spec.pre params witness inps st →
    (∀ outs st' oracle',
      (implementation params hGuard inps hInpTypes).run st oracle = (.ok outs, st', oracle') →
        spec.post params witness outs.val st')


abbrev Linkage (frame : Frame) : Type :=
  (callee : Fin frame.callees.length) → Signature.Plan frame.callees[callee]


def Linkage.Satisfies {frame : Frame} (linkage : Linkage frame)
  (specs : (callee : Fin frame.callees.length) → Spec frame.callees[callee])
: Prop :=
  ∀ callee, (specs callee).SatisfiedBy (linkage callee)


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


def Instruction.plan (_e : Endian) {frame : Frame} (linkage : Linkage frame)
  (instr : Instruction) (params : (instr.signature frame).Params)
  (hGuard : (instr.signature frame).guard params)
  (inps : Vector Register ((instr.signature frame).inps params).length)
  (hInpTypes : SameTypes ((instr.signature frame).inps params) inps)
: VM { outs : Vector Register ((instr.signature frame).outs params).length //
       SameTypes ((instr.signature frame).outs params) outs } :=
  match instr, params, hGuard, inps, hInpTypes with
  | .copy, _, _,      inps, hInpTypes => pure ⟨inps, hInpTypes⟩
  | .uadd, _, _,      inps, hInpTypes => Instruction.plan.apply TWord.uadd inps hInpTypes
  | .iadd, _, _,      inps, hInpTypes => Instruction.plan.apply TWord.iadd inps hInpTypes
  | .usub, _, _,      inps, hInpTypes => Instruction.plan.apply TWord.usub inps hInpTypes
  | .isub, _, _,      inps, hInpTypes => Instruction.plan.apply TWord.isub inps hInpTypes
  | .ucarry, _, _,    inps, hInpTypes => Instruction.plan.apply (secondTy := .i8) TWord.ucarry inps hInpTypes
  | .icarry, _, _,    inps, hInpTypes => Instruction.plan.apply (secondTy := .i8) TWord.icarry inps hInpTypes
  | .umul, w, _,      (inps : Vector Register 2), (hInpTypes : SameTypes [Ty.unsigned w, Ty.unsigned w] inps) =>
    let hFirst  := (hInpTypes ⟨0, by simp⟩).same_ty
    let hSecond := (hInpTypes ⟨1, by simp⟩).same_ty
    pure ⟨Register.umul w inps[0] inps[1] hFirst hSecond, SameTypes.pair ⟨rfl⟩ ⟨rfl⟩⟩
  | .imul, w, _,      (inps : Vector Register 2), (hInpTypes : SameTypes [Ty.signed w, Ty.signed w] inps) =>
    let hFirst  := (hInpTypes ⟨0, by simp⟩).same_ty
    let hSecond := (hInpTypes ⟨1, by simp⟩).same_ty
    pure ⟨Register.imul w inps[0] inps[1] hFirst hSecond, SameTypes.pair ⟨rfl⟩ ⟨rfl⟩⟩
  | .set, ⟨ty, number⟩, _, _, _ =>
    have hOutTypes : SameTypes [ty] #v[Register.set ty number] := fun i =>
      match i with
      | ⟨0, _⟩ => ⟨rfl⟩
      | ⟨_ + 1, hBound⟩ => by simp at hBound
    pure ⟨#v[Register.set ty number], hOutTypes⟩
  | .call, ⟨callee, params⟩, hGuard, inps, hInpTypes => linkage callee params hGuard inps hInpTypes
  | _,    _, _,      _,    _         => throw .ub


abbrev Slot (frame : Frame) : Type := Fin frame.vars.length


structure Op.Raw (frame : Frame) where
  instr  : Instruction
  params : (instr.signature frame).Params
  inps   : List (Slot frame)
  outs   : List (Slot frame)


structure Op.Raw.WF {frame : Frame} (s : Op.Raw frame) : Prop where
  valid_params : (s.instr.signature frame).guard s.params
  same_inps    : s.inps.map frame.vars.get = (s.instr.signature frame).inps s.params
  same_outs    : s.outs.map frame.vars.get = (s.instr.signature frame).outs s.params


instance {frame : Frame} (s : Op.Raw frame) : Decidable s.WF :=
  decidable_of_iff
    ((s.instr.signature frame).guard s.params ∧
      s.inps.map frame.vars.get = (s.instr.signature frame).inps s.params ∧
      s.outs.map frame.vars.get = (s.instr.signature frame).outs s.params)
    ⟨fun ⟨g, i, o⟩ => ⟨g, i, o⟩, fun ⟨g, i, o⟩ => ⟨g, i, o⟩⟩


def Op (frame : Frame) := { s : Op.Raw frame // s.WF }

abbrev Op.instr {frame : Frame} (s : Op frame) : Instruction := s.val.instr
abbrev Op.params {frame : Frame} (s : Op frame) : (s.instr.signature frame).Params := s.val.params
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
    ((s.instr.signature frame).outs s.params).length = s.outs.length := by
  simpa using (congrArg List.length s.property.same_outs).symm


theorem Op.outs_fit {frame : Frame} (s : Op frame)
  (outs : Vector Register ((s.instr.signature frame).outs s.params).length)
  (hOutTypes : SameTypes ((s.instr.signature frame).outs s.params) outs)
: ∀ i : Fin s.outs.length,
    (outs.cast s.outs_length)[i].Fits frame.vars[s.outs[i]]
:= by
  intro i
  have hOutsLenEq := s.outs_length.symm
  have hIdxLt : i.val < ((s.instr.signature frame).outs s.params).length := by omega
  have hFit := hOutTypes ⟨i.val, hIdxLt⟩
  have hCast : (outs.cast s.outs_length)[i] = _ :=
    Vector.getElem_cast i.isLt
  rw [hCast]
  have hMap : (s.outs.map frame.vars.get)[i.val]'(by simp) = frame.vars[s.outs[i.val]] :=
    List.getElem_map frame.vars.get
  have hMapElemEq := List.getElem_of_eq s.property.same_outs (i := i.val) (by simp)
  simpa [hMapElemEq.symm.trans hMap] using hFit


theorem Op.inps_length {frame : Frame} (s : Op frame) :
    s.inps.length = ((s.instr.signature frame).inps s.params).length := by
  simpa using congrArg List.length s.property.same_inps


theorem Op.inps_fit {frame : Frame} (s : Op frame)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: SameTypes ((s.instr.signature frame).inps s.params) ((Frame.gather regs s.inps).cast s.inps_length)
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
  (e : Endian) {frame : Frame} (linkage : Linkage frame) (s : Op frame)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: VM { regs₁ : Vector Register frame.vars.length // SameTypes frame.vars regs₁ } := do
  let inps := (Frame.gather regs s.inps).cast s.inps_length
  let ⟨outs, hOutTypes⟩ ←
    Instruction.plan e linkage s.instr s.params s.property.valid_params inps (s.inps_fit regs hTypes)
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


mutual

inductive Stmt (frame : Frame) : Nat → Type where
  | op {depth : Nat} (op : Op frame) : Stmt frame depth
  | ite {depth : Nat} (slot : Slot frame) (hNumeric : frame.vars[slot].f ≠ .raw)
      (relation : Relation) (thenBody elseBody : Body frame depth) : Stmt frame depth
  | loop {depth : Nat} (body : Body frame (depth + 1)) : Stmt frame depth
  | «break» {depth : Nat} (target : Fin (depth + 1)) : Stmt frame depth
  | «continue» {depth : Nat} (target : Fin (depth + 1)) : Stmt frame depth


inductive Body (frame : Frame) : Nat → Type where
  | nil {depth : Nat} : Body frame depth
  | cons {depth : Nat} (stmt : Stmt frame depth) (rest : Body frame depth) : Body frame depth

end


local infixr:67 " :: " => Body.cons
local notation "[" "]" => Body.nil
local notation "[" stmt "]" => Body.cons stmt Body.nil


inductive Exit (depth : Nat) where
  | finish
  | «break» (target : Fin (depth + 1))
  | «continue» (target : Fin (depth + 1))


inductive Progress (depth : Nat) where
  | working
  | done (exit : Exit depth)


def Exit.progress {depth : Nat} : Exit (depth + 1) → Progress depth
  | .finish => .working
  | Exit.break ⟨0, _⟩ => .done .finish
  | Exit.break ⟨target + 1, hBound⟩ => .done (Exit.break ⟨target, by omega⟩)
  | Exit.continue ⟨0, _⟩ => .working
  | Exit.continue ⟨target + 1, hBound⟩ => .done (Exit.continue ⟨target, by omega⟩)


structure Outcome (frame : Frame) (depth : Nat) where
  regs       : Vector Register frame.vars.length
  exit       : Exit depth
  same_types : SameTypes frame.vars regs


def planLoop
  {frame : Frame} {depth : Nat}
  (iteration : (regs : Vector Register frame.vars.length) → SameTypes frame.vars regs →
    VM (Outcome frame (depth + 1)))
  (fuel : Nat)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: VM (Outcome frame depth) :=
  match fuel with
  | 0 => throw .fuel
  | fuel + 1 => do
    let outcome ← iteration regs hTypes
    match outcome.exit.progress with
    | .working => planLoop iteration fuel outcome.regs outcome.same_types
    | .done exit => pure ⟨outcome.regs, exit, outcome.same_types⟩
termination_by structural fuel


mutual

def Stmt.plan
  (e : Endian) (fuel : Nat) {frame : Frame} (linkage : Linkage frame) {depth : Nat} (stmt : Stmt frame depth)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: VM (Outcome frame depth) :=
  match stmt with
  | .op operation => do
    let ⟨regs₁, hTypes₁⟩ ← operation.plan e linkage regs hTypes
    pure ⟨regs₁, .finish, hTypes₁⟩
  | .ite slot hNumeric relation thenBody elseBody =>
    let number := regs[slot].toInt (by rw [(hTypes slot).same_ty]; exact hNumeric)
    if relation.Accepts number
      then plan e fuel linkage thenBody regs hTypes
      else plan e fuel linkage elseBody regs hTypes
  | .loop body => planLoop (fun regs hTypes => plan e fuel linkage body regs hTypes) fuel regs hTypes
  | Stmt.break target => pure ⟨regs, Exit.break target, hTypes⟩
  | Stmt.continue target => pure ⟨regs, Exit.continue target, hTypes⟩
termination_by structural stmt


def plan
  (e : Endian) (fuel : Nat) {frame : Frame} (linkage : Linkage frame) {depth : Nat}
  (body : Body frame depth)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: VM (Outcome frame depth) :=
  match body with
  | [] => pure ⟨regs, .finish, hTypes⟩
  | stmt :: rest => do
    let outcome ← stmt.plan e fuel linkage regs hTypes
    match outcome.exit with
    | .finish => plan e fuel linkage rest outcome.regs outcome.same_types
    | _ => pure outcome
termination_by structural body

end


theorem plan_single
  (e : Endian) (fuel : Nat) {frame : Frame} (linkage : Linkage frame) {depth : Nat} (stmt : Stmt frame depth)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
:
  plan e fuel linkage [stmt] regs hTypes = stmt.plan e fuel linkage regs hTypes
:= by
  funext p
  obtain ⟨st, oracle⟩ := p
  show (plan e fuel linkage [stmt] regs hTypes).run st oracle = (stmt.plan e fuel linkage regs hTypes).run st oracle
  simp only [plan, VM.run_bind]
  rcases hStep : (stmt.plan e fuel linkage regs hTypes).run st oracle with ⟨stepResult, st₁, oracle₁⟩
  cases stepResult with
  | ok outcome =>
    obtain ⟨regs₁, exit, hTypes₁⟩ := outcome
    cases exit <;> simp [VM.run_pure]
  | error abort => simp


mutual

def Stmt.outs {frame : Frame} {depth : Nat} (stmt : Stmt frame depth) : List (Slot frame) :=
  match stmt with
  | .op operation => operation.outs
  | .ite _ _ _ thenBody elseBody => Body.outs thenBody ++ Body.outs elseBody
  | .loop body => Body.outs body
  | Stmt.break _ => []
  | Stmt.continue _ => []
termination_by structural stmt


def Body.outs {frame : Frame} {depth : Nat} (body : Body frame depth) : List (Slot frame) :=
  match body with
  | [] => []
  | stmt :: rest => stmt.outs ++ Body.outs rest
termination_by structural body

end


structure Posts (frame : Frame) (depth : Nat) where
  finish     : Frame.Assert frame
  «break»    : Fin (depth + 1) → Frame.Assert frame
  «continue» : Fin (depth + 1) → Frame.Assert frame


def Posts.on {frame : Frame} {depth : Nat}
  (Q : Posts frame depth) : Exit depth → Frame.Assert frame
  | .finish => Q.finish
  | Exit.break target => Q.break target
  | Exit.continue target => Q.continue target


def Posts.iteration {frame : Frame} {depth : Nat}
  (Q : Posts frame depth) (invariant : Frame.Assert frame)
: Posts frame (depth + 1) where
  finish := invariant
  «break»
    | ⟨0, _⟩ => Q.finish
    | ⟨target + 1, hBound⟩ => Q.break ⟨target, by omega⟩
  «continue»
    | ⟨0, _⟩ => invariant
    | ⟨target + 1, hBound⟩ => Q.continue ⟨target, by omega⟩


theorem planLoop_holds
  {frame : Frame} {depth : Nat}
  (iteration : (regs : Vector Register frame.vars.length) → SameTypes frame.vars regs →
    VM (Outcome frame (depth + 1)))
  (invariant : Frame.Assert frame) (Q : Posts frame depth)
  (hIteration : ∀ regs (hTypes : SameTypes frame.vars regs) st oracle, invariant regs st →
    (∀ outcome st' oracle', (iteration regs hTypes).run st oracle = (.ok outcome, st', oracle') →
      (Q.iteration invariant).on outcome.exit outcome.regs st'))
  (fuel : Nat)
:
  ∀ regs (hTypes : SameTypes frame.vars regs) st oracle, invariant regs st →
    (∀ outcome st' oracle', (planLoop iteration fuel regs hTypes).run st oracle = (.ok outcome, st', oracle') →
      Q.on outcome.exit outcome.regs st')
:= by
  have hProgress : ∀ (exit : Exit (depth + 1)) regs st, (Q.iteration invariant).on exit regs st →
      match exit.progress with
      | .working => invariant regs st
      | .done outer => Q.on outer regs st := by
    intro exit regs st hOn
    rcases exit with _ | ⟨_ | n, h⟩ | ⟨_ | n, h⟩ <;> exact hOn
  induction fuel with
  | zero =>
    intro regs hTypes st oracle hInv outcome st' oracle' hrun
    simp [show (planLoop iteration 0 regs hTypes).run st oracle = (.error .fuel, st, oracle) from rfl] at hrun
  | succ fuel ih =>
    intro regs hTypes st oracle hInv outcome st' oracle' hrun
    simp only [planLoop] at hrun
    rw [VM.run_bind] at hrun
    rcases hStep : (iteration regs hTypes).run st oracle with ⟨stepResult, st₁, oracle₁⟩
    cases stepResult with
    | ok outcome₁ =>
      simp only [hStep] at hrun
      have hQiter := hIteration regs hTypes st oracle hInv outcome₁ st₁ oracle₁ hStep
      obtain ⟨regs₁, exit₁, hTypes₁⟩ := outcome₁
      have hP := hProgress exit₁ regs₁ st₁ hQiter
      cases hProg : exit₁.progress with
      | working =>
        simp only [hProg] at hrun hP
        exact ih regs₁ hTypes₁ st₁ oracle₁ hP outcome st' oracle' hrun
      | done outer =>
        simp only [hProg, VM.run_pure, Prod.mk.injEq, Except.ok.injEq] at hrun hP
        obtain ⟨rfl, rfl, rfl⟩ := hrun
        exact hP
    | error abort =>
      simp [hStep] at hrun


def Body.Triple
  (e : Endian) {frame : Frame} (linkage : Linkage frame) {depth : Nat}
  (P : Frame.Assert frame) (body : Body frame depth) (Q : Posts frame depth)
: Prop :=
  ∀ fuel regs (hTypes : SameTypes frame.vars regs) st oracle, P regs st →
    (∀ outcome st' oracle', (plan e fuel linkage body regs hTypes).run st oracle = (.ok outcome, st', oracle') →
      Q.on outcome.exit outcome.regs st')


theorem Body.triple_nil
  (e : Endian) {frame : Frame} {linkage : Linkage frame} {depth : Nat} (P : Frame.Assert frame) (Q : Posts frame depth)
:
  (∀ regs st, P regs st → Q.finish regs st) →
  Body.Triple (depth := depth) e linkage P [] Q
:= by
  intro hPQ fuel regs hTypes st oracle hP regs' st' oracle' hrun
  simp [plan, VM.run] at hrun
  obtain ⟨rfl, rfl, rfl⟩ := hrun
  exact hPQ regs st hP

theorem Body.triple_break
  (e : Endian) {frame : Frame} {linkage : Linkage frame} {depth : Nat} (P : Frame.Assert frame) (Q : Posts frame depth)
  (target : Fin (depth + 1)) (rest : Body frame depth)
:
  (∀ regs st, P regs st → Q.break target regs st) →
  Body.Triple e linkage P (Stmt.break target :: rest) Q
:= by
  intro hPQ fuel regs hTypes st oracle hP regs' st' oracle' hrun
  simp [plan, Stmt.plan, VM.run] at hrun
  obtain ⟨rfl, rfl, rfl⟩ := hrun
  exact hPQ regs st hP

theorem Body.triple_continue
  (e : Endian) {frame : Frame} {linkage : Linkage frame} {depth : Nat} (P : Frame.Assert frame) (Q : Posts frame depth)
  (target : Fin (depth + 1)) (rest : Body frame depth)
:
  (∀ regs st, P regs st → Q.continue target regs st) →
  Body.Triple e linkage P (Stmt.continue target :: rest) Q
:= by
  intro hPQ fuel regs hTypes st oracle hP regs' st' oracle' hrun
  simp [plan, Stmt.plan, VM.run] at hrun
  obtain ⟨rfl, rfl, rfl⟩ := hrun
  exact hPQ regs st hP

theorem Body.triple_break_nil
  (e : Endian) {frame : Frame} {linkage : Linkage frame} {depth : Nat} (P : Frame.Assert frame) (Q : Posts frame depth)
  (target : Fin (depth + 1)) (rest : Body frame depth)
:
  Body.Triple e linkage P [] { Q with finish := Q.break target } →
  Body.Triple e linkage P (Stmt.break target :: rest) Q
:= by
  intro hBody fuel regs hTypes st oracle hP outcome st' oracle' hrun
  simp [plan, Stmt.plan, VM.run] at hrun
  obtain ⟨rfl, rfl, rfl⟩ := hrun
  exact hBody fuel regs hTypes st oracle hP _ st oracle (by simp [plan, VM.run]; rfl)

theorem Body.triple_continue_nil
  (e : Endian) {frame : Frame} {linkage : Linkage frame} {depth : Nat} (P : Frame.Assert frame) (Q : Posts frame depth)
  (target : Fin (depth + 1)) (rest : Body frame depth)
:
  Body.Triple e linkage P [] { Q with finish := Q.continue target } →
  Body.Triple e linkage P (Stmt.continue target :: rest) Q
:= by
  intro hBody fuel regs hTypes st oracle hP outcome st' oracle' hrun
  simp [plan, Stmt.plan, VM.run] at hrun
  obtain ⟨rfl, rfl, rfl⟩ := hrun
  exact hBody fuel regs hTypes st oracle hP _ st oracle (by simp [plan, VM.run]; rfl)

theorem Body.triple_loop
  (e : Endian) {frame : Frame} {linkage : Linkage frame} {depth : Nat}
  (invariant : Frame.Assert frame) (Q : Posts frame depth)
  (body : Body frame (depth + 1))
:
  Body.Triple e linkage invariant body (Q.iteration invariant) →
  Body.Triple e linkage invariant [.loop body] Q
:= by
  intro hBody fuel regs hTypes st oracle hInv outcome st' oracle' hrun
  simp only [plan_single, Stmt.plan] at hrun
  exact planLoop_holds _ invariant Q (hBody fuel) fuel regs hTypes st oracle hInv outcome st' oracle' hrun

theorem Body.triple_cons
  (e : Endian) {frame : Frame} {linkage : Linkage frame} {depth : Nat} (P R : Frame.Assert frame) (Q : Posts frame depth)
  (stmt : Stmt frame depth) (body : Body frame depth)
:
  Body.Triple e linkage P [stmt] { Q with finish := R } →
  Body.Triple e linkage R body Q →
  Body.Triple e linkage P (stmt :: body) Q
:= by
  intro hPR hRQ fuel regs hTypes st oracle hP outcome st' oracle' hrun
  simp only [plan] at hrun
  rw [VM.run_bind] at hrun
  rcases hStep : (stmt.plan e fuel linkage regs hTypes).run st oracle with ⟨stepResult, st₁, oracle₁⟩
  cases stepResult with
  | ok outcome₁ =>
    simp only [hStep] at hrun
    have hSingletonRun : (plan e fuel linkage [stmt] regs hTypes).run st oracle = (.ok outcome₁, st₁, oracle₁) := by
      rw [plan_single]; exact hStep
    have hR := hPR fuel regs hTypes st oracle hP outcome₁ st₁ oracle₁ hSingletonRun
    cases hExit : outcome₁.exit with
    | finish =>
      rw [hExit] at hrun hR
      exact hRQ fuel outcome₁.regs outcome₁.same_types st₁ oracle₁ hR outcome st' oracle' hrun
    | «break» target =>
      rw [hExit] at hrun hR
      simp only [VM.run_pure, Prod.mk.injEq, Except.ok.injEq] at hrun
      obtain ⟨rfl, rfl, rfl⟩ := hrun
      rw [hExit]
      exact hR
    | «continue» target =>
      rw [hExit] at hrun hR
      simp only [VM.run_pure, Prod.mk.injEq, Except.ok.injEq] at hrun
      obtain ⟨rfl, rfl, rfl⟩ := hrun
      rw [hExit]
      exact hR
  | error abort =>
    rw [hStep] at hrun
    simp at hrun

theorem Body.triple_op
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {P R : Frame.Assert frame}
  {Q : Posts frame depth}
  {op : Op frame}
  (hOp : ∀ regs (hTypes : SameTypes frame.vars regs) st oracle, P regs st →
    ∀ outs st' oracle',
      (Instruction.plan e linkage op.instr op.params op.property.valid_params
        ((Frame.gather regs op.inps).cast op.inps_length)
        (op.inps_fit regs hTypes)).run st oracle = (.ok outs, st', oracle') →
      R (Frame.scatter regs op.outs (outs.val.cast op.outs_length)) st')
:
  Body.Triple e linkage P [.op op] { Q with finish := R }
:= by
  intro fuel regs hTypes st oracle hP outcome st' oracle' hrun
  have hOpPlanEq :
    Op.plan e linkage op regs hTypes =
      (Instruction.plan e linkage op.instr op.params op.property.valid_params
          ((Frame.gather regs op.inps).cast op.inps_length) (op.inps_fit regs hTypes)) >>=
        fun outsSig => pure ⟨Frame.scatter regs op.outs (outsSig.val.cast op.outs_length),
          Frame.scatter_sameTypes regs op.outs (outsSig.val.cast op.outs_length) hTypes
            (op.outs_fit outsSig.val outsSig.property)⟩ := rfl
  rw [plan_single, Stmt.plan] at hrun
  rw [VM.run_bind, hOpPlanEq, VM.run_bind] at hrun
  rcases hCall : (Instruction.plan e linkage op.instr op.params op.property.valid_params
      ((Frame.gather regs op.inps).cast op.inps_length) (op.inps_fit regs hTypes)).run st oracle
    with ⟨result, st₁, oracle₁⟩
  rw [hCall] at hrun
  cases result with
  | error abort => simp at hrun
  | ok outs =>
    simp only [VM.run_pure] at hrun
    obtain ⟨rfl, rfl, rfl⟩ := hrun
    exact hOp regs hTypes st oracle hP outs st' oracle' hCall

theorem Body.triple_conseq
  (e : Endian) {frame : Frame} {linkage : Linkage frame} {depth : Nat} (P P' : Frame.Assert frame) (Q Q' : Posts frame depth)
  (body : Body frame depth)
:
  (∀ regs st, P regs st → P' regs st) →
  Body.Triple e linkage P' body Q' →
  (∀ exit regs st, Q'.on exit regs st → Q.on exit regs st) →
  Body.Triple e linkage P body Q
:= by
  intro hPP' hTriple hQ'Q fuel regs hTypes st oracle hP
  intro outcome st' oracle' hrun
  exact hQ'Q outcome.exit outcome.regs st' (hTriple fuel regs hTypes st oracle (hPP' regs st hP) outcome st' oracle' hrun)

theorem Body.triple_unwritten
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {slot : Slot frame}
  {reg : Register}
  (body : Body frame depth)
  (hUnwritten : slot ∉ Body.outs body)
:
  Body.Triple e linkage (fun regs _ => regs[slot] = reg) body
    ⟨fun regs _ => regs[slot] = reg, fun _ regs _ => regs[slot] = reg, fun _ regs _ => regs[slot] = reg⟩
:= by
  match body with
  | [] => exact Body.triple_nil e _ _ fun _ _ hReg => hReg
  | .op op :: rest =>
    simp only [Body.outs, Stmt.outs, List.mem_append, not_or] at hUnwritten
    refine Body.triple_cons e _ _ _ _ _ ?_ (Body.triple_unwritten e rest hUnwritten.2)
    show Body.Triple e linkage (fun regs _ => regs[slot] = reg) [.op op]
      ⟨fun regs _ => regs[slot] = reg, fun _ regs _ => regs[slot] = reg, fun _ regs _ => regs[slot] = reg⟩
    intro fuel regs hTypes st oracle hReg outcome st' oracle' hrun
    have hGoal : outcome.regs[slot] = reg := by
      grind [plan_single, Stmt.plan, Op.plan, VM.run_bind, VM.run_pure,
        Frame.scatter_get_of_not_mem]
    cases outcome.exit <;> exact hGoal
  | .ite _ _ _ thenBody elseBody :: rest =>
    simp only [Body.outs, Stmt.outs, List.mem_append, not_or] at hUnwritten
    refine Body.triple_cons e _ _ _ _ _ ?_ (Body.triple_unwritten e rest hUnwritten.2)
    intro fuel regs hTypes
    simp only [plan_single, Stmt.plan]
    split
    · exact Body.triple_unwritten e thenBody hUnwritten.1.1 fuel regs hTypes
    · exact Body.triple_unwritten e elseBody hUnwritten.1.2 fuel regs hTypes
  | .loop loopBody :: rest =>
    simp only [Body.outs, Stmt.outs, List.mem_append, not_or] at hUnwritten
    refine Body.triple_cons e _ _ _ _ _ ?_ (Body.triple_unwritten e rest hUnwritten.2)
    refine Body.triple_loop e _ _ loopBody ?_
    refine Body.triple_conseq e _ _ _ _ loopBody (fun _ _ h => h)
      (Body.triple_unwritten e loopBody hUnwritten.1) ?_
    intro exit regs st hOn
    rcases exit with _ | ⟨_ | _, _⟩ | ⟨_ | _, _⟩ <;> exact hOn
  | Stmt.break target :: rest =>
    exact Body.triple_break e _ _ target rest fun _ _ hReg => hReg
  | Stmt.continue target :: rest =>
    exact Body.triple_continue e _ _ target rest fun _ _ hReg => hReg

structure Fn where
  frame  : Frame
  legend : Vector (Option String) frame.vars.length
  body   : Body frame 0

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


def Fn.arguments (f : Fn) (regs : Vector Register f.frame.vars.length)
: Vector Register f.frame.args.length :=
  Vector.ofFn fun i =>
    regs[i.val]'(by have := i.isLt; simp only [Frame.vars, List.length_append]; omega)


theorem Fn.enter_types
  (f : Fn)
  (args : Vector Register f.frame.args.length)
  (hArgTypes : SameTypes f.frame.args args)
  (oracle : Oracle)
:
  SameTypes f.frame.vars (f.enter args oracle).2
:= SameTypes.cast (List.append_assoc ..).symm
    (SameTypes.append hArgTypes (poisonRegisters_sameTypes oracle.poison _))


theorem Fn.arguments_types
  (f : Fn)
  (regs : Vector Register f.frame.vars.length)
  (hTypes : SameTypes f.frame.vars regs)
:
  SameTypes f.frame.args (f.arguments regs)
:= by
  intro i
  have h := hTypes ⟨i.val, by simp [Frame.vars]; omega⟩
  simpa [Fn.arguments, Frame.vars, List.getElem_append_left] using h


theorem Fn.leave_types
  (f : Fn)
  (regs : Vector Register f.frame.vars.length)
  (hTypes : SameTypes f.frame.vars regs)
:
  SameTypes f.frame.rets (Vector.ofFn (Fn.leave f regs))
:= by
  intro i
  have h := hTypes ⟨f.frame.args.length + i.val, by have := i.isLt; simp [Frame.vars]; omega⟩
  simpa [Fn.leave, Frame.vars, List.getElem_append_left, List.getElem_append_right] using h


def Fn.plan
  (e : Endian) (fuel : Nat) (f : Fn) (linkage : Linkage f.frame)
  (args : Vector Register f.frame.args.length)
  (hArgTypes : SameTypes f.frame.args args)
: VM { rets : Vector Register f.frame.rets.length // SameTypes f.frame.rets rets } :=
  match fuel with
  | 0 => throw .fuel
  | fuel + 1 => do
    let (st, oracle) ← get
    let entered := f.enter args oracle
    set (st, entered.1)
    let outcome ← Monda.plan e fuel linkage f.body entered.2 (Fn.enter_types f args hArgTypes oracle)
    match outcome.exit with
    | .finish | Exit.break _ =>
      pure ⟨Vector.ofFn (Fn.leave f outcome.regs),
        Fn.leave_types f outcome.regs outcome.same_types⟩
    | Exit.continue _ =>
      Fn.plan e fuel f linkage (f.arguments outcome.regs)
        (Fn.arguments_types f outcome.regs outcome.same_types)
termination_by structural fuel


def Fn.implementation
  (e : Endian) (fuel : Nat) (f : Fn) (linkage : Linkage f.frame)
: f.frame.signature.Plan :=
  fun _ _ args hArgTypes => f.plan e fuel linkage args hArgTypes


def Fn.Satisfies
  (e : Endian) (f : Fn) (linkage : Linkage f.frame) (spec : Spec f.frame.signature)
: Prop :=
  ∀ fuel, spec.SatisfiedBy (f.implementation e fuel linkage)


abbrev Fn.Pre (f : Fn) : Type :=
  Vector Register f.frame.args.length → State → Prop

abbrev Fn.Post (f : Fn) : Type :=
  Vector Register f.frame.rets.length → State → Prop

def Fn.Triple
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
  (Q : Vector Register f.frame.rets.length → State → Prop)
: Prop :=
  ∀ linkage fuel args (hArgTypes : SameTypes f.frame.args args) st oracle, P args st →
    (∀ rets st' oracle', (f.plan e fuel linkage args hArgTypes).run st oracle = (.ok rets, st', oracle') → Q rets.val st')

def Fn.posts (f : Fn) (invariant : f.Pre) (Q : f.Post) : Posts f.frame 0 where
  finish regs st := Q (Vector.ofFn (Fn.leave f regs)) st
  «break» _ regs st := Q (Vector.ofFn (Fn.leave f regs)) st
  «continue» _ regs st := invariant (f.arguments regs) st

theorem Fn.satisfies_of_body
  (e : Endian) (f : Fn) (linkage : Linkage f.frame) (spec : Spec f.frame.signature)
  (invariant : spec.Witness → f.Pre)
  (hEnter : ∀ witness (args : Vector Register f.frame.args.length) st,
    spec.pre () witness args st → invariant witness args st)
  (hBody : ∀ witness, Body.Triple e linkage
    (fun regs st => ∃ args oracle, regs = (f.enter args oracle).2 ∧ invariant witness args st)
    f.body
    (f.posts (invariant witness) (spec.post () witness)))
:
  Fn.Satisfies e f linkage spec
:= by
  have hTriple : ∀ witness fuel (args : Vector Register f.frame.args.length)
      (hArgTypes : SameTypes f.frame.args args) st oracle,
      invariant witness args st →
      ∀ outs st' oracle', (f.plan e fuel linkage args hArgTypes).run st oracle = (.ok outs, st', oracle') →
        spec.post () witness outs.val st' := by
    intro witness fuel
    induction fuel with
    | zero =>
      intro args hArgTypes st oracle hP outs st' oracle' hrun
      simp [show (Fn.plan e 0 f linkage args hArgTypes).run st oracle = (.error .fuel, st, oracle) from rfl] at hrun
    | succ fuel ih =>
      intro args hArgTypes st oracle hP outs st' oracle' hrun
      have hTypes := Fn.enter_types f args hArgTypes oracle
      simp only [Fn.plan, VM.run_bind, VM.run_get, VM.run_set] at hrun
      rcases hStep : (Monda.plan e fuel linkage f.body (f.enter args oracle).2 hTypes).run st (f.enter args oracle).1
        with ⟨stepResult, st₁, oracle₁⟩
      cases stepResult with
      | ok outcome =>
        simp only [hStep] at hrun
        have hQ := hBody witness fuel (f.enter args oracle).2 hTypes st (f.enter args oracle).1
          ⟨args, oracle, rfl, hP⟩ outcome st₁ oracle₁ hStep
        cases hExit : outcome.exit with
        | finish | «break» _ =>
          simp only [hExit, VM.run_pure, Prod.mk.injEq, Except.ok.injEq] at hrun
          obtain ⟨rfl, rfl, rfl⟩ := hrun
          rw [hExit] at hQ
          exact hQ
        | «continue» target =>
          simp only [hExit] at hrun
          rw [hExit] at hQ
          exact ih (f.arguments outcome.regs) (Fn.arguments_types f outcome.regs outcome.same_types)
            st₁ oracle₁ hQ outs st' oracle' hrun
      | error abort =>
        simp [hStep] at hrun
  intro fuel params hGuard witness inps hInpTypes st oracle hPre outs st' oracle' hrun
  have hrun : (Fn.plan e fuel f linkage inps hInpTypes).run st oracle = (Except.ok outs, st', oracle') := hrun
  exact hTriple witness fuel inps hInpTypes st oracle (hEnter witness inps st hPre) outs st' oracle' hrun


theorem Fn.triple_of_body
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
  (Q : Vector Register f.frame.rets.length → State → Prop)
:
  (∀ linkage, Body.Triple e linkage
    (fun regs st => ∃ args oracle, regs = (f.enter args oracle).2 ∧ P args st)
    f.body
    (f.posts P Q)) →
  Fn.Triple e f P Q
:= by
  intro hFrameTriple linkage fuel args hArgTypes st oracle hP rets st' oracle' hrun
  exact Fn.satisfies_of_body e f linkage (Spec.mk Unit (fun _ _ => P) (fun _ _ => Q))
    (fun _ => P) (fun _ args st hP => hP) (fun _ => hFrameTriple linkage)
    fuel () trivial () args hArgTypes st oracle hP rets st' oracle' hrun


theorem Fn.triple_conseq
  (e : Endian) (f : Fn) (P P' : f.Pre) (Q Q' : f.Post)
:
  (∀ args st, P args st → P' args st) →
  Fn.Triple e f P' Q' →
  (∀ rets st, Q' rets st → Q rets st) →
  Fn.Triple e f P Q
:= by
  intro hPP' hTriple hQ'Q linkage fuel args hArgTypes st oracle hP rets st' oracle' hrun
  exact hQ'Q rets st' (hTriple linkage fuel args hArgTypes st oracle (hPP' args st hP) rets st' oracle' hrun)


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
  (hBody : ∀ linkage args st, P args st →
    Body.Triple e linkage
      (fun regs _ => (Inventory.enter f args).Describes regs)
      f.body
      (f.posts P Q))
:
  Fn.Triple e f P Q
:= by
  apply Fn.triple_of_body
  intro linkage fuel regs hTypes st oracle hP
  obtain ⟨args, oracle', rfl, hPargs⟩ := hP
  exact hBody linkage args st hPargs fuel (f.enter args oracle').2 hTypes st oracle (Inventory.describes_enter f args oracle')


theorem Fn.satisfies_of_inventory
  (e : Endian) (f : Fn) (linkage : Linkage f.frame) (spec : Spec f.frame.signature)
  (invariant : spec.Witness → f.Pre)
  (hEnter : ∀ witness (args : Vector Register f.frame.args.length) st,
    spec.pre () witness args st → invariant witness args st)
  (hBody : ∀ witness args st, invariant witness args st →
    Body.Triple e linkage
      (fun regs _ => (Inventory.enter f args).Describes regs)
      f.body
      (f.posts (invariant witness) (spec.post () witness)))
:
  Fn.Satisfies e f linkage spec
:= by
  apply Fn.satisfies_of_body e f linkage spec invariant hEnter
  intro witness fuel regs hTypes st oracle hP
  obtain ⟨args, oracle', rfl, hPargs⟩ := hP
  exact hBody witness args st hPargs fuel (f.enter args oracle').2 hTypes st oracle (Inventory.describes_enter f args oracle')

def Inventory.leave
  (f : Fn)
  (inventory : Inventory f.frame)
  (i : Fin f.frame.rets.length)
: Option Register :=
  inventory[f.frame.args.length + i.val]'(by have := i.isLt; simp [Frame.vars]; omega)

theorem Body.triple_nil_inventory
  (e : Endian) (f : Fn) {linkage : Linkage f.frame} {depth : Nat}
  (Q : Vector Register f.frame.rets.length → State → Prop)
  {inventory : Inventory f.frame}
  {breakPost continuePost : Fin (depth + 1) → Frame.Assert f.frame}
  (hPost : ∀ (rets : Vector Register f.frame.rets.length) st,
    Q (Vector.ofFn fun i => (Inventory.leave f inventory i).getD rets[i]) st)
:
  Body.Triple (depth := depth) e linkage
    (fun regs _ => inventory.Describes regs)
    []
    ⟨(fun regs st => Q (Vector.ofFn $ Fn.leave f regs) st), breakPost, continuePost⟩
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

def Inventory.arguments
  (f : Fn)
  (inventory : Inventory f.frame)
  (i : Fin f.frame.args.length)
: Option Register :=
  inventory[i.val]'(by have := i.isLt; simp [Frame.vars]; omega)

theorem Body.triple_nil_arguments
  (e : Endian) (f : Fn) {linkage : Linkage f.frame} {depth : Nat}
  (invariant : f.Pre)
  {inventory : Inventory f.frame}
  {breakPost continuePost : Fin (depth + 1) → Frame.Assert f.frame}
  (hInvariant : ∀ (args : Vector Register f.frame.args.length) st,
    invariant (Vector.ofFn fun i => (Inventory.arguments f inventory i).getD args[i]) st)
:
  Body.Triple (depth := depth) e linkage
    (fun regs _ => inventory.Describes regs)
    []
    ⟨(fun regs st => invariant (f.arguments regs) st), breakPost, continuePost⟩
:= by
  apply Body.triple_nil
  intro regs st hDescribes
  have hInv := hInvariant (f.arguments regs) st
  have hEq : (Vector.ofFn fun i => (Inventory.arguments f inventory i).getD (f.arguments regs)[i])
      = f.arguments regs := by
    simp only [Fn.arguments]
    congr 1
    funext i
    simp only [Fin.getElem_fin, Vector.getElem_ofFn]
    cases hcase : Inventory.arguments f inventory i with
    | none => simp
    | some reg =>
      simp only [Option.getD_some]
      unfold Inventory.arguments at hcase
      exact (hDescribes ⟨i.val, by have := i.isLt; simp [Frame.vars]; omega⟩ reg hcase).symm
  rwa [hEq] at hInv

theorem Body.triple_nil_known
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {inventory : Inventory frame}
  {Known : Inventory frame → Prop}
  {breakPost continuePost : Fin (depth + 1) → Frame.Assert frame}
  (hKnown : Known inventory)
:
  Body.Triple (depth := depth) e linkage
    (fun regs _ => inventory.Describes regs)
    []
    ⟨(fun regs _ => ∃ inventory₁, Known inventory₁ ∧ inventory₁.Describes regs), breakPost, continuePost⟩
:= Body.triple_nil e _ _ fun _ _ hDescribes => ⟨inventory, hKnown, hDescribes⟩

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


def Register.ProductNat (w : Width) (product : Nat) (results : Vector Register 2) : Prop :=
  ∃ (word high : Register) (word' high' : Nat),
    results = #v[word, high]
    ∧ word.HoldsNat (.unsigned w) word'
    ∧ high.HoldsNat (.unsigned w) high'
    ∧ product = word' + 256 ^ w.size * high'
    ∧ word' < 256 ^ w.size
    ∧ high' < 256 ^ w.size


def Register.ProductInt (w : Width) (product : Int) (results : Vector Register 2) : Prop :=
  ∃ (word high : Register) (word' high' : Int),
    results = #v[word, high]
    ∧ word.HoldsInt (.signed w) word'
    ∧ high.HoldsInt (.signed w) high'
    ∧ product = word' + (256 ^ w.size : Nat) * high'
    ∧ (CWord.minInt w.size ≤ word' ∧ word' ≤ CWord.maxInt w.size)
    ∧ (CWord.minInt w.size ≤ high' ∧ high' ≤ CWord.maxInt w.size)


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


theorem Register.umul_holds
  {w : Width} {r₁ r₂ : Register} {a b : Nat}
  (hHolds₁ : r₁.HoldsNat (.unsigned w) a)
  (hHolds₂ : r₂.HoldsNat (.unsigned w) b)
:
  Register.ProductNat w (a * b)
    (Register.umul w r₁ r₂ hHolds₁.same_ty hHolds₂.same_ty)
:= by
  obtain ⟨ty₁, word₁⟩ := r₁
  obtain ⟨ty₂, word₂⟩ := r₂
  obtain ⟨hTy₁, hClean₁, hValue₁⟩ := hHolds₁
  obtain ⟨hTy₂, hClean₂, hValue₂⟩ := hHolds₂
  cases hTy₁
  cases hTy₂
  subst hValue₁
  subst hValue₂
  have hClean := (Taint.ripple_isClean _ _).mpr ⟨hClean₁, hClean₂⟩
  exact ⟨_, _, _, _, rfl, ⟨rfl, hClean, rfl⟩,
    ⟨rfl, by simp only [TWord.umul, hClean]; simp [Taint.isClean], rfl⟩,
    CWord.toNat_umul _ _, CWord.toNat_lt _, CWord.toNat_lt _⟩


theorem Register.imul_holds
  {w : Width} {r₁ r₂ : Register} {a b : Int}
  (hHolds₁ : r₁.HoldsInt (.signed w) a)
  (hHolds₂ : r₂.HoldsInt (.signed w) b)
:
  Register.ProductInt w (a * b)
    (Register.imul w r₁ r₂ hHolds₁.same_ty hHolds₂.same_ty)
:= by
  obtain ⟨ty₁, word₁⟩ := r₁
  obtain ⟨ty₂, word₂⟩ := r₂
  obtain ⟨hTy₁, hClean₁, hValue₁⟩ := hHolds₁
  obtain ⟨hTy₂, hClean₂, hValue₂⟩ := hHolds₂
  cases hTy₁
  cases hTy₂
  subst hValue₁
  subst hValue₂
  have hClean := (Taint.ripple_isClean _ _).mpr ⟨hClean₁, hClean₂⟩
  exact ⟨_, _, _, _, rfl, ⟨rfl, hClean, rfl⟩,
    ⟨rfl, by simp only [TWord.imul, hClean]; simp [Taint.isClean], rfl⟩,
    CWord.toInt_imul _ _,
    ⟨CWord.minInt_le_toInt _, CWord.toInt_le_maxInt _⟩,
    ⟨CWord.minInt_le_toInt _, CWord.toInt_le_maxInt _⟩⟩


theorem Register.set_holdsNat
  {w : Width} {number : Int}
  (hMin : 0 ≤ number)
  (hMax : number < (256 ^ w.size : Nat))
:
  (Register.set (.unsigned w) number).HoldsNat (.unsigned w) number.toNat
:= by
  refine ⟨rfl, decide_eq_true fun i => Vector.getElem_replicate i.isLt, ?_⟩
  show (CWord.iwrap w.size number).toNat = number.toNat
  rw [CWord.iwrap, CWord.toNat_wrap, Int.emod_eq_of_lt hMin hMax]
  exact Nat.mod_eq_of_lt (by omega)


theorem Register.set_holdsInt
  {w : Width} {number : Int}
  (hMin : CWord.minInt w.size ≤ number)
  (hMax : number ≤ CWord.maxInt w.size)
:
  (Register.set (.signed w) number).HoldsInt (.signed w) number
:= by
  refine ⟨rfl, decide_eq_true fun i => Vector.getElem_replicate i.isLt, ?_⟩
  show (CWord.iwrap w.size number).toInt = number
  rw [CWord.toInt_iwrap]
  unfold CWord.minInt at hMin
  unfold CWord.maxInt at hMax
  have hPositive : 0 < 256 ^ w.size := Nat.pow_pos (by decide)
  exact Int.bmod_eq_of_le (by omega) (by omega)


theorem Body.triple_pure_inventory
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {Q : Posts frame depth}
  {rest : Body frame depth}
  {inventory : Inventory frame}
  {op : Op frame}
  (outs : List (Slot frame))
  (results : Vector Register outs.length)
  (hRun : ∀ fuel regs hTypes st oracle, inventory.Describes regs →
    ∃ hTypes', (plan (depth := depth) e fuel linkage [.op op] regs hTypes).run st oracle
      = (.ok ⟨Frame.scatter regs outs results, .finish, hTypes'⟩, st, oracle))
  (hRest :
    let updated := Frame.scatter inventory outs (results.map some)
    Body.Triple e linkage (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e linkage (fun regs _ => inventory.Describes regs) (.op op :: rest) Q
:= by
  refine Body.triple_cons e _
    (fun regs' _ => Inventory.Describes (Frame.scatter inventory outs (results.map some)) regs')
    Q _ rest ?hPR hRest
  case hPR =>
    intro fuel regs hTypes st oracle hDescribes outcome st' oracle' hrun
    obtain ⟨hTypes', hEq⟩ := hRun fuel regs hTypes st oracle hDescribes
    rw [hEq] at hrun
    injection hrun with hok _
    injection hok with houtcome
    subst houtcome
    exact Inventory.describes_scatter inventory regs outs results hDescribes

theorem Body.triple_binary_inventory
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {Q : Posts frame depth}
  {rest : Body frame depth}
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
  (hRun : ∀ fuel regs hTypes st oracle
    (hFirst : regs[first].ty = firstTy) (hSecond : regs[second].ty = secondTy),
    ∃ hTypes', (plan (depth := depth) e fuel linkage [.op op] regs hTypes).run st oracle
      = (.ok ⟨Frame.scatter regs outs (apply regs[first] regs[second] hFirst hSecond), .finish, hTypes'⟩, st, oracle))
  (hFacts : Facts (apply a b hTy₁ hTy₂))
  (hRest : ∀ results, Facts results →
    let updated := Frame.scatter inventory outs (Vector.ofFn fun i => some results[i])
    Body.Triple e linkage (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e linkage (fun regs _ => inventory.Describes regs) (.op op :: rest) Q
:= by
  have hSome : (apply a b hTy₁ hTy₂).map some = Vector.ofFn fun i => some (apply a b hTy₁ hTy₂)[i]
  := by
    apply Vector.ext
    intro i hi
    simp

  refine Body.triple_pure_inventory e outs (apply a b hTy₁ hTy₂) ?_
    (by rw [hSome]; exact hRest _ hFacts)
  intro fuel regs hTypes st oracle hDescribes
  have hEq₁ : regs[first] = a := hDescribes first a ha
  have hEq₂ : regs[second] = b := hDescribes second b hb
  subst hEq₁
  subst hEq₂
  exact hRun fuel regs hTypes st oracle hTy₁ hTy₂

theorem plan_copy
  (e : Endian) (fuel : Nat) {frame : Frame} (linkage : Linkage frame) {depth : Nat}
  (t : Ty) (source target : Slot frame)
  (hwf : (⟨.copy, t, [source], [target]⟩ : Op.Raw frame).WF)
  (regs : Vector Register frame.vars.length) (hTypes : SameTypes frame.vars regs)
  (st : State) (oracle : Oracle)
:
  ∃ hTypes' : SameTypes frame.vars (Frame.scatter regs [target] #v[regs[source]]),
    (plan (depth := depth) e fuel linkage [.op ⟨⟨.copy, t, [source], [target]⟩, hwf⟩] regs hTypes).run st oracle
      = (.ok ⟨Frame.scatter regs [target] #v[regs[source]], .finish, hTypes'⟩, st, oracle)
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
  {linkage : Linkage frame}
  {depth : Nat}
  {Q : Posts frame depth}
  {rest : Body frame depth}
  {inventory : Inventory frame}
  {op : Op frame}
  {t : Ty}
  {source target : Slot frame}
  (hCopy : op.val = ⟨.copy, t, [source], [target]⟩)
  (hRest :
    let updated := Frame.scatter inventory [target] #v[inventory[source]]
    Body.Triple e linkage (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e linkage (fun regs _ => inventory.Describes regs) (.op op :: rest) Q
:= by
  obtain ⟨raw, hwf⟩ := op
  subst hCopy
  refine Body.triple_cons e _
    (fun regs' _ => Inventory.Describes (Frame.scatter inventory [target] #v[inventory[source]]) regs')
    Q _ rest ?hPR hRest
  intro fuel regs hTypes st oracle hDescribes outcome st' oracle' hrun
  obtain ⟨hTypes', hEq⟩ := plan_copy (depth := depth) e fuel linkage t source target hwf regs hTypes st oracle
  rw [hEq] at hrun
  injection hrun with hok _
  injection hok with houtcome
  subst houtcome
  exact Inventory.describes_copy inventory regs source target hDescribes

theorem Body.triple_set_inventory
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {Q : Posts frame depth}
  {rest : Body frame depth}
  {inventory : Inventory frame}
  {op : Op frame}
  {ty : Ty}
  {number : Int}
  {target : Slot frame}
  (hSet : op.val = ⟨.set, ⟨ty, number⟩, [], [target]⟩)
  (Facts : Register → Prop)
  (hFacts : Facts (Register.set ty number))
  (hRest : ∀ constant, Facts constant →
    let updated := Frame.scatter inventory [target] #v[some constant]
    Body.Triple e linkage (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e linkage (fun regs _ => inventory.Describes regs) (.op op :: rest) Q
:= by
  obtain ⟨raw, hwf⟩ := op
  subst hSet
  refine Body.triple_pure_inventory e [target] #v[Register.set ty number] ?_ ?_
  · intro fuel regs hTypes st oracle hDescribes
    exact ⟨_, rfl⟩
  · simpa using hRest _ hFacts

theorem Body.triple_call_inventory
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {Q : Posts frame depth}
  {rest : Body frame depth}
  {inventory : Inventory frame}
  {callee : Fin frame.callees.length}
  {params : frame.callees[callee].Params}
  {sources targets : List (Slot frame)}
  {hWF : (⟨.call, ⟨callee, params⟩, sources, targets⟩ : Op.Raw frame).WF}
  (spec : Spec frame.callees[callee])
  (hSatisfied : spec.SatisfiedBy (linkage callee))
  (witness : spec.Witness)
  (inps : Vector Register (frame.callees[callee].inps params).length)
  (hInps : ∀ i : Fin (frame.callees[callee].inps params).length,
    inventory[sources[i.val]'(Nat.lt_of_lt_of_eq i.isLt (Op.inps_length ⟨_, hWF⟩).symm)] =
      some inps[i])
  (hPre : ∀ st, spec.pre params witness inps st)
  (hRest : ∀ outs st, spec.post params witness outs st →
    let updated := Frame.scatter inventory targets (Vector.ofFn fun i : Fin targets.length =>
      some (outs[i.val]'(Nat.lt_of_lt_of_eq i.isLt (Op.outs_length ⟨_, hWF⟩).symm)))
    Body.Triple e linkage (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e linkage (fun regs _ => inventory.Describes regs)
    (.op ⟨⟨.call, ⟨callee, params⟩, sources, targets⟩, hWF⟩ :: rest) Q
:= by
  let s : Op frame := ⟨⟨.call, ⟨callee, params⟩, sources, targets⟩, hWF⟩
  refine Body.triple_cons e _
    (fun regs st => ∃ outs : Vector Register (frame.callees[callee].outs params).length,
      spec.post params witness outs st ∧
      Inventory.Describes (Frame.scatter inventory targets (Vector.ofFn fun i : Fin targets.length =>
        some (outs[i.val]'(Nat.lt_of_lt_of_eq i.isLt (Op.outs_length s).symm)))) regs)
    Q _ rest ?hPR ?hRQ
  case hRQ =>
    intro fuel regs hTypes st oracle ⟨outs, hPost, hDescribesUpdated⟩ outcome st' oracle' hrun
    exact hRest outs st hPost fuel regs hTypes st oracle hDescribesUpdated outcome st' oracle' hrun
  case hPR =>
    apply Body.triple_op
    intro regs hTypes st oracle hDescribes outs st' oracle' hCall
    have hInpsEq : (Frame.gather regs s.inps).cast s.inps_length = inps := by
      apply Vector.ext
      intro j hj
      let i : Fin (frame.callees[callee].inps params).length := ⟨j, hj⟩
      have hEq := hDescribes (sources[i.val]'(Nat.lt_of_lt_of_eq i.isLt (Op.inps_length s).symm))
        (inps[i]) (hInps i)
      simp only [Frame.gather, Vector.getElem_cast, Vector.getElem_ofFn]
      exact hEq
    subst hInpsEq
    have hPost := hSatisfied params hWF.valid_params witness
      ((Frame.gather regs s.inps).cast s.inps_length) (s.inps_fit regs hTypes) st oracle
      (hPre st) outs st' oracle' hCall
    refine ⟨outs.val, hPost, ?_⟩
    have hValEq : (outs.val.cast s.outs_length).map some =
        Vector.ofFn fun i : Fin targets.length =>
          some (outs.val[i.val]'(Nat.lt_of_lt_of_eq i.isLt (Op.outs_length s).symm)) := by
      apply Vector.ext
      intro i hi
      simp only [Vector.getElem_map, Vector.getElem_cast, Vector.getElem_ofFn]
    exact hValEq ▸ Inventory.describes_scatter inventory regs targets (outs.val.cast s.outs_length) hDescribes

theorem Body.triple_ite_inventory
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {Q : Posts frame depth}
  {inventory : Inventory frame}
  {slot : Slot frame}
  {hNumeric : frame.vars[slot].f ≠ .raw}
  {relation : Relation}
  {thenBody elseBody : Body frame depth}
  {condition : Register}
  {number : Int}
  (hCondition : inventory[slot] = some condition)
  (hNumber : ∀ hNotRaw, condition.toInt hNotRaw = number)
  (hThen : relation.Accepts number →
    Body.Triple e linkage (fun regs _ => inventory.Describes regs) thenBody Q)
  (hElse : ¬ relation.Accepts number →
    Body.Triple e linkage (fun regs _ => inventory.Describes regs) elseBody Q)
:
  Body.Triple e linkage (fun regs _ => inventory.Describes regs)
    [.ite slot hNumeric relation thenBody elseBody] Q
:= by
  intro fuel regs hTypes st oracle hDescribes outcome st' oracle' hrun
  obtain rfl := hDescribes slot condition hCondition
  simp only [plan_single, Stmt.plan, hNumber] at hrun
  by_cases hAccepts : relation.Accepts number
  · rw [if_pos hAccepts] at hrun
    exact hThen hAccepts fuel regs hTypes st oracle hDescribes outcome st' oracle' hrun
  · rw [if_neg hAccepts] at hrun
    exact hElse hAccepts fuel regs hTypes st oracle hDescribes outcome st' oracle' hrun

theorem Body.triple_ite_rest_inventory
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {Q : Posts frame depth}
  {rest : Body frame depth}
  {inventory : Inventory frame}
  {slot : Slot frame}
  {hNumeric : frame.vars[slot].f ≠ .raw}
  {relation : Relation}
  {thenBody elseBody : Body frame depth}
  {condition : Register}
  {number : Int}
  (Known : Inventory frame → Prop)
  (hCondition : inventory[slot] = some condition)
  (hNumber : ∀ hNotRaw, condition.toInt hNotRaw = number)
  (hThen : relation.Accepts number →
    Body.Triple e linkage (fun regs _ => inventory.Describes regs) thenBody
      { Q with finish := (fun regs _ => ∃ inventory₁, Known inventory₁ ∧ inventory₁.Describes regs) })
  (hElse : ¬ relation.Accepts number →
    Body.Triple e linkage (fun regs _ => inventory.Describes regs) elseBody
      { Q with finish := (fun regs _ => ∃ inventory₁, Known inventory₁ ∧ inventory₁.Describes regs) })
  (hRest : ∀ inventory₁, Known inventory₁ →
    Body.Triple e linkage (fun regs _ => inventory₁.Describes regs) rest Q)
:
  Body.Triple e linkage (fun regs _ => inventory.Describes regs)
    (.ite slot hNumeric relation thenBody elseBody :: rest) Q
:= by
  refine Body.triple_cons e _
    (fun regs _ => ∃ inventory₁, Known inventory₁ ∧ inventory₁.Describes regs)
    Q _ rest ?hIf ?hRest
  case hIf =>
    exact Body.triple_ite_inventory e hCondition hNumber hThen hElse
  case hRest =>
    intro fuel regs hTypes st oracle ⟨inventory₁, hKnown, hDescribes⟩ regs' st' oracle' hrun
    exact hRest inventory₁ hKnown fuel regs hTypes st oracle hDescribes regs' st' oracle' hrun


theorem Body.triple_loop_inventory
  (e : Endian)
  {frame : Frame}
  {linkage : Linkage frame}
  {depth : Nat}
  {Q : Posts frame depth}
  {rest : Body frame depth}
  {inventory : Inventory frame}
  {body : Body frame (depth + 1)}
  (Invariant : Inventory frame → Prop)
  (hEnter : Invariant inventory)
  (hBody : ∀ inventory₁, Invariant inventory₁ →
    Body.Triple e linkage (fun regs _ => inventory₁.Describes regs) body
      (Posts.iteration
        { Q with finish := (fun regs _ => ∃ inventory₂ : Inventory frame,
            Body.Triple e linkage (fun regs _ => inventory₂.Describes regs) rest Q ∧ inventory₂.Describes regs) }
        (fun regs _ => ∃ inventory₂ : Inventory frame, Invariant inventory₂ ∧ inventory₂.Describes regs)))
:
  Body.Triple e linkage (fun regs _ => inventory.Describes regs) (.loop body :: rest) Q
:= by
  refine Body.triple_cons e _
    (fun regs _ => ∃ inventory₂ : Inventory frame,
      Body.Triple e linkage (fun regs _ => inventory₂.Describes regs) rest Q ∧ inventory₂.Describes regs)
    Q _ rest ?hLoop ?hRest
  case hLoop =>
    refine Body.triple_conseq e _
      (fun regs _ => ∃ inventory₂ : Inventory frame, Invariant inventory₂ ∧ inventory₂.Describes regs)
      _ _ [.loop body] (fun regs st hDesc => ⟨inventory, hEnter, hDesc⟩) ?_ (fun _ _ _ h => h)
    refine Body.triple_loop e _ _ body ?_
    intro fuel regs hTypes st oracle ⟨inventory₁, hInv1, hDescribes⟩ outcome st' oracle' hrun
    exact hBody inventory₁ hInv1 fuel regs hTypes st oracle hDescribes outcome st' oracle' hrun
  case hRest =>
    intro fuel regs hTypes st oracle ⟨inventory₂, hTripleRest, hDescribes⟩ outcome st' oracle' hrun
    exact hTripleRest fuel regs hTypes st oracle hDescribes outcome st' oracle' hrun


structure Program where
  functions : List Fn
  resolve : (caller : Fin functions.length) →
    Fin functions[caller].frame.callees.length → Fin functions.length
  same_signature : ∀ (caller : Fin functions.length)
      (callee : Fin functions[caller].frame.callees.length),
    functions[resolve caller callee].frame.signature
      = functions[caller].frame.callees[callee]


def Program.linkage
  (e : Endian) (fuel : Nat) (program : Program)
  (caller : Fin program.functions.length)
: Linkage program.functions[caller].frame :=
  match fuel with
  | 0 => fun _ _ _ _ _ => throw .fuel
  | fuel + 1 => fun callee =>
    let target := program.resolve caller callee
    program.same_signature caller callee ▸
      program.functions[target].implementation e fuel (Program.linkage e fuel program target)
termination_by structural fuel


def Program.calleeSpecs (program : Program)
  (specs : (index : Fin program.functions.length) → Spec program.functions[index].frame.signature)
  (caller : Fin program.functions.length)
  (callee : Fin program.functions[caller].frame.callees.length)
: Spec program.functions[caller].frame.callees[callee] :=
  program.same_signature caller callee ▸ specs (program.resolve caller callee)


def Program.Satisfies
  (e : Endian) (program : Program)
  (specs : (index : Fin program.functions.length) → Spec program.functions[index].frame.signature)
: Prop :=
  ∀ fuel index,
    Fn.Satisfies e program.functions[index] (program.linkage e fuel index) (specs index)

theorem Program.satisfies
  (e : Endian) (program : Program)
  (specs : (index : Fin program.functions.length) → Spec program.functions[index].frame.signature)
  (hFunctions : ∀ index (linkage : Linkage program.functions[index].frame),
    linkage.Satisfies (program.calleeSpecs specs index) →
    Fn.Satisfies e program.functions[index] linkage (specs index))
: program.Satisfies e specs := by
  have hCast : ∀ {sig1 sig2 : Signature} (h : sig1 = sig2)
      (spec : Spec sig1) (impl : sig1.Plan),
      spec.SatisfiedBy impl → (h ▸ spec).SatisfiedBy (h ▸ impl) := by
    intro sig1 sig2 h
    cases h
    intro spec impl hSat
    exact hSat
  have hLinkage : ∀ fuel index,
      (program.linkage e fuel index).Satisfies (program.calleeSpecs specs index) := by
    intro fuel
    induction fuel with
    | zero =>
      intro index callee params hGuard witness inps hInpTypes st oracle hpre outs st' oracle' hrun
      simp [show (Program.linkage e 0 program index callee params hGuard inps hInpTypes).run st oracle
        = (.error .fuel, st, oracle) from rfl] at hrun
    | succ fuel ih =>
      intro index callee
      have hSat := hFunctions (program.resolve index callee)
        (program.linkage e fuel (program.resolve index callee))
        (ih (program.resolve index callee)) fuel
      show (program.calleeSpecs specs index callee).SatisfiedBy
        (program.linkage e (fuel + 1) index callee)
      unfold Program.calleeSpecs Program.linkage
      exact hCast (program.same_signature index callee) _ _ hSat
  unfold Program.Satisfies
  intro fuel index
  exact hFunctions index (program.linkage e fuel index) (hLinkage fuel index)


end Monda
