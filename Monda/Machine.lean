import Lean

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


/-- The byte a non-fragment grain carries. -/

def Grain.toByte : (grain : Grain) → (∀ p i, grain ≠ .frag p i) → Byte
  | .byte b,   _       => b
  | .frag p i, hNoFrag => absurd rfl (hNoFrag p i)

theorem Grain.toByte_eq
  {grain : Grain} {byte : Byte}
  (hEq : grain = .byte byte)
  (hNoFrag : ∀ p i, grain ≠ .frag p i)
:
  grain.toByte hNoFrag = byte
:= by
  subst hEq
  rfl


/-- `n` grains, in a register or in memory. -/

@[ext] structure Grains (n : Nat) where
  data : Vector Grain n


def Grains.NoFrag {n : Nat} (grains : Grains n) : Prop :=
  ∀ p i, Grain.frag p i ∉ grains.data

def Grains.tail {n : Nat} (g : Grains (n+1)) : Grains n := ⟨g.data.tail⟩




def Grains.reverse {n : Nat} (g : Grains n) : Grains n := ⟨g.data.reverse⟩


def Grains.ofBytes {n : Nat} (bytes : Vector Byte n) : Grains n :=
  ⟨bytes.map Grain.byte⟩

def Grains.poison {n : Nat} (bytes : Vector UInt8 n) : Grains n :=
  Grains.ofBytes (bytes.map fun val => ⟨val, true⟩)

theorem Grains.ofBytes_noFrag
  {n : Nat} (bytes : Vector Byte n)
:
  (Grains.ofBytes bytes).NoFrag
:= by
  intro p i hmem
  simp only [Grains.ofBytes] at hmem
  obtain ⟨_, _, hByte⟩ := Vector.mem_map.mp hmem
  exact absurd hByte (by simp)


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


theorem Width.size_succ (w : Width) : ∃ k, w.size = k + 1 := by
  cases w with
  | b1 => exact ⟨0, rfl⟩
  | b2 => exact ⟨1, rfl⟩
  | b4 => exact ⟨3, rfl⟩
  | b8 => exact ⟨7, rfl⟩
  | sz =>
      have h : 0 < ADDR_SIZE := by have := ADDR_BITS_ge8; unfold ADDR_SIZE; omega
      exact Nat.exists_eq_succ_of_ne_zero (Nat.pos_iff_ne_zero.mp h)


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

abbrev Ty.u32 : Ty := ⟨.b4, .unsigned⟩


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

def Signature.add : Signature where
  Params := Ty
  guard  := fun t => t.f ≠ .raw
  inps   := fun t => [t, t]
  outs   := fun t => [t, t]


/-- A register value: a machine word, its `grains` least significant
first, regardless of `Endian` — `Endian` only governs the order
`load`/`store` use between memory and a register. -/

structure Register where
  ty     : Ty
  grains : Grains ty.w.size



/-- A numeric register holds no pointer fragments. -/

def Register.WF (r : Register) : Prop :=
  r.ty.f ≠ .raw → r.grains.NoFrag

/-- `n`'s `ADDR_SIZE` grains, least-significant first. -/

def Grains.ofNat (n : Nat) : Grains Width.sz.size :=
  ⟨Vector.ofFn (fun i => .byte ⟨UInt8.ofNat (n / 256 ^ i.val), false⟩)⟩


/-- `p`'s `ADDR_SIZE` grains, as CompCert-style pointer fragments. -/

def Grains.ofPtr (p : Pointer) : Grains Width.sz.size :=
  ⟨Vector.ofFn (fun i => .frag p i)⟩


/-- Dispatches `mkReg`'s payload: how `α` denotes the `w.size` grains of
a register. -/

class ToGrains (w : Width) (α : Type) where
  toGrains : α → Grains w.size

instance : ToGrains .sz Nat     := ⟨Grains.ofNat⟩
instance : ToGrains .sz Pointer := ⟨Grains.ofPtr⟩
instance (w : Width) : ToGrains w (Grains w.size) := ⟨id⟩


/-- The register of width `w` and facet `f`, built from `v` via
`ToGrains` — a raw `Grains w.size`, or a `Nat`/`Pointer` at `w = .sz`. -/

def mkReg (w : Width) (f : Facet) {α : Type} [ToGrains w α] (v : α) : Register :=
  ⟨⟨w, f⟩, ToGrains.toGrains v⟩


/-- One all-poison register per type in `tys`, each byte read off `tape`
in turn, and the tape moved past all of them. -/

def poisonRegisters (tape : Tape UInt8)
: (tys : List Ty) → Tape UInt8 × Vector Register tys.length
  | [] => (tape, #v[])
  | ty :: tys =>
    let (tape₁, bytes) := tape.ask ty.w.size
    let (tape₂, regs) := poisonRegisters tape₁ tys
    (tape₂, (#v[mkReg ty.w ty.f (Grains.poison bytes)] ++ regs).cast (Nat.add_comm 1 tys.length))


/-- Bytes to a number, least-significant byte first; `none` if any byte
is poison or a pointer fragment. -/

def Grains.toNat : {n : Nat} → Grains n → Option Nat
  | 0,     _ => some 0
  | _ + 1, v =>
    match v.data.head with
    | .frag ..            => none
    | .byte ⟨_, true⟩     => none
    | .byte ⟨b, false⟩    => (Grains.toNat v.tail).map (fun r => b.toNat + 256 * r)


/-- `r` is of type `t` and denotes the number `n`. -/

structure Register.Holds (r : Register) (t : Ty) (n : Nat) : Prop where
  same_ty    : r.ty = t
  same_value : r.grains.toNat = some n

theorem Register.Holds.of_eq
  {r : Register} {t : Ty} {n m : Nat}
  (hHolds : r.Holds t n)
  (hEq : n = m)
:
  r.Holds t m
:= hEq ▸ hHolds


structure Register.Fits (r : Register) (t : Ty) : Prop where
  same_ty : r.ty = t
  wf      : r.WF


def SameTypes (tys : List Ty) (regs : Vector Register tys.length) : Prop :=
  ∀ i : Fin tys.length, regs[i].Fits tys[i]


theorem SameTypes.pair
  {t : Ty} {first second : Register}
  (hFirst : first.Fits t) (hSecond : second.Fits t)
:
  SameTypes [t, t] #v[first, second]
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


/-- A register built as all-poison carries no pointer fragments at all,
regardless of facet. -/

theorem Register.poison_wf {w : Width} {f : Facet} (bytes : Vector UInt8 w.size) :
    (mkReg w f (Grains.poison bytes)).WF := by
  intro _
  exact Grains.ofBytes_noFrag (bytes.map fun val => ⟨val, true⟩)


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
        | ⟨0, _⟩ => ⟨rfl, Register.poison_wf _⟩
        | ⟨_ + 1, hBound⟩ => by simp at hBound)
      (ih (tape := (tape.ask ty.w.size).1))


/-- Truthiness in `ite`: a set flag. Anything else is false. -/

def Register.truthy : Register → Bool
  | ⟨⟨.b1, _⟩, g⟩ =>
    match Grains.toNat g with
    | some n => n != 0
    | none   => false
  | _ => false


def Grains.cons {n : Nat} (x : Grain) (xs : Grains n) : Grains (n+1) :=
  ⟨⟨#[x] ++ xs.data.toArray, by simp; omega⟩⟩

def Byte.cons {n : Nat} (byte : Byte) (bytes : Vector Byte n) : Vector Byte (n+1) :=
  (#v[byte] ++ bytes).cast (Nat.add_comm 1 n)

theorem Grains.ofBytes_cons
  {n : Nat} (byte : Byte) (bytes : Vector Byte n)
:
  Grains.ofBytes (Byte.cons byte bytes) = Grains.cons (.byte byte) (Grains.ofBytes bytes)
:= by
  ext i hi
  cases i <;> simp [Grains.ofBytes, Byte.cons, Grains.cons]


/-- `b` zero-extended to `n` grains; the poison mark on `b` carries
over to the result (zero padding does not clear it). -/

def Grains.zext {n : Nat} (b : Byte) : Grains n :=
  Grains.ofBytes (Vector.ofFn fun i => ⟨if i.val = 0 then b.val else 0, b.poisoned⟩)


def Grains.zero (n : Nat) : Grains n := ⟨Vector.replicate n (.byte ⟨0, false⟩)⟩


/-- If `g`'s grains hold no pointer fragment, neither does its head. -/

theorem Grains.noFrag_head {n : Nat} {g : Grains (n+1)} (h : g.NoFrag) :
    ∀ p i, g.data.head ≠ Grain.frag p i := by
  intro p i heq
  apply h p i
  have hh : g.data.head = g.data[0] := by simp [Vector.head]
  rw [hh] at heq
  rw [← heq]
  exact Vector.getElem_mem (by omega)


/-- If `g`'s grains hold no pointer fragment, neither does its tail. -/

theorem Grains.noFrag_tail {n : Nat} {g : Grains (n+1)} (h : g.NoFrag) :
    g.tail.NoFrag := by
  intro p i hmem
  obtain ⟨j, hj, hv⟩ := Vector.getElem_of_mem hmem
  have hshift : g.tail.data[j]'hj = g.data[j+1]'(by omega) := by
    simp [Grains.tail, Vector.tail, Nat.add_comm]
  exact h p i (hshift.symm.trans hv ▸ Vector.getElem_mem (show j+1 < n+1 by omega))


/-- What adding two byte strings gives: the bytes of the sum and the flags. -/

structure AluResult (n : Nat) where
  bytes     : Vector Byte n
  carry     : Fin 2
  signedOvf : Fin 2
  poisoned  : Bool


/-- Sum and overflow flag. Both inputs carry no pointer fragment and
the facet is not `raw`; the result is poisoned from the first poisoned
byte (least significant) up, and so is the flag. -/

def Grains.add
  {w : Width} (f : Facet) (g₁ g₂ : Grains w.size)
  (hNumeric : f ≠ .raw)
  (h₁ : g₁.NoFrag) (h₂ : g₂.NoFrag)
: Grains w.size × Grains w.size
:=
  let result := go g₁ g₂ h₁ h₂ 0 0 false
  let ovf : Fin 2 :=
    match f, hNumeric with
    | .unsigned, _        => result.carry
    | .signed,   _        => result.signedOvf
    | .raw,      hNumeric => absurd rfl hNumeric
  (Grains.ofBytes result.bytes, Grains.zext ⟨UInt8.ofNat ovf.val, result.poisoned⟩)
where
  go
  : {n : Nat} → (g₁ g₂ : Grains n) →
    g₁.NoFrag → g₂.NoFrag →
    Fin 2 → Fin 2 → Bool → AluResult n
    | 0,   _,  _,  _,  _,  carry, signedOvf, poisoned => ⟨#v[], carry, signedOvf, poisoned⟩
    | _+1, g₁, g₂, h₁, h₂, carry, _,         poisoned =>
      let first  := g₁.data.head.toByte (Grains.noFrag_head h₁)
      let second := g₂.data.head.toByte (Grains.noFrag_head h₂)
      let total := first.val.toNat + second.val.toNat + carry.val
      let (sum, carry') : UInt8 × Fin 2 :=
        if total ≥ 256 then (UInt8.ofNat (total - 256), 1) else (UInt8.ofNat total, 0)
      let signBit (x : UInt8) : Bool := 128 ≤ x.toNat
      let signedOvf' : Fin 2 :=
        if signBit first.val == signBit second.val && signBit first.val != signBit sum then 1 else 0
      let poisoned' := poisoned || first.poisoned || second.poisoned
      let rest :=
        go g₁.tail g₂.tail (Grains.noFrag_tail h₁) (Grains.noFrag_tail h₂) carry' signedOvf' poisoned'
      ⟨Byte.cons ⟨sum, poisoned'⟩ rest.bytes, rest.carry, rest.signedOvf, rest.poisoned⟩


/-- The sum `Grains.add` produces carries no pointer fragment. -/

theorem Grains.add_sum_noFrag
  {w : Width} (f : Facet) (g₁ g₂ : Grains w.size)
  (hNumeric : f ≠ .raw)
  (h₁ : g₁.NoFrag) (h₂ : g₂.NoFrag)
: (Grains.add f g₁ g₂ hNumeric h₁ h₂).1.NoFrag := by
  simp only [Grains.add]
  exact Grains.ofBytes_noFrag _


/-- The overflow flag `Grains.add` produces carries no pointer
fragment: it is built from a plain byte via `zext`. -/

theorem Grains.add_ovf_noFrag
  {w : Width} (f : Facet) (g₁ g₂ : Grains w.size)
  (hNumeric : f ≠ .raw)
  (h₁ : g₁.NoFrag) (h₂ : g₂.NoFrag)
: (Grains.add f g₁ g₂ hNumeric h₁ h₂).2.NoFrag := by
  simp only [Grains.add, Grains.zext]
  exact Grains.ofBytes_noFrag _


def Register.add
  (t : Ty) (r₁ r₂ : Register) (hTy₁ : r₁.ty = t) (hTy₂ : r₂.ty = t)
  (hNumeric : t.f ≠ .raw) (hWF₁ : r₁.WF) (hWF₂ : r₂.WF)
: Register × Register :=
  let g₁ : Grains t.w.size := hTy₁ ▸ r₁.grains
  let g₂ : Grains t.w.size := hTy₂ ▸ r₂.grains
  have hFrag₁ : g₁.NoFrag := by
    subst hTy₁; exact hWF₁ hNumeric
  have hFrag₂ : g₂.NoFrag := by
    subst hTy₂; exact hWF₂ hNumeric
  let (sumGrains, ovfGrains) := Grains.add t.f g₁ g₂ hNumeric hFrag₁ hFrag₂
  (mkReg t.w t.f sumGrains, mkReg t.w t.f ovfGrains)


theorem Register.add_fits
  (t : Ty) (r₁ r₂ : Register)
  (hTy₁ : r₁.ty = t) (hTy₂ : r₂.ty = t)
  (hNumeric : t.f ≠ .raw) (hWF₁ : r₁.WF) (hWF₂ : r₂.WF)
:
  (Register.add t r₁ r₂ hTy₁ hTy₂ hNumeric hWF₁ hWF₂).1.Fits t ∧
  (Register.add t r₁ r₂ hTy₁ hTy₂ hNumeric hWF₁ hWF₂).2.Fits t
:= by
  have hFrag₁ : (hTy₁ ▸ r₁.grains : Grains t.w.size).NoFrag := by
    subst hTy₁; exact hWF₁ hNumeric
  have hFrag₂ : (hTy₂ ▸ r₂.grains : Grains t.w.size).NoFrag := by
    subst hTy₂; exact hWF₂ hNumeric
  refine ⟨⟨rfl, ?_⟩, ⟨rfl, ?_⟩⟩ <;> intro _
  · exact Grains.add_sum_noFrag t.f _ _ hNumeric hFrag₁ hFrag₂
  · exact Grains.add_ovf_noFrag t.f _ _ hNumeric hFrag₁ hFrag₂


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


/-- The register of width `w` and facet `f` built from the `w.size`
grains at `p` in `block`. `little` reads memory in register order,
`big` reverses it. -/

def loadVal
  (e : Endian) (p : Pointer) (w : Width) (f : Facet) (block : HeapBlock)
  (hInbound : p.offset + w.size ≤ block.grains.size)
: Register :=
  let memGrains : Grains w.size :=
    ⟨Vector.ofFn fun j : Fin w.size => block.grains[p.offset + j.val]'(by omega)⟩
  let regGrains : Grains w.size :=
    match e with
    | .little => memGrains
    | .big    => memGrains.reverse
  mkReg w f regGrains


/-- `block` with its `w.size` grains at `p.offset` replaced by `regGrains`,
mirroring `loadVal`: `little` writes `regGrains` in memory order, `big`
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


inductive Stop
  | ub
  | fuel
  deriving Repr, DecidableEq


abbrev VM := ExceptT Stop (StateM $ State × Oracle)


def VM.run {α : Type} (m : VM α) (st : State) (oracle : Oracle)
: Except Stop α × State × Oracle :=
  (ExceptT.run m).run (st, oracle)


theorem VM.run_bind
  {α β : Type} (action : VM α) (continuation : α → VM β)
  (st : State) (oracle : Oracle)
:
  (action >>= continuation).run st oracle = match action.run st oracle with
    | (.ok value, st₁, oracle₁) => (continuation value).run st₁ oracle₁
    | (.error stop, st₁, oracle₁) => (.error stop, st₁, oracle₁)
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


/-- Instructions of the machine. -/

inductive Instruction
  | load | store | alloc | copy | add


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
  | .add => Signature.add


def Instruction.plan.add (t : Ty)
  (inps : Vector Register 2) (hInpTypes : SameTypes [t, t] inps)
  (hNumeric : t.f ≠ .raw)
: VM { outs : Vector Register 2 // SameTypes [t, t] outs } :=
  let hFirst  := (hInpTypes ⟨0, by simp⟩).same_ty
  let hSecond := (hInpTypes ⟨1, by simp⟩).same_ty
  let hWF₁    := (hInpTypes ⟨0, by simp⟩).wf
  let hWF₂    := (hInpTypes ⟨1, by simp⟩).wf
  let result  := Register.add t inps[0] inps[1] hFirst hSecond hNumeric hWF₁ hWF₂
  have hFits := Register.add_fits t inps[0] inps[1] hFirst hSecond hNumeric hWF₁ hWF₂
  have hOutTypes : SameTypes [t, t] #v[result.1, result.2] :=
    SameTypes.pair hFits.1 hFits.2
  pure ⟨#v[result.1, result.2], hOutTypes⟩


def Instruction.plan (_e : Endian)
  (instr : Instruction) (params : instr.signature.Params)
  (hGuard : instr.signature.guard params)
  (inps : Vector Register (instr.signature.inps params).length)
  (hInpTypes : SameTypes (instr.signature.inps params) inps)
: VM { outs : Vector Register (instr.signature.outs params).length //
       SameTypes (instr.signature.outs params) outs } :=
  match instr, params, hGuard, inps, hInpTypes with
  | .copy, _, _,      inps, hInpTypes => pure ⟨inps, hInpTypes⟩
  | .add,  t, hGuard, inps, hInpTypes => Instruction.plan.add t inps hInpTypes hGuard
  | _,    _, _,      _,    _         => throw .ub


structure Frame where
  args : List Ty
  rets : List Ty
  auxs : List Ty


def Frame.vars (frame : Frame) : List Ty := frame.args ++ frame.rets ++ frame.auxs

abbrev Slot (frame : Frame) : Type := Fin frame.vars.length


structure Stmt.Raw (frame : Frame) where
  instr  : Instruction
  params : instr.signature.Params
  inps   : List (Slot frame)
  outs   : List (Slot frame)


structure Stmt.Raw.WF {frame : Frame} (s : Stmt.Raw frame) : Prop where
  valid_params : s.instr.signature.guard s.params
  same_inps    : s.inps.map frame.vars.get = s.instr.signature.inps s.params
  same_outs    : s.outs.map frame.vars.get = s.instr.signature.outs s.params


instance {frame : Frame} (s : Stmt.Raw frame) : Decidable s.WF :=
  decidable_of_iff
    (s.instr.signature.guard s.params ∧
      s.inps.map frame.vars.get = s.instr.signature.inps s.params ∧
      s.outs.map frame.vars.get = s.instr.signature.outs s.params)
    ⟨fun ⟨g, i, o⟩ => ⟨g, i, o⟩, fun ⟨g, i, o⟩ => ⟨g, i, o⟩⟩


def Stmt (frame : Frame) := { s : Stmt.Raw frame // s.WF }

abbrev Stmt.instr {frame : Frame} (s : Stmt frame) : Instruction := s.val.instr
abbrev Stmt.params {frame : Frame} (s : Stmt frame) : s.instr.signature.Params := s.val.params
abbrev Stmt.inps {frame : Frame} (s : Stmt frame) : List (Slot frame) := s.val.inps
abbrev Stmt.outs {frame : Frame} (s : Stmt frame) : List (Slot frame) := s.val.outs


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


theorem Stmt.outs_length {frame : Frame} (s : Stmt frame) :
    (s.instr.signature.outs s.params).length = s.outs.length := by
  simpa using (congrArg List.length s.property.same_outs).symm


theorem Stmt.outs_fit {frame : Frame} (s : Stmt frame)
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


theorem Stmt.inps_length {frame : Frame} (s : Stmt frame) :
    s.inps.length = (s.instr.signature.inps s.params).length := by
  simpa using congrArg List.length s.property.same_inps


theorem Stmt.inps_fit {frame : Frame} (s : Stmt frame)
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


def Stmt.plan
  (e : Endian) {frame : Frame} (s : Stmt frame)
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


abbrev Body (frame : Frame) : Type := List (Stmt frame)


def plan
  (e : Endian) {frame : Frame}
  (body : Body frame)
  (regs : Vector Register frame.vars.length)
  (hTypes : SameTypes frame.vars regs)
: VM (Vector Register frame.vars.length) :=
  match body with
  | [] => pure regs
  | s :: rest => do
    let regs₁ ← s.plan e regs hTypes
    plan e rest regs₁.val regs₁.property


def Body.Triple
  (e : Endian) {frame : Frame}
  (P : Frame.Assert frame) (body : Body frame) (Q : Frame.Assert frame)
: Prop :=
  ∀ regs (hTypes : SameTypes frame.vars regs) st oracle, P regs st →
    (∀ regs' st' oracle', (plan e body regs hTypes).run st oracle = (.ok regs', st', oracle') → Q regs' st')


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
  exact ⟨regs, st, oracle, rfl⟩


theorem Body.ahalts_cons
  (e : Endian) {frame : Frame} (P R : Frame.Assert frame)
  (s : Stmt frame) (body : Body frame)
:
  Body.AHalts e P [s] →
  Body.Triple e P [s] R →
  Body.AHalts e R body →
  Body.AHalts e P (s :: body)
:= by
  intro hAHalts1 hPR hAHalts2 regs hTypes st oracle hP
  rcases hStep : (s.plan e regs hTypes).run st oracle with ⟨stepResult, st₁, oracle₁⟩
  cases stepResult with
  | ok regs₁ =>
    have hSingletonRun : (plan e [s] regs hTypes).run st oracle = (.ok regs₁.val, st₁, oracle₁) := by
      simp only [plan, VM.run_bind, hStep]
      rfl
    have hR := hPR regs hTypes st oracle hP regs₁.val st₁ oracle₁ hSingletonRun
    obtain ⟨regs', st', oracle', hrun2⟩ := hAHalts2 regs₁.val regs₁.property st₁ oracle₁ hR
    refine ⟨regs', st', oracle', ?_⟩
    simp only [plan, VM.run_bind, hStep]
    exact hrun2
  | error stop =>
    exfalso
    obtain ⟨regs₁', st₁', oracle₁', hrun1⟩ := hAHalts1 regs hTypes st oracle hP
    have hErrorRun : (plan e [s] regs hTypes).run st oracle = (.error stop, st₁, oracle₁) := by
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
  (s : Stmt frame) (body : Body frame)
:
  Body.Triple e P [s] R →
  Body.Triple e R body Q →
  Body.Triple e P (s :: body) Q
:= by
  intro hPR hRQ regs hTypes st oracle hP regs' st' oracle' hrun
  simp only [plan] at hrun
  rw [VM.run_bind] at hrun
  rcases hStep : (s.plan e regs hTypes).run st oracle with ⟨stepResult, st₁, oracle₁⟩
  cases stepResult with
  | ok regs₁ =>
    rw [hStep] at hrun
    have hSingletonRun : (plan e [s] regs hTypes).run st oracle = (.ok regs₁.val, st₁, oracle₁) := by
      simp only [plan, VM.run_bind, hStep]
      rfl
    have hR := hPR regs hTypes st oracle hP regs₁.val st₁ oracle₁ hSingletonRun
    exact hRQ regs₁.val regs₁.property st₁ oracle₁ hR regs' st' oracle' hrun
  | error stop =>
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

structure Fn.Raw where
  frame  : Frame
  legend : Vector (Option String) frame.vars.length
  body   : Body frame


def Fn.Raw.WF (f : Fn.Raw) : Prop := ∀ s ∈ f.body, s.val.WF


instance (f : Fn.Raw) : Decidable f.WF :=
  inferInstanceAs (Decidable (∀ s ∈ f.body, s.val.WF))


def Fn := { f : Fn.Raw // f.WF }


abbrev Fn.frame (f : Fn) : Frame := f.val.frame
abbrev Fn.body (f : Fn) : Body f.frame := f.val.body

def Fn.outputNames (f : Fn) (stmt : Stmt f.frame) : List (Option String) :=
  stmt.outs.map fun slot => f.val.legend[slot]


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
  pure (Vector.ofFn (Fn.leave f regs'))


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
  | error stop =>
    have hFullRun : (f.plan e args hArgTypes).run st oracle = (.error stop, st₁, oracle₁) := by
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

macro "step_enter" : tactic => `(tactic| (
  apply Fn.triple_of_inventory
  intro args st pre
  repeat obtain ⟨_, pre⟩ : _ ∧ _ := pre
  subst args
  try clear st
  compute_inventory))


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

macro "step_finalize" : tactic => `(tactic| (
  apply Body.triple_nil_inventory
  intro rets st
  and_intros
  all_goals try refine Register.Holds.of_eq (by assumption) ?_
  all_goals (try clear st; try clear rets)))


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

macro_rules
  | `(#inst $[$outs:cell],* := $i:ident $p $[$inps:cell]*) => do
    let instr := Lean.mkIdentFrom i (`Instruction ++ i.getId)
    let cellSlot : Lean.TSyntax `cell → Lean.MacroM (Lean.TSyntax `num)
      | `(cell| % $slot:num)   => pure slot
      | `(cell| % $name:ident) => Lean.Macro.throwErrorAt name "cell names are only allowed inside #fn"
      | _                      => Lean.Macro.throwUnsupported
    let outs ← outs.mapM cellSlot
    let inps ← inps.mapM cellSlot
    `(⟨⟨$instr, $p, [$[⟨$inps, by decide⟩],*], [$[⟨$outs, by decide⟩],*]⟩, by decide⟩)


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
    elabTerm (← `((⟨{ frame := $frame, legend := #v[$entries,*], body := $body }, by decide⟩ : Fn))) none


theorem Grains.toNat_cons
  {n : Nat} (b : UInt8) (xs : Grains n)
: Grains.toNat (Grains.cons (.byte ⟨b, false⟩) xs) = (Grains.toNat xs).map (fun r => b.toNat + 256 * r) := by
  have hh : (Grains.cons (.byte ⟨b, false⟩) xs).data.head = .byte ⟨b, false⟩ := by
    simp [Grains.cons, Vector.head]
  have ht : (Grains.cons (.byte ⟨b, false⟩) xs).tail = xs := by
    ext i hi
    simp [Grains.tail, Grains.cons]
  rw [Grains.toNat, hh, ht]

theorem Grains.toNat_zero (n : Nat) : Grains.toNat (Grains.zero n) = some 0 := by
  induction n with
  | zero => rfl
  | succ n ih =>
    have he : Grains.zero (n+1) = Grains.cons (Grain.byte ⟨0, false⟩) (Grains.zero n) := by
      simp only [Grains.zero, Grains.cons, Grains.mk.injEq]
      ext i hi
      simp [Array.getElem_append, Array.getElem_replicate]
    rw [he, Grains.toNat_cons, ih]
    rfl

theorem Grains.toNat_zext
  (w : Width) (x : UInt8)
: Grains.toNat (Grains.zext (n := w.size) ⟨x, false⟩)
  = some x.toNat := by
  obtain ⟨k, hk⟩ := w.size_succ
  generalize hn : w.size = n at hk ⊢
  subst hk
  clear hn
  have he : Grains.zext (n := k+1) (⟨x, false⟩ : Byte)
      = Grains.cons (Grain.byte ⟨x, false⟩) (Grains.zero k) := by
    simp only [Grains.zext, Grains.ofBytes, Grains.cons, Grains.zero, Grains.mk.injEq]
    ext i hi
    by_cases hi0 : i = 0 <;> simp [hi0, Array.getElem_append, Array.getElem_replicate]
  rw [he, Grains.toNat_cons, Grains.toNat_zero]
  rfl


theorem Grains.toNat_split
  {n : Nat} {grains : Grains (n+1)} {value : Nat}
  (hValue : grains.toNat = some value)
:
  ∃ byte rest,
    grains.data.head = .byte ⟨byte, false⟩ ∧
    grains.tail.toNat = some rest ∧
    value = byte.toNat + 256 * rest
:= by
  cases hHead : grains.data.head with
  | frag p i => simp [Grains.toNat, hHead] at hValue
  | byte b =>
    obtain ⟨byteVal, poisoned⟩ := b
    cases poisoned with
    | true => simp [Grains.toNat, hHead] at hValue
    | false =>
      simp [Grains.toNat, hHead] at hValue
      obtain ⟨rest, hRest, hEq⟩ := hValue
      exact ⟨byteVal, rest, rfl, hRest, by omega⟩

theorem Grains.add.go_sum
  {n : Nat} {g₁ g₂ : Grains n}
  (hf₁ : g₁.NoFrag) (hf₂ : g₂.NoFrag)
  {carry₀ signedOvf₀ : Fin 2} {a b : Nat}
  (h₁ : Grains.toNat g₁ = some a) (h₂ : Grains.toNat g₂ = some b)
:
  let result := Grains.add.go g₁ g₂ hf₁ hf₂ carry₀ signedOvf₀ false
  result.poisoned = false ∧
  ∃ s, Grains.toNat (Grains.ofBytes result.bytes) = some s ∧
    a + b + carry₀.val = s + 256 ^ n * result.carry.val
:= by
  induction n generalizing carry₀ signedOvf₀ a b with
  | zero =>
      simp [Grains.toNat] at h₁ h₂
      refine ⟨rfl, 0, ?_, ?_⟩
      · simp [Grains.toNat]
      · simp [Grains.add.go]
        omega
  | succ n ih =>
      obtain ⟨first, firstRest, headFirst, hFirst, rfl⟩ := Grains.toNat_split h₁
      obtain ⟨second, secondRest, headSecond, hSecond, rfl⟩ := Grains.toNat_split h₂
      by_cases hcarry : 256 ≤ first.toNat + second.toNat + carry₀.val
      all_goals
        obtain ⟨hpoisoned, sumRest, hSum, hEq⟩ :=
          ih (Grains.noFrag_tail hf₁) (Grains.noFrag_tail hf₂) hFirst hSecond
        simp [Grains.add.go, Grain.toByte_eq headFirst, Grain.toByte_eq headSecond, hcarry,
          Grains.ofBytes_cons, Grains.toNat_cons]
        refine ⟨hpoisoned, _, ⟨sumRest, hSum, rfl⟩, ?_⟩
        have := first.toNat_lt
        have := second.toNat_lt
        generalize (Grains.add.go _ _ _ _ _ _ _).carry = carryOut at hEq ⊢
        rw [Nat.pow_succ, Nat.mul_right_comm]
        omega

theorem Grains.add_unsigned
  {w : Width} {g₁ g₂ : Grains w.size}
  (hf₁ : g₁.NoFrag) (hf₂ : g₂.NoFrag)
  {a b : Nat}
  (h₁ : Grains.toNat g₁ = some a) (h₂ : Grains.toNat g₂ = some b)
:
  ∃ s o,
    Grains.toNat (Grains.add .unsigned g₁ g₂ (by decide) hf₁ hf₂).1 = some s ∧
    Grains.toNat (Grains.add .unsigned g₁ g₂ (by decide) hf₁ hf₂).2 = some o ∧
    a + b = s + 256 ^ w.size * o
:= by
  obtain ⟨hpoisoned, s, hs, heq⟩ :=
    Grains.add.go_sum hf₁ hf₂ (carry₀ := 0) (signedOvf₀ := 0) h₁ h₂
  refine ⟨s, (Grains.add.go g₁ g₂ hf₁ hf₂ 0 0 false).carry.val, ?_, ?_, ?_⟩
  · simp only [Grains.add]
    exact hs
  · simp only [Grains.add, hpoisoned]
    generalize (Grains.add.go g₁ g₂ hf₁ hf₂ 0 0 false).carry = c
    rw [Grains.toNat_zext]
    have hlt := c.isLt
    simp
    omega
  · simpa using heq

theorem Register.add_unsigned
  {t : Ty} {r₁ r₂ sum ovf : Register} {a b : Nat}
  (hTy₁ : r₁.ty = t) (hTy₂ : r₂.ty = t)
  (hu : t.f = .unsigned)
  (hWF₁ : r₁.WF) (hWF₂ : r₂.WF)
  (hv₁ : r₁.grains.toNat = some a) (hv₂ : r₂.grains.toNat = some b)
:
  Register.add t r₁ r₂ hTy₁ hTy₂ (hu ▸ (by decide)) hWF₁ hWF₂ = (sum, ovf) →
  ∃ s o, sum.Holds t s ∧ ovf.Holds t o ∧ a + b = s + 256 ^ t.w.size * o
:= by
  intro heq
  have hg₁ : Grains.toNat (hTy₁ ▸ r₁.grains) = some a := by subst hTy₁; exact hv₁
  have hg₂ : Grains.toNat (hTy₂ ▸ r₂.grains) = some b := by subst hTy₂; exact hv₂
  have hf₁ : (hTy₁ ▸ r₁.grains : Grains t.w.size).NoFrag := by
    subst hTy₁; exact hWF₁ (hu ▸ (by decide))
  have hf₂ : (hTy₂ ▸ r₂.grains : Grains t.w.size).NoFrag := by
    subst hTy₂; exact hWF₂ (hu ▸ (by decide))
  have htu : (⟨t.w, Facet.unsigned⟩ : Ty) = t := by rw [← hu]
  simp only [Register.add, hu] at heq
  injection heq with hsum hovf
  subst hsum
  subst hovf
  obtain ⟨s, o, hs', ho', heq⟩ := Grains.add_unsigned hf₁ hf₂ hg₁ hg₂
  exact ⟨s, o, ⟨htu, hs'⟩, ⟨htu, ho'⟩, heq⟩

theorem plan_add
  (e : Endian) {frame : Frame}
  (t : Ty) (i₁ i₂ i₃ i₄ : Slot frame)
  (hwf : (⟨.add, t, [i₁, i₂], [i₃, i₄]⟩ : Stmt.Raw frame).WF)
  (regs : Vector Register frame.vars.length) (hTypes : SameTypes frame.vars regs)
  (hTy₁ : regs[i₁].ty = t) (hTy₂ : regs[i₂].ty = t)
  (st : State) (oracle : Oracle)
:
  (plan e [⟨⟨.add, t, [i₁, i₂], [i₃, i₄]⟩, hwf⟩] regs hTypes).run st oracle
    = (.ok (Frame.scatter regs [i₃, i₄]
        #v[(Register.add t regs[i₁] regs[i₂] hTy₁ hTy₂
              hwf.valid_params (hTypes i₁).wf (hTypes i₂).wf).1,
           (Register.add t regs[i₁] regs[i₂] hTy₁ hTy₂
              hwf.valid_params (hTypes i₁).wf (hTypes i₂).wf).2]), st, oracle)
:= rfl

theorem Body.ahalts_add
  (e : Endian) {frame : Frame} (P : Frame.Assert frame)
  (t : Ty) (i₁ i₂ i₃ i₄ : Slot frame)
  (hwf : (⟨.add, t, [i₁, i₂], [i₃, i₄]⟩ : Stmt.Raw frame).WF)
:
  Body.AHalts e P [⟨⟨.add, t, [i₁, i₂], [i₃, i₄]⟩, hwf⟩]
:= by
  intro regs hTypes st oracle hP
  have hInps := hwf.same_inps
  simp [Instruction.signature, Signature.add] at hInps
  have hTy₁ : regs[i₁].ty = t := by rw [(hTypes i₁).same_ty]; simpa using hInps.1
  have hTy₂ : regs[i₂].ty = t := by rw [(hTypes i₂).same_ty]; simpa using hInps.2
  exact ⟨_, st, oracle, plan_add e t i₁ i₂ i₃ i₄ hwf regs hTypes hTy₁ hTy₂ st oracle⟩

theorem Body.triple_add_unsigned_wp
  (e : Endian) {frame : Frame} (Q : Frame.Assert frame)
  (t : Ty) (i₁ i₂ i₃ i₄ : Slot frame)
  (hu : t.f = .unsigned)
  (hwf : (⟨.add, t, [i₁, i₂], [i₃, i₄]⟩ : Stmt.Raw frame).WF)
:
  Body.Triple e
    (fun regs st => ∃ x y, regs[i₁].Holds t x ∧ regs[i₂].Holds t y ∧
      ∀ sum ovf s o, sum.Holds t s → ovf.Holds t o → x + y = s + 256 ^ t.w.size * o →
        Q (Frame.scatter regs [i₃, i₄] #v[sum, ovf]) st)
    [⟨⟨.add, t, [i₁, i₂], [i₃, i₄]⟩, hwf⟩]
    Q
:= by
  intro regs hTypes st oracle hP regs' st' oracle' hrun
  obtain ⟨x, y, hx, hy, hcont⟩ := hP
  rw [plan_add e t i₁ i₂ i₃ i₄ hwf regs hTypes hx.same_ty hy.same_ty st oracle] at hrun
  injection hrun with hok hRest
  injection hRest with hst' hOracle
  injection hok with hregs
  subst hregs
  subst hst'
  subst hOracle
  obtain ⟨s, o, hs, ho, hsum⟩ :=
    Register.add_unsigned hx.same_ty hy.same_ty hu
      (hTypes i₁).wf (hTypes i₂).wf hx.same_value hy.same_value rfl
  exact hcont _ _ s o hs ho hsum

theorem Body.triple_add_unsigned_inventory
  (e : Endian)
  {frame : Frame}
  {Q : Frame.Assert frame}
  {rest : Body frame}
  {inventory : Inventory frame}
  {stmt : Stmt frame}
  {t : Ty}
  {i₁ i₂ i₃ i₄ : Slot frame}
  {a b : Register}
  {a' b' : Nat}
  (hAdd : stmt.val = ⟨.add, t, [i₁, i₂], [i₃, i₄]⟩)
  (hu : t.f = .unsigned)
  (ha : inventory[i₁] = some a)
  (hb : inventory[i₂] = some b)
  (ha' : a.Holds t a')
  (hb' : b.Holds t b')
  (hRest : ∀ sum ovf sum' ovf', sum.Holds t sum' → ovf.Holds t ovf' →
    a' + b' = sum' + 256 ^ t.w.size * ovf' →
    let updated := Frame.scatter inventory [i₃, i₄] #v[some sum, some ovf]
    Body.Triple e (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e (fun regs _ => inventory.Describes regs) (stmt :: rest) Q
:= by
  obtain ⟨raw, hwf⟩ := stmt
  subst hAdd
  let R : Frame.Assert frame := fun regs' _ =>
    ∃ sum ovf sum' ovf', sum.Holds t sum' ∧ ovf.Holds t ovf' ∧
      a' + b' = sum' + 256 ^ t.w.size * ovf' ∧
      Inventory.Describes (Frame.scatter inventory [i₃, i₄] #v[some sum, some ovf]) regs'
  refine Body.triple_cons e _ R Q _ rest ?hPR ?hRQ
  case hPR =>
    refine Body.triple_conseq e _ _ _ _ _
      ?_ (Body.triple_add_unsigned_wp e R t i₁ i₂ i₃ i₄ hu hwf) (fun regs st h => h)
    intro regs st hDescribes
    have hEq₁ : regs[i₁] = a := hDescribes i₁ a ha
    have hEq₂ : regs[i₂] = b := hDescribes i₂ b hb
    refine ⟨a', b', ?_, ?_, ?_⟩
    · rw [hEq₁]; exact ha'
    · rw [hEq₂]; exact hb'
    · intro sum ovf sum' ovf' hSum hOvf hRel
      refine ⟨sum, ovf, sum', ovf', hSum, hOvf, hRel, ?_⟩
      simpa using Inventory.describes_scatter inventory regs [i₃, i₄] #v[sum, ovf] hDescribes
  case hRQ =>
    intro regs' hTypes' st' oracle' hR'
    obtain ⟨sum, ovf, sum', ovf', hSum, hOvf, hRel, hDescribesUpdated⟩ := hR'
    exact hRest sum ovf sum' ovf' hSum hOvf hRel regs' hTypes' st' oracle' hDescribesUpdated

theorem plan_copy
  (e : Endian) {frame : Frame}
  (t : Ty) (source target : Slot frame)
  (hwf : (⟨.copy, t, [source], [target]⟩ : Stmt.Raw frame).WF)
  (regs : Vector Register frame.vars.length) (hTypes : SameTypes frame.vars regs)
  (st : State) (oracle : Oracle)
:
  (plan e [⟨⟨.copy, t, [source], [target]⟩, hwf⟩] regs hTypes).run st oracle
    = (.ok (Frame.scatter regs [target] #v[regs[source]]), st, oracle)
:= rfl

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
  {stmt : Stmt frame}
  {t : Ty}
  {source target : Slot frame}
  (hCopy : stmt.val = ⟨.copy, t, [source], [target]⟩)
  (hRest :
    let updated := Frame.scatter inventory [target] #v[inventory[source]]
    Body.Triple e (fun regs _ => Inventory.Describes updated regs) rest Q)
:
  Body.Triple e (fun regs _ => inventory.Describes regs) (stmt :: rest) Q
:= by
  obtain ⟨raw, hwf⟩ := stmt
  subst hCopy
  refine Body.triple_cons e _
    (fun regs' _ => Inventory.Describes (Frame.scatter inventory [target] #v[inventory[source]]) regs')
    Q _ rest ?hPR hRest
  intro regs hTypes st oracle hDescribes regs' st' oracle' hrun
  rw [plan_copy e t source target hwf regs hTypes st oracle] at hrun
  injection hrun with hok _
  injection hok with hregs
  subst hregs
  exact Inventory.describes_copy inventory regs source target hDescribes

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
  let_expr Body.Triple _ frame _ body post := (← whnfCore goal)
    | throwError "step_next: the goal is not a body triple"
  let some leave := post.find? (·.isAppOf ``Fn.leave)
    | throwError "step_next: no function in the goal"
  let_expr List.cons _ stmt _ := (← whnf body)
    | throwError "step_next: no instructions left, use step_finalize"
  let some instr := (← whnf (mkApp2 (mkConst ``Stmt.instr) frame stmt)).constName?
    | throwError "step_next: cannot read the instruction"
  let names ← reduce (← mkAppM ``Fn.outputNames #[leave.getArg! 0, stmt])
  let some (_, entries) := names.listLit?
    | throwError "step_next: cannot read output names"
  return (instr, entries.toArray.map fun
    | .app (.app (.const ``Option.some _) _) (.lit (.strVal text)) => some text
    | _ => none)

open Lean Elab Tactic in
elab "step_next" : tactic => withMainContext do
  let (instr, cellNames) ← readNextStmt (← getMainTarget)
  match instr with
  | ``Instruction.add =>
    let (sum, sum', hSum) ← factIdents cellNames[0]! "sum"
    let (ovf, ovf', hOvf) ← factIdents cellNames[1]! "ovf"
    evalTactic (← `(tactic| (
      refine Body.triple_add_unsigned_inventory _ rfl rfl rfl rfl (by assumption) (by assumption) ?_
      intro $sum $ovf $sum' $ovf' $hSum $hOvf hRel
      simp [Width.size] at hRel
      compute_inventory)))
  | ``Instruction.copy =>
    evalTactic (← `(tactic| (
      refine Body.triple_copy_inventory _ rfl ?_
      compute_inventory)))
  | _ => throwError "step_next: no rule for {instr}"

end Monda
