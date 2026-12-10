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


/-- A byte of memory: a concrete value, poison (never written), or
fragment `i` of a pointer, CompCert-style. -/

inductive Grain
  | poison
  | val  (v : UInt8)
  | frag (p : Pointer) (i : Fin ADDR_SIZE)


/-- `n` grains, in a register or in memory. -/

@[ext] structure Grains (n : Nat) where
  data : Vector Grain n


def Grains.tail {n : Nat} (g : Grains (n+1)) : Grains n := ⟨g.data.tail⟩


def Grains.reverse {n : Nat} (g : Grains n) : Grains n := ⟨g.data.reverse⟩


def Grains.poison (n : Nat) : Grains n := ⟨Vector.replicate n .poison⟩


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
  ins    : Params → List Ty
  outs   : Params → List Ty

attribute [instance] Signature.guardDec

def Signature.add : Signature where
  Params := Ty
  guard  := fun t => t.f ≠ .raw
  ins    := fun t => [t, t]
  outs   := fun t => [t, t]


/-- A register value: a machine word, its `grains` least significant
first, regardless of `Endian` — `Endian` only governs the order
`load`/`store` use between memory and a register. -/

structure Register where
  ty     : Ty
  grains : Grains ty.w.size


/-- `n`'s `ADDR_SIZE` grains, least-significant first. -/

def Grains.ofNat (n : Nat) : Grains Width.sz.size :=
  ⟨Vector.ofFn (fun i => .val (UInt8.ofNat (n / 256 ^ i.val)))⟩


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


/-- All grains poison, regardless of width; a `ToGrains` payload for
`mkReg`. -/

structure Poison where


instance (w : Width) : ToGrains w Poison := ⟨fun _ => Grains.poison w.size⟩


/-- The register of width `w` and facet `f`, built from `v` via
`ToGrains` — a raw `Grains w.size`, a `Nat`/`Pointer` at `w = .sz`, or
`Poison.mk` for an all-poison register. -/

def mkReg (w : Width) (f : Facet) {α : Type} [ToGrains w α] (v : α) : Register :=
  ⟨⟨w, f⟩, ToGrains.toGrains v⟩


/-- Bytes to a number, least-significant byte first; `none` if any byte
is poison or a pointer fragment. -/

def Grains.toNat : {n : Nat} → Grains n → Option Nat
  | 0,     _ => some 0
  | _ + 1, v =>
    match v.data.head with
    | .poison  => none
    | .frag .. => none
    | .val b   => (Grains.toNat v.tail).map (fun r => b.toNat + 256 * r)


/-- `r` is of type `t` and denotes the number `n`. -/

def Register.Holds (r : Register) (t : Ty) (n : Nat) : Prop :=
  r.ty = t ∧ r.grains.toNat = some n


/-- Truthiness in `ite`: a set flag. Anything else is false. -/

def Register.truthy : Register → Bool
  | ⟨⟨.b1, _⟩, g⟩ =>
    match Grains.toNat g with
    | some n => n != 0
    | none   => false
  | _ => false


def Grains.cons {n : Nat} (x : Grain) (xs : Grains n) : Grains (n+1) :=
  ⟨⟨#[x] ++ xs.data.toArray, by simp; omega⟩⟩


def Grains.zext {n : Nat} (x : UInt8) : Grains n :=
  ⟨Vector.ofFn (fun i => if i.val = 0 then .val x else .val 0)⟩


def Grains.zero (n : Nat) : Grains n := ⟨Vector.replicate n (.val 0)⟩


def Grains.add
  {w : Width} (f : Facet) (g₁ g₂ : Grains w.size)
: Grains w.size × Grains w.size :=
  let (sumGrains, ovf, poisoned) :=
    match f with
    | .unsigned => unsignedGo g₁ g₂ 0
    | .signed   => signedGo g₁ g₂ 0
    | .raw      => (Grains.poison w.size, 0, true)
  let ovfGrains : Grains w.size :=
    if poisoned then Grains.poison w.size
    else Grains.zext (UInt8.ofNat ovf.val)
  (sumGrains, ovfGrains)
where
  unsignedGo : {n : Nat} → Grains n → Grains n → Fin 2 → Grains n × Fin 2 × Bool
    | 0,     _,  _,  carry => (⟨#v[]⟩, carry, false)
    | n+1,   g₁, g₂, carry =>
      match g₁.data.head, g₂.data.head with
      | .val a, .val b =>
        let total := a.toNat + b.toNat + carry.val
        let (byte, carry') : UInt8 × Fin 2 :=
          if total ≥ 256 then (UInt8.ofNat (total - 256), 1) else (UInt8.ofNat total, 0)
        let (rest, carryOut, poisoned) := unsignedGo g₁.tail g₂.tail carry'
        (Grains.cons (.val byte) rest, carryOut, poisoned)
      | _, _ => (Grains.poison (n+1), carry, true)
  signedGo : {n : Nat} → Grains n → Grains n → Fin 2 → Grains n × Fin 2 × Bool
    | 0,     _,  _,  carry => (⟨#v[]⟩, carry, false)
    | n+1,   g₁, g₂, carry =>
      match g₁.data.head, g₂.data.head with
      | .val a, .val b =>
        let total := a.toNat + b.toNat + carry.val
        let (byte, carry') : UInt8 × Fin 2 :=
          if total ≥ 256 then (UInt8.ofNat (total - 256), 1) else (UInt8.ofNat total, 0)
        match n with
        | 0 =>
          let signBit (x : UInt8) : Bool := 128 ≤ x.toNat
          let ovf : Fin 2 := if signBit a == signBit b && signBit a != signBit byte then 1 else 0
          (Grains.cons (.val byte) ⟨#v[]⟩, ovf, false)
        | _ + 1 =>
          let (rest, ovf, poisoned) := signedGo g₁.tail g₂.tail carry'
          (Grains.cons (.val byte) rest, ovf, poisoned)
      | _, _ => (Grains.poison (n+1), carry, true)


def Register.add
  {w : Width} {f : Facet} (r₁ r₂ : Register)
  (hw₁ : r₁.ty.w = w) (hw₂ : r₂.ty.w = w) (_ : r₁.ty.f = f) (_ : r₂.ty.f = f)
: Register × Register :=
  let g₁ : Grains w.size := hw₁ ▸ r₁.grains
  let g₂ : Grains w.size := hw₂ ▸ r₂.grains
  let (sumGrains, ovfGrains) := Grains.add f g₁ g₂
  (mkReg w f sumGrains, mkReg w f ovfGrains)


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


def State.alloc (st : State) (n : Nat) : State × BlockUid :=
  let b : BlockUid := ⟨st.qHeapAllocs⟩
  let newState : State :=
    { st.updateBlock b (some ⟨Array.replicate n .poison⟩) with qHeapAllocs := st.qHeapAllocs + 1 }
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

theorem State.alloc_WF (st : State) (n : Nat) : st.WF → (st.alloc n).1.WF := by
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

theorem State.alloc_fresh (st : State) (n : Nat) : st.WF → st.heap (st.alloc n).2 = none := by
  intro hwf
  have h2 : (st.alloc n).2 = (⟨st.qHeapAllocs⟩ : BlockUid) := by simp [State.alloc]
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
grains at `p` in `block`. Grains past the end default to `poison`,
unreachable once `inbound`/`aligned` hold. `little` reads memory in
register order, `big` reverses it. -/

def loadVal (e : Endian) (p : Pointer) (w : Width) (f : Facet) (block : HeapBlock) : Register :=
  let memGrains : Grains w.size :=
    ⟨Vector.ofFn (fun j : Fin w.size => block.grains.getD (p.offset + j.val) .poison)⟩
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


/-- Instructions of the machine. -/

inductive Instruction
  | load | store | alloc | add


def Instruction.signature : Instruction → Signature
  | .load => {
      Params := Ty
      guard  := fun _ => True
      ins    := fun _ => [.ptr]
      outs   := fun t => [t]
    }
  | .store => {
      Params := Ty
      guard  := fun _ => True
      ins    := fun t => [.ptr, t]
      outs   := fun _ => []
    }
  | .alloc => {
      Params := Unit
      guard  := fun _ => True
      ins    := fun _ => [⟨.sz, .unsigned⟩]
      outs   := fun _ => [.ptr]
    }
  | .add => Signature.add


/-- One step of the machine: an instruction takes `k` register values and
state and gives `m` result registers and new state. A relation, not a
function: `alloc` may return a pointer or null, both are valid runs. One
rule per instruction fixes its `k` and `m`, written next. `e` is the
machine's byte order; it does not change during a run. -/

inductive Tick (e : Endian) : {k m : Nat} →
  Instruction → Vector Register k → State → Vector Register m → State → Prop

  -- add (a, b) : (sum, overflow), state is not affected
  | add {st : State} {w : Width} {f : Facet} {r₁ r₂ sum overflow : Register}
      (hw₁ : r₁.ty.w = w) (hw₂ : r₂.ty.w = w) (hws : sum.ty.w = w) (hwo : overflow.ty.w = w)
      (hf₁ : r₁.ty.f = f) (hf₂ : r₂.ty.f = f) (hfs : sum.ty.f = f) (hfo : overflow.ty.f = f)
      (hr : f ≠ .raw) :
    Register.add r₁ r₂ hw₁ hw₂ hf₁ hf₂ = (sum, overflow) →
    Tick e .add #v[r₁, r₂] st #v[sum, overflow] st

  -- alloc (size) : pointer, a fresh block filled with poison; zeroing it
  -- out is a separate memset
  | allocOk {st : State} {n : BitVec ADDR_BITS} :
    Tick e .alloc
      #v[mkReg .sz .unsigned n.toNat] st
      #v[mkReg .sz .raw (⟨.heap (st.alloc n.toNat).2, 0⟩ : Pointer)] (st.alloc n.toNat).1

  -- alloc (size) : null, out of memory, size=0 never fails
  | allocNull {st : State} {n : BitVec ADDR_BITS} :
    n ≠ 0 →
    Tick e .alloc #v[mkReg .sz .unsigned n.toNat] st #v[mkReg .sz .raw Pointer.null] st

  -- load w f (ptr) : value, w.size grains starting at ptr, poison copied
  -- as is; state is not affected
  | load {st : State} {p : Pointer} {w : Width} {f : Facet} {block : HeapBlock} :
    st.blockAt p block →
    inbound (p + w.size) block →
    aligned p w →
    Tick e .load
      #v[mkReg .sz .raw p] st
      #v[loadVal e p w f block] st

  -- store (ptr, value) : (), w.size grains at ptr replaced, poison
  -- written as is
  | store {st : State} {p : Pointer} {w : Width} {f : Facet}
      {regGrains : Grains w.size} {block : HeapBlock} :
    st.blockAt p block →
    inbound (p + w.size) block →
    aligned p w →
    Tick e .store
      #v[mkReg .sz .raw p, mkReg w f regGrains] st
      #v[] (setBlockAt st p (storeVal e p w regGrains block))


theorem Tick.add_iff
  {e : Endian} {w : Width} {f : Facet} {r₁ r₂ : Register} {outs : Vector Register 2} {st st' : State}
  (hw₁ : r₁.ty.w = w) (hw₂ : r₂.ty.w = w) (hf₁ : r₁.ty.f = f) (hf₂ : r₂.ty.f = f) (hr : f ≠ .raw)
:
  Tick e .add #v[r₁, r₂] st outs st' ↔
    ∃ sum ovf, outs = #v[sum, ovf] ∧ Register.add r₁ r₂ hw₁ hw₂ hf₁ hf₂ = (sum, ovf) ∧ st' = st
:= by
  constructor
  · intro h
    cases h with
    | @add _ w' f' _ _ sum ov hw₁' hw₂' hws hwo hf₁' hf₂' hfs hfo hr' heq =>
      have hw : w' = w := hw₁'.symm.trans hw₁
      have hf : f' = f := hf₁'.symm.trans hf₁
      subst hw
      subst hf
      exact ⟨sum, ov, rfl, heq, rfl⟩
  · rintro ⟨sum, ovf, rfl, heq, rfl⟩
    have heq1 : sum = (Register.add r₁ r₂ hw₁ hw₂ hf₁ hf₂).1 := (congrArg Prod.fst heq).symm
    have heq2 : ovf = (Register.add r₁ r₂ hw₁ hw₂ hf₁ hf₂).2 := (congrArg Prod.snd heq).symm
    have hws : sum.ty.w = w := heq1 ▸ rfl
    have hwo : ovf.ty.w = w := heq2 ▸ rfl
    have hfs : sum.ty.f = f := heq1 ▸ rfl
    have hfo : ovf.ty.f = f := heq2 ▸ rfl
    exact Tick.add hw₁ hw₂ hws hwo hf₁ hf₂ hfs hfo hr heq


structure Frame where
  args : List Ty
  rets : List Ty
  auxs : List Ty


def Frame.vars (frame : Frame) : List Ty := frame.args ++ frame.rets ++ frame.auxs


structure Stmt.Raw (frame : Frame) where
  instr  : Instruction
  params : instr.signature.Params
  ins    : List (Fin frame.vars.length)
  outs   : List (Fin frame.vars.length)


structure Stmt.Raw.WF {frame : Frame} (s : Stmt.Raw frame) : Prop where
  valid_params : s.instr.signature.guard s.params
  same_inps    : s.ins.map frame.vars.get = s.instr.signature.ins s.params
  same_outs    : s.outs.map frame.vars.get = s.instr.signature.outs s.params


instance {frame : Frame} (s : Stmt.Raw frame) : Decidable s.WF :=
  decidable_of_iff
    (s.instr.signature.guard s.params ∧
      s.ins.map frame.vars.get = s.instr.signature.ins s.params ∧
      s.outs.map frame.vars.get = s.instr.signature.outs s.params)
    ⟨fun ⟨g, i, o⟩ => ⟨g, i, o⟩, fun ⟨g, i, o⟩ => ⟨g, i, o⟩⟩


def Stmt (frame : Frame) := { s : Stmt.Raw frame // s.WF }

abbrev Stmt.instr {frame : Frame} (s : Stmt frame) : Instruction := s.val.instr
abbrev Stmt.params {frame : Frame} (s : Stmt frame) : s.instr.signature.Params := s.val.params
abbrev Stmt.ins {frame : Frame} (s : Stmt frame) : List (Fin frame.vars.length) := s.val.ins
abbrev Stmt.outs {frame : Frame} (s : Stmt frame) : List (Fin frame.vars.length) := s.val.outs


def Frame.gather {frame : Frame} (regs : Vector Register frame.vars.length)
  (ix : List (Fin frame.vars.length)) : Vector Register ix.length :=
  Vector.ofFn fun i => regs[ix[i]]

def Frame.scatter {frame : Frame} (regs : Vector Register frame.vars.length)
  (ix : List (Fin frame.vars.length)) (vals : Vector Register ix.length)
: Vector Register frame.vars.length :=
  match ix, vals with
  | [], _ => regs
  | k :: ix, vals => Frame.scatter (regs.set k.val vals[0] k.isLt) ix vals.tail

@[simp] theorem Frame.scatter_get_of_not_mem {frame : Frame}
  (regs : Vector Register frame.vars.length) (ix : List (Fin frame.vars.length))
  (vals : Vector Register ix.length) (j : Fin frame.vars.length) (hj : j ∉ ix)
:
  (Frame.scatter regs ix vals)[j] = regs[j]
:= by
  induction ix generalizing regs with
  | nil => rfl
  | cons k ix ih =>
    have hj' : j ∉ ix := fun h => hj (List.mem_cons_of_mem k h)
    have hjk : j ≠ k := fun h => hj (h ▸ List.mem_cons_self)
    unfold Frame.scatter
    rw [ih (regs.set k.val vals[0] k.isLt) vals.tail hj']
    exact Vector.getElem_set_ne k.isLt j.isLt (Fin.val_ne_of_ne hjk.symm)

@[simp] theorem Frame.scatter_get_of_mem {frame : Frame}
  (regs : Vector Register frame.vars.length) (ix : List (Fin frame.vars.length))
  (vals : Vector Register ix.length) (j : Fin frame.vars.length)
  (hnd : ix.Nodup) (hj : j ∈ ix)
:
  (Frame.scatter regs ix vals)[j] = vals[ix.idxOf j]'(List.idxOf_lt_length_of_mem hj)
:= by
  induction ix generalizing regs with
  | nil => simp at hj
  | cons k ix ih =>
    have hnd' : ix.Nodup := hnd.of_cons
    have hkix : k ∉ ix := (List.nodup_cons.mp hnd).1
    unfold Frame.scatter
    by_cases heq : j = k
    · subst heq
      rw [Frame.scatter_get_of_not_mem (regs.set j.val vals[0] j.isLt) ix vals.tail j hkix]
      simp [List.idxOf_cons_self]
    · have hj' : j ∈ ix := (List.mem_cons.mp hj).resolve_left heq
      rw [ih (regs.set k.val vals[0] k.isLt) vals.tail hnd' hj']
      have hbeq : (k == j) = false := beq_eq_false_iff_ne.mpr (Ne.symm heq)
      simp [List.idxOf_cons, hbeq, Nat.add_comm]

inductive Frame.Run (e : Endian) {frame : Frame} :
  List (Stmt frame) → Vector Register frame.vars.length → State →
  Vector Register frame.vars.length → State → Prop

  | nil {regs : Vector Register frame.vars.length} {st : State} :
    Frame.Run e [] regs st regs st

  | cons {s : Stmt frame} {body : List (Stmt frame)}
      {regs regs' : Vector Register frame.vars.length} {st st₁ st' : State}
      {outs : Vector Register s.outs.length} :
    Tick e s.instr (Frame.gather regs s.ins) st outs st₁ →
    Frame.Run e body (Frame.scatter regs s.outs outs) st₁ regs' st' →
    Frame.Run e (s :: body) regs st regs' st'


abbrev Frame.Assert (frame : Frame) : Type := Vector Register frame.vars.length → State → Prop

def Frame.Triple
  (e : Endian) {frame : Frame}
  (P : Frame.Assert frame) (body : List (Stmt frame)) (Q : Frame.Assert frame)
: Prop :=
  ∀ regs st, P regs st →
    (∀ regs' st', Frame.Run e body regs st regs' st' → Q regs' st')


def Frame.AHalts
  (e : Endian) {frame : Frame}
  (P : Frame.Assert frame) (body : List (Stmt frame))
: Prop :=
  ∀ regs st, P regs st →
    ∃ regs' st', Frame.Run e body regs st regs' st'


theorem Frame.ahalts_nil
  (e : Endian) {frame : Frame} (P : Frame.Assert frame)
:
  Frame.AHalts e P []
:= by
  intro regs st hP
  exact ⟨regs, st, Frame.Run.nil⟩


theorem Frame.ahalts_cons
  (e : Endian) {frame : Frame} (P R : Frame.Assert frame)
  (s : Stmt frame) (body : List (Stmt frame))
:
  Frame.AHalts e P [s] →
  Frame.Triple e P [s] R →
  Frame.AHalts e R body →
  Frame.AHalts e P (s :: body)
:= by
  intro hAHaltsS hTripleS hAHaltsBody regs st hP
  obtain ⟨regs₁, st₁, hrunS⟩ := hAHaltsS regs st hP
  cases hrunS with
  | cons htick hrunNil =>
    cases hrunNil
    have hR := hTripleS regs st hP _ _ (Frame.Run.cons htick Frame.Run.nil)
    obtain ⟨regs', st', hrunBody⟩ := hAHaltsBody _ _ hR
    exact ⟨regs', st', Frame.Run.cons htick hrunBody⟩


theorem Frame.ahalts_conseq
  (e : Endian) {frame : Frame} (P P' : Frame.Assert frame)
  (body : List (Stmt frame))
:
  (∀ regs st, P regs st → P' regs st) →
  Frame.AHalts e P' body →
  Frame.AHalts e P body
:= by
  intro hPP' hAHalts regs st hP
  exact hAHalts regs st (hPP' regs st hP)


theorem Frame.triple_nil
  (e : Endian) {frame : Frame} (P Q : Frame.Assert frame)
:
  (∀ regs st, P regs st → Q regs st) →
  Frame.Triple e P [] Q
:= by
  intro hPQ regs st hP
  intro regs' st' hrun
  cases hrun
  exact hPQ regs st hP

theorem Frame.triple_cons
  (e : Endian) {frame : Frame} (P R Q : Frame.Assert frame)
  (s : Stmt frame) (body : List (Stmt frame))
:
  Frame.Triple e P [s] R →
  Frame.Triple e R body Q →
  Frame.Triple e P (s :: body) Q
:= by
  intro hTripleS hTripleBody regs st hP
  intro regs' st' hrun
  cases hrun with
  | cons htick hrunBody =>
    have hR' := hTripleS regs st hP _ _ (Frame.Run.cons htick Frame.Run.nil)
    exact hTripleBody _ _ hR' regs' st' hrunBody

theorem Frame.triple_conseq
  (e : Endian) {frame : Frame} (P P' Q Q' : Frame.Assert frame)
  (body : List (Stmt frame))
:
  (∀ regs st, P regs st → P' regs st) →
  Frame.Triple e P' body Q' →
  (∀ regs st, Q' regs st → Q regs st) →
  Frame.Triple e P body Q
:= by
  intro hPP' hTriple hQ'Q regs st hP
  intro regs' st' hrun
  exact hQ'Q regs' st' (hTriple regs st (hPP' regs st hP) regs' st' hrun)

structure Fn.Raw where
  frame : Frame
  body  : List (Stmt frame)


def Fn.Raw.WF (f : Fn.Raw) : Prop := ∀ s ∈ f.body, s.val.WF


instance (f : Fn.Raw) : Decidable f.WF :=
  inferInstanceAs (Decidable (∀ s ∈ f.body, s.val.WF))


def Fn := { f : Fn.Raw // f.WF }


abbrev Fn.frame (f : Fn) : Frame := f.val.frame
abbrev Fn.body (f : Fn) : List (Stmt f.frame) := f.val.body


/-- Execution of a function body: `args` and `st` in, `rets` and `st'`
out. A relation, like `Tick`. -/

def Fn.Exec (e : Endian) (f : Fn)
  (args : Vector Register f.frame.args.length) (st : State)
  (rets : Vector Register f.frame.rets.length) (st' : State) : Prop :=
  ∃ regs',
    Frame.Run e f.body (Vector.ofFn enter) st regs' st' ∧
    rets = Vector.ofFn (leave regs')
where
  enter (i : Fin f.frame.vars.length) : Register :=
    if h : i.val < f.frame.args.length
      then args[i.val]
      else mkReg f.frame.vars[i].w f.frame.vars[i].f Poison.mk
  leave (regs' : Vector Register f.frame.vars.length) (i : Fin f.frame.rets.length) : Register :=
    regs'[f.frame.args.length + i.val]'(by have := i.isLt; simp [Frame.vars]; omega)


abbrev Fn.Pre (f : Fn) : Type :=
  Vector Register f.frame.args.length → State → Prop

def Fn.Triple
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
  (Q : Vector Register f.frame.rets.length → State → Prop)
: Prop :=
  ∀ args st, P args st →
    (∀ rets st', f.Exec e args st rets st' → Q rets st')

def Fn.AHalts
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
: Prop :=
  ∀ args st, P args st →
    ∃ rets st', f.Exec e args st rets st'

theorem Fn.ahalts_of_body
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
:
  Frame.AHalts e
    (fun regs st => ∃ args, regs = Vector.ofFn (Fn.Exec.enter f args) ∧ P args st)
    f.body →
  Fn.AHalts e f P
:= by
  intro hFrameAHalts args st hP
  obtain ⟨regs', st', hrun⟩ := hFrameAHalts (Vector.ofFn (Fn.Exec.enter f args)) st ⟨args, rfl, hP⟩
  exact ⟨Vector.ofFn (Fn.Exec.leave f regs'), st', regs', hrun, rfl⟩

theorem Fn.triple_of_body
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
  (Q : Vector Register f.frame.rets.length → State → Prop)
:
  Frame.Triple e
    (fun regs st => ∃ args, regs = Vector.ofFn (Fn.Exec.enter f args) ∧ P args st)
    f.body
    (fun regs st => Q (Vector.ofFn (Fn.Exec.leave f regs)) st) →
  Fn.Triple e f P Q
:= by
  intro hFrameTriple args st hP
  intro rets st' hfexec
  obtain ⟨regs', hrun, rfl⟩ := hfexec
  exact hFrameTriple (Vector.ofFn (Fn.Exec.enter f args)) st ⟨args, rfl, hP⟩ regs' st' hrun


theorem Fn.total_of_triple_ahalts
  (e : Endian) (f : Fn)
  (P : Vector Register f.frame.args.length → State → Prop)
  (Q : Vector Register f.frame.rets.length → State → Prop)
  (hTriple : Fn.Triple e f P Q)
  (hAHalts : Fn.AHalts e f P)
:
  ∀ args st, P args st → ∃ rets st', f.Exec e args st rets st' ∧ Q rets st'
:= by
  intro args st hP
  obtain ⟨rets, st', hexec⟩ := hAHalts args st hP
  exact ⟨rets, st', hexec, hTriple args st hP rets st' hexec⟩


syntax "#inst " sepBy("%" num, ", ") " := " ident term:max ("%" num)* : term

macro_rules
  | `(#inst $[ % $outs],* := $i:ident $p $[ % $ins]*) => do
    let instr := Lean.mkIdentFrom i (`Instruction ++ i.getId)
    `(⟨⟨$instr, $p, [$[⟨$ins, by decide⟩],*], [$[⟨$outs, by decide⟩],*]⟩, by decide⟩)


theorem Grains.toNat_cons
  {n : Nat} (b : UInt8) (xs : Grains n)
: Grains.toNat (Grains.cons (.val b) xs) = (Grains.toNat xs).map (fun r => b.toNat + 256 * r) := by
  have hh : (Grains.cons (.val b) xs).data.head = .val b := by simp [Grains.cons, Vector.head]
  have ht : (Grains.cons (.val b) xs).tail = xs := by
    ext i hi
    simp [Grains.tail, Grains.cons]
  rw [Grains.toNat, hh, ht]

theorem Grains.toNat_zero (n : Nat) : Grains.toNat (Grains.zero n) = some 0 := by
  induction n with
  | zero => rfl
  | succ n ih =>
    have he : Grains.zero (n+1) = Grains.cons (Grain.val 0) (Grains.zero n) := by
      simp only [Grains.zero, Grains.cons, Grains.mk.injEq]
      ext i hi
      simp [Array.getElem_append, Array.getElem_replicate]
    rw [he, Grains.toNat_cons, ih]
    rfl

theorem Grains.toNat_zext
  (w : Width) (x : UInt8)
: Grains.toNat (Grains.zext (n := w.size) x)
  = some x.toNat := by
  obtain ⟨k, hk⟩ := w.size_succ
  generalize hn : w.size = n at hk ⊢
  subst hk
  clear hn
  have he : Grains.zext (n := k+1) x
      = Grains.cons (Grain.val x) (Grains.zero k) := by
    simp only [Grains.zext, Grains.cons, Grains.zero, Grains.mk.injEq]
    ext i hi
    simp [Array.getElem_append, Array.getElem_replicate]
  rw [he, Grains.toNat_cons, Grains.toNat_zero]
  rfl

theorem Grains.add.unsignedGo_sum
  {n : Nat} {g₁ g₂ : Grains n} {c : Fin 2} {a b s : Nat}
  (h₁ : Grains.toNat g₁ = some a) (h₂ : Grains.toNat g₂ = some b)
  (hs : Grains.toNat (Grains.add.unsignedGo g₁ g₂ c).1 = some s)
: a + b + c.val = s + 256 ^ n * (Grains.add.unsignedGo g₁ g₂ c).2.1.val := by
  induction n generalizing c a b s with
  | zero =>
      simp [Grains.toNat, Grains.add.unsignedGo] at h₁ h₂ hs ⊢
      omega
  | succ n ih =>
      cases hx : g₁.data.head <;> simp [Grains.toNat, hx] at h₁
      rename_i x
      obtain ⟨a₁, ha₁, rfl⟩ := h₁
      cases hy : g₂.data.head <;> simp [Grains.toNat, hy] at h₂
      rename_i y
      obtain ⟨b₁, hb₁, rfl⟩ := h₂
      by_cases hc : 256 ≤ x.toNat + y.toNat + c.val
      all_goals
        simp [Grains.add.unsignedGo, hx, hy, hc] at hs ⊢
        simp [Grains.toNat_cons] at hs
        obtain ⟨s₁, hs₁, rfl⟩ := hs
        have hih := ih ha₁ hb₁ hs₁
        have := x.toNat_lt
        have := y.toNat_lt
        generalize (Grains.add.unsignedGo _ _ _).2.fst = k at hih ⊢
        rw [Nat.pow_succ, Nat.mul_right_comm]
        omega

theorem Grains.add_unsigned
  {w : Width} {g₁ g₂ : Grains w.size} {a b s o : Nat}
  (h₁ : Grains.toNat g₁ = some a) (h₂ : Grains.toNat g₂ = some b)
  (hs : Grains.toNat (Grains.add .unsigned g₁ g₂).1 = some s)
  (ho : Grains.toNat (Grains.add .unsigned g₁ g₂).2 = some o)
: a + b = s + 256 ^ w.size * o := by
  simp only [Grains.add] at hs ho
  split at ho
  . obtain ⟨k, hk⟩ := w.size_succ
    rw [hk] at ho
    simp [Grains.toNat, Grains.poison, Vector.head] at ho
  . have hsum := Grains.add.unsignedGo_sum h₁ h₂ hs
    generalize (Grains.add.unsignedGo g₁ g₂ 0).2.fst = c at hsum ho
    rw [Grains.toNat_zext] at ho
    simp at ho
    subst ho
    have hlt := c.isLt
    have hmod : (c:Nat) % 256 = c.val := by omega
    rw [hmod]
    omega

theorem Grains.add.unsignedGo_some
  {n : Nat} {g₁ g₂ : Grains n} {c : Fin 2} {a b : Nat}
  (h₁ : Grains.toNat g₁ = some a) (h₂ : Grains.toNat g₂ = some b)
: (∃ s, Grains.toNat (Grains.add.unsignedGo g₁ g₂ c).1 = some s) ∧
  (Grains.add.unsignedGo g₁ g₂ c).2.2 = false := by
  induction n generalizing c a b with
  | zero => simp [Grains.add.unsignedGo, Grains.toNat]
  | succ n ih =>
    cases hx : g₁.data.head <;> simp [Grains.toNat, hx] at h₁
    rename_i x
    obtain ⟨a₁, ha₁, rfl⟩ := h₁
    cases hy : g₂.data.head <;> simp [Grains.toNat, hy] at h₂
    rename_i y
    obtain ⟨b₁, hb₁, rfl⟩ := h₂
    by_cases hc : 256 ≤ x.toNat + y.toNat + c.val
    all_goals
      simp [Grains.add.unsignedGo, hx, hy, hc, Grains.toNat_cons]
      obtain ⟨⟨s₁, hs₁⟩, hp⟩ := ih ha₁ hb₁
      exact ⟨⟨_, s₁, hs₁, rfl⟩, hp⟩

theorem Grains.add_unsigned_some
  {w : Width} {g₁ g₂ : Grains w.size} {a b : Nat}
  (h₁ : Grains.toNat g₁ = some a) (h₂ : Grains.toNat g₂ = some b)
: ∃ s o,
    Grains.toNat (Grains.add .unsigned g₁ g₂).1 = some s ∧
    Grains.toNat (Grains.add .unsigned g₁ g₂).2 = some o
:= by
  obtain ⟨⟨s, hs⟩, hp⟩ := Grains.add.unsignedGo_some (c := 0) h₁ h₂
  refine ⟨s, (Grains.add.unsignedGo g₁ g₂ 0).2.1.val, ?_, ?_⟩
  . simp only [Grains.add]
    exact hs
  . simp [Grains.add, hp]
    generalize (Grains.add.unsignedGo g₁ g₂ 0).2.fst = c
    rw [Grains.toNat_zext]
    have hlt := c.isLt
    simp
    omega

theorem Grains.toNat_cast
  {w₁ w₂ : Width} (h : w₁ = w₂) (g : Grains w₁.size) {k : Nat}
: Grains.toNat g = some k → Grains.toNat (h ▸ g) = some k := by
  subst h
  exact id

theorem Register.add_unsigned
  {t : Ty} {r₁ r₂ sum ovf : Register} {a b : Nat}
  (hw₁ : r₁.ty.w = t.w) (hw₂ : r₂.ty.w = t.w)
  (hf₁ : r₁.ty.f = t.f) (hf₂ : r₂.ty.f = t.f)
  (hu : t.f = .unsigned)
  (hv1 : r₁.grains.toNat = some a) (hv2 : r₂.grains.toNat = some b)
:
  Register.add r₁ r₂ hw₁ hw₂ hf₁ hf₂ = (sum, ovf) →
  ∃ s o, sum.Holds t s ∧ ovf.Holds t o ∧ a + b = s + 256 ^ t.w.size * o
:= by
  intro heq
  have hg1 := Grains.toNat_cast hw₁ r₁.grains hv1
  have hg2 := Grains.toNat_cast hw₂ r₂.grains hv2
  have htu : (⟨t.w, Facet.unsigned⟩ : Ty) = t := by rw [← hu]
  simp only [Register.add, hu] at heq
  injection heq with hsum hovf
  subst hsum
  subst hovf
  obtain ⟨s, o, hs', ho'⟩ := Grains.add_unsigned_some hg1 hg2
  exact ⟨s, o, ⟨htu, hs'⟩, ⟨htu, ho'⟩, Grains.add_unsigned hg1 hg2 hs' ho'⟩

theorem Tick.add_unsigned
  {e : Endian} {t : Ty} {r₁ r₂ : Register} {x y : Nat} {outs : Vector Register 2} {st st' : State}
  (hu : t.f = .unsigned) (h₁ : r₁.Holds t x) (h₂ : r₂.Holds t y)
:
  Tick e .add #v[r₁, r₂] st outs st' →
    ∃ sum ovf s o,
      outs = #v[sum, ovf] ∧ sum.Holds t s ∧ ovf.Holds t o ∧
      x + y = s + 256 ^ t.w.size * o ∧ st' = st
:= by
  intro htick
  have hw₁ : r₁.ty.w = t.w := by rw [h₁.1]
  have hw₂ : r₂.ty.w = t.w := by rw [h₂.1]
  have hf₁ : r₁.ty.f = t.f := by rw [h₁.1]
  have hf₂ : r₂.ty.f = t.f := by rw [h₂.1]
  have hr : t.f ≠ .raw := by rw [hu]; decide
  obtain ⟨sum, ovf, rfl, heq, rfl⟩ := (Tick.add_iff hw₁ hw₂ hf₁ hf₂ hr).mp htick
  obtain ⟨s, o, hs, ho, hsum⟩ :=
    Register.add_unsigned hw₁ hw₂ hf₁ hf₂ hu h₁.2 h₂.2 heq
  exact ⟨sum, ovf, s, o, rfl, hs, ho, hsum, rfl⟩

theorem Tick.add_unsigned_exists
  {e : Endian} {t : Ty} {r₁ r₂ : Register} {x y : Nat} {st : State}
  (hu : t.f = .unsigned) (h₁ : r₁.Holds t x) (h₂ : r₂.Holds t y)
:
  ∃ sum ovf s o,
    Tick e .add #v[r₁, r₂] st #v[sum, ovf] st ∧
    sum.Holds t s ∧ ovf.Holds t o ∧
    x + y = s + 256 ^ t.w.size * o
:= by
  have hw₁ : r₁.ty.w = t.w := by rw [h₁.1]
  have hw₂ : r₂.ty.w = t.w := by rw [h₂.1]
  have hf₁ : r₁.ty.f = t.f := by rw [h₁.1]
  have hf₂ : r₂.ty.f = t.f := by rw [h₂.1]
  have hr : t.f ≠ .raw := by rw [hu]; decide
  obtain ⟨sum, ovf, heq⟩ :
      ∃ sum ovf, Register.add r₁ r₂ hw₁ hw₂ hf₁ hf₂ = (sum, ovf) := ⟨_, _, rfl⟩
  have htick : Tick e .add #v[r₁, r₂] st #v[sum, ovf] st :=
    (Tick.add_iff hw₁ hw₂ hf₁ hf₂ hr).mpr ⟨sum, ovf, rfl, heq, rfl⟩
  obtain ⟨s, o, hs, ho, hsum⟩ :=
    Register.add_unsigned hw₁ hw₂ hf₁ hf₂ hu h₁.2 h₂.2 heq
  exact ⟨sum, ovf, s, o, htick, hs, ho, hsum⟩

theorem Frame.run_singleton_inv
  (e : Endian) {frame : Frame} (s : Stmt frame)
  (regs regs' : Vector Register frame.vars.length) (st st' : State)
:
  Frame.Run e [s] regs st regs' st' →
  ∃ outs : Vector Register s.outs.length,
    Tick e s.instr (Frame.gather regs s.ins) st outs st' ∧
    regs' = Frame.scatter regs s.outs outs
:= by
  intro h
  cases h with
  | cons htick hrun =>
    cases hrun
    exact ⟨_, htick, rfl⟩

theorem Frame.run_singleton_intro
  (e : Endian) {frame : Frame} (s : Stmt frame)
  (regs : Vector Register frame.vars.length) (st st' : State)
  (outs : Vector Register s.outs.length)
:
  Tick e s.instr (Frame.gather regs s.ins) st outs st' →
  Frame.Run e [s] regs st (Frame.scatter regs s.outs outs) st'
:= by
  intro htick
  exact Frame.Run.cons htick Frame.Run.nil

theorem Frame.run_singleton
  (e : Endian) {frame : Frame} (s : Stmt frame)
  (regs regs' : Vector Register frame.vars.length) (st st' : State)
:
  Frame.Run e [s] regs st regs' st' ↔
  ∃ outs : Vector Register s.outs.length,
    Tick e s.instr (Frame.gather regs s.ins) st outs st' ∧
    regs' = Frame.scatter regs s.outs outs
:= by
  constructor
  . apply Frame.run_singleton_inv
  . rintro ⟨outs, h, rfl⟩
    apply Frame.run_singleton_intro
    exact h

theorem Frame.run_cons_inv
  (e : Endian) {frame : Frame} (s : Stmt frame) (body : List (Stmt frame))
  (regs regs' : Vector Register frame.vars.length) (st st' : State)
:
  Frame.Run e (s :: body) regs st regs' st' →
  ∃ (outs : Vector Register s.outs.length) (st₁ : State),
    Tick e s.instr (Frame.gather regs s.ins) st outs st₁ ∧
    Frame.Run e body (Frame.scatter regs s.outs outs) st₁ regs' st'
:= by
  intro h
  cases h with
  | cons htick hrun =>
    exact ⟨_, _, htick, hrun⟩

theorem Frame.run_cons_intro
  (e : Endian) {frame : Frame} (s : Stmt frame) (body : List (Stmt frame))
  (regs regs' : Vector Register frame.vars.length) (st st₁ st' : State)
  (outs : Vector Register s.outs.length)
:
  Tick e s.instr (Frame.gather regs s.ins) st outs st₁ →
  Frame.Run e body (Frame.scatter regs s.outs outs) st₁ regs' st' →
  Frame.Run e (s :: body) regs st regs' st'
:= by
  intro htick hrun
  exact Frame.Run.cons htick hrun

theorem Frame.run_cons
  (e : Endian) {frame : Frame} (s : Stmt frame) (body : List (Stmt frame))
  (regs regs' : Vector Register frame.vars.length) (st st' : State)
:
  Frame.Run e (s :: body) regs st regs' st' ↔
  ∃ (outs : Vector Register s.outs.length) (st₁ : State),
    Tick e s.instr (Frame.gather regs s.ins) st outs st₁ ∧
    Frame.Run e body (Frame.scatter regs s.outs outs) st₁ regs' st'
:= by
  constructor
  . apply Frame.run_cons_inv
  . rintro ⟨outs, st₁, htick, hrun⟩
    apply Frame.run_cons_intro
    . exact htick
    . exact hrun

theorem Frame.ahalts_add_unsigned
  (e : Endian) {frame : Frame} (P : Frame.Assert frame)
  (t : Ty) (i j k l : Fin frame.vars.length)
  (hu : t.f = .unsigned)
  (hwf : (⟨.add, t, [i, j], [k, l]⟩ : Stmt.Raw frame).WF)
  (hpre : ∀ regs st, P regs st → ∃ x y, regs[i].Holds t x ∧ regs[j].Holds t y)
:
  Frame.AHalts e P [⟨⟨.add, t, [i, j], [k, l]⟩, hwf⟩]
:= by
  intro regs st hP
  obtain ⟨x, y, hx, hy⟩ := hpre regs st hP
  obtain ⟨sum, ovf, s, o, htick, hs, ho, hsum⟩ := Tick.add_unsigned_exists hu hx hy
  exact ⟨_, _, Frame.Run.cons htick Frame.Run.nil⟩

theorem Frame.triple_add_unsigned_wp
  (e : Endian) {frame : Frame} (Q : Frame.Assert frame)
  (t : Ty) (i j k l : Fin frame.vars.length)
  (hu : t.f = .unsigned)
  (hwf : (⟨.add, t, [i, j], [k, l]⟩ : Stmt.Raw frame).WF)
:
  Frame.Triple e
    (fun regs st => ∃ x y, regs[i].Holds t x ∧ regs[j].Holds t y ∧
      ∀ sum ovf s o, sum.Holds t s → ovf.Holds t o → x + y = s + 256 ^ t.w.size * o →
        Q (Frame.scatter regs [k, l] #v[sum, ovf]) st)
    [⟨⟨.add, t, [i, j], [k, l]⟩, hwf⟩]
    Q
:= by
  intro regs st hP
  obtain ⟨x, y, hx, hy, hcont⟩ := hP
  intro regs' st' hrun
  obtain ⟨outs, htick', rfl⟩ := Frame.run_singleton_inv e _ regs regs' st st' hrun
  obtain ⟨sum', ovf', s', o', rfl, hs', ho', hsum', rfl⟩ := Tick.add_unsigned hu hx hy htick'
  exact hcont sum' ovf' s' o' hs' ho' hsum'

theorem Frame.triple_add_unsigned_sp
  (e : Endian) {frame : Frame} (P : Frame.Assert frame)
  (t : Ty) (i j k l : Fin frame.vars.length) (x y : Nat)
  (hu : t.f = .unsigned)
  (hwf : (⟨.add, t, [i, j], [k, l]⟩ : Stmt.Raw frame).WF)
  (hpre : ∀ regs st, P regs st → regs[i].Holds t x ∧ regs[j].Holds t y)
:
  Frame.Triple e P [⟨⟨.add, t, [i, j], [k, l]⟩, hwf⟩]
    (fun regs' st => ∃ regs sum ovf s o,
      P regs st ∧ regs' = Frame.scatter regs [k, l] #v[sum, ovf] ∧
      sum.Holds t s ∧ ovf.Holds t o ∧ x + y = s + 256 ^ t.w.size * o)
:= by
  refine Frame.triple_conseq e P _ _ _ [⟨⟨.add, t, [i, j], [k, l]⟩, hwf⟩]
    ?_ (Frame.triple_add_unsigned_wp e _ t i j k l hu hwf) (fun regs st h => h)
  intro regs st hP
  obtain ⟨hx, hy⟩ := hpre regs st hP
  exact ⟨x, y, hx, hy, fun sum ovf s o hs ho hsum => ⟨regs, sum, ovf, s, o, hP, rfl, hs, ho, hsum⟩⟩

end Monda
