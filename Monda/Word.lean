/-!
# Word

Machine numbers of `n` bytes, operations on them and theorems. Knows
nothing about pointers.
-/

namespace Monda

abbrev CByte := UInt8

abbrev Taint (n : Nat) := Vector Bool n

def Taint.isClean {n : Nat} (t : Taint n) : Bool :=
  decide (∀ i : Fin n, t[i] = false)

def Taint.ripple {n : Nat} (t₁ t₂ : Taint n) : Taint n :=
  Vector.ofFn fun i =>
    decide (∃ j : Fin n, j ≤ i ∧ (t₁[j] ∨ t₂[j]))

theorem Taint.ripple_clean
  {n : Nat} (t₁ t₂ : Taint n) (i : Fin n)
:
  (Taint.ripple t₁ t₂)[i] = false ↔
    ∀ j : Fin n, j ≤ i → t₁[j] = false ∧ t₂[j] = false
:= by
  simp [Taint.ripple]

theorem Taint.ripple_isClean
  {n : Nat} (t₁ t₂ : Taint n)
:
  (Taint.ripple t₁ t₂).isClean ↔ t₁.isClean ∧ t₂.isClean
:= by
  simp only [Taint.isClean, Taint.ripple_clean, decide_eq_true_eq]
  constructor
  · intro hRipple
    exact ⟨fun i => (hRipple i i (Nat.le_refl _)).1,
           fun i => (hRipple i i (Nat.le_refl _)).2⟩
  · intro ⟨hClean₁, hClean₂⟩ i j _
    exact ⟨hClean₁ j, hClean₂ j⟩

theorem Taint.ripple_comm
  {n : Nat} (t₁ t₂ : Taint n)
:
  Taint.ripple t₁ t₂ = Taint.ripple t₂ t₁
:= by
  simp [Taint.ripple, or_comm]

theorem Taint.ripple_dirty
  {n : Nat} (t₁ t₂ : Taint n) (i j : Fin n)
  (hDirty : t₁[i] = true)
  (hLe : i ≤ j)
:
  (Taint.ripple t₁ t₂)[j] = true
:= by
  simp [Taint.ripple]
  exact ⟨i, hLe, .inl hDirty⟩

def CWord.minInt (n : Nat) : Int := -(256 ^ n / 2 : Nat)
def CWord.maxInt (n : Nat) : Int := ((256 ^ n - 1) / 2 : Nat)

abbrev CWord (n : Nat) := Vector CByte n

theorem CWord.signed_range
  (n : Nat)
:
  CWord.minInt n ≤ 0 ∧
  0 ≤ CWord.maxInt n ∧
  CWord.maxInt n - CWord.minInt n + 1 = (256 ^ n : Nat)
:= by
  have hPositive : 0 < 256 ^ n := Nat.pow_pos (by decide)
  unfold CWord.minInt CWord.maxInt
  omega

def CWord.cons {n : Nat} (b : CByte) (w : CWord n) : CWord (n+1) :=
  (#v[b] ++ w).cast (by omega : 1 + n = n + 1)

theorem CWord.head_cons
  {n : Nat} (b : CByte) (w : CWord n)
:
  (CWord.cons b w).head = b
:= by
  simp [CWord.cons, Vector.head]

theorem CWord.tail_cons
  {n : Nat} (b : CByte) (w : CWord n)
:
  (CWord.cons b w).tail = w
:= by
  apply Vector.toArray_inj.mp
  simp [CWord.cons, Vector.tail]

theorem CWord.cons_head_tail
  {n : Nat} (w : CWord (n+1))
: CWord.cons w.head w.tail = w := by
  apply Vector.toArray_inj.mp
  rw [CWord.cons, Vector.toArray_cast, Vector.toArray_append]
  grind [Vector.head, Vector.tail]

/-- Word to a number, least-significant byte first. -/

def CWord.toNat : {n : Nat} → CWord n → Nat
  | 0,     _ => 0
  | _ + 1, w => w.head.toNat + 256 * CWord.toNat w.tail

/-- Number to a word, excess discarded modulo `256 ^ n`. -/

def CWord.ofNat : (n : Nat) → (v : Nat) → v < 256 ^ n → CWord n
  | 0,     _, _ => #v[]
  | n + 1, v, h =>
    have hRest : v / 256 < 256 ^ n := by omega
    CWord.cons (UInt8.ofNat v) (CWord.ofNat n (v / 256) hRest)

theorem CWord.toNat_lt
  {n : Nat} (w : CWord n)
:
  w.toNat < 256 ^ n
:= by
  induction n with
  | zero => simp [CWord.toNat]
  | succ n ih =>
    have hb := w.head.toNat_lt
    have hw : CWord.toNat w.tail < 256 ^ n := ih w.tail
    show w.head.toNat + 256 * CWord.toNat w.tail < 256 ^ (n + 1)
    omega

theorem CWord.toNat_cons
  {n : Nat} (b : CByte) (w : CWord n)
:
  (CWord.cons b w).toNat = b.toNat + 256 * w.toNat
:= by
  rw [CWord.toNat, CWord.head_cons, CWord.tail_cons]
  rfl

def CWord.wrap (n : Nat) (v : Nat) : CWord n :=
  CWord.ofNat n (v % 256 ^ n) (by omega)

theorem CWord.ofNat_toNat
  {n : Nat} (w : CWord n)
:
  CWord.ofNat n w.toNat w.toNat_lt = w
:= by
  induction n with
  | zero => exact Vector.eq_empty.symm
  | succ n ih =>
    have hSplit : w.toNat = w.head.toNat + 256 * CWord.toNat w.tail := rfl
    have hByte := w.head.toNat_lt
    have hHead : UInt8.ofNat w.toNat = w.head := by simp [hSplit]
    have hTail : w.toNat / 256 = CWord.toNat w.tail := by omega
    have ihApplied : CWord.ofNat n (CWord.toNat w.tail) _ = w.tail := ih w.tail
    simp only [CWord.ofNat, hHead, hTail, ihApplied]
    exact CWord.cons_head_tail w

theorem CWord.toNat_ofNat
  (n : Nat) (v : Nat) (h : v < 256 ^ n)
:
  (CWord.ofNat n v h).toNat = v
:= by
  induction n generalizing v with
  | zero => exact (Nat.lt_one_iff.mp h).symm
  | succ n ih =>
    rw [CWord.ofNat, CWord.toNat_cons, ih (v / 256) (by omega)]
    exact Nat.mod_add_div v 256

theorem CWord.toNat_inj
  {n : Nat} {w₁ w₂ : CWord n}
:
  w₁.toNat = w₂.toNat ↔ w₁ = w₂
:= by
  constructor
  · intro hNat
    have hBack := CWord.ofNat_toNat w₁
    simp only [hNat] at hBack
    exact hBack.symm.trans (CWord.ofNat_toNat w₂)
  · intro hWord
    rw [hWord]

theorem CWord.toNat_wrap
  (n : Nat) (v : Nat)
:
  (CWord.wrap n v).toNat = v % 256 ^ n
:=
  CWord.toNat_ofNat n (v % 256 ^ n) _

/-- Word to a signed number, two's complement. -/

def CWord.toInt {n : Nat} (w : CWord n) : Int :=
  if 2 * w.toNat < 256 ^ n
    then w.toNat
    else (w.toNat : Int) - (256 ^ n : Nat)

def CByte.toInt (byte : CByte) : Int := CWord.toInt #v[byte]

theorem CWord.toInt_byte (word : CWord 1) : word.toInt = word[0].toInt := by
  have hSingle : word = #v[word[0]] := by
    apply Vector.ext
    intro i hi
    have hZero : i = 0 := by omega
    subst hZero
    rfl
  exact congrArg CWord.toInt hSingle

theorem CByte.toInt_zero : (0 : CByte).toInt = 0 := by decide

theorem CByte.toInt_one : (1 : CByte).toInt = 1 := by decide

theorem CByte.toInt_negOne : (-1 : CByte).toInt = -1 := by decide

def CWord.ofInt
  (n : Nat) (v : Int)
  (_hMin : CWord.minInt n ≤ v)
  (hMax : v ≤ CWord.maxInt n)
:
  CWord n
:=
  have hPositive : 0 < 256 ^ n := Nat.pow_pos (by decide)
  if hSign : 0 ≤ v
    then CWord.ofNat n v.toNat (by unfold CWord.maxInt at hMax; omega)
    else CWord.ofNat n (v + (256 ^ n : Nat)).toNat (by omega)

theorem CWord.toInt_ofInt
  (n : Nat) (v : Int)
  (hMin : CWord.minInt n ≤ v)
  (hMax : v ≤ CWord.maxInt n)
:
  (CWord.ofInt n v hMin hMax).toInt = v
:= by
  unfold CWord.ofInt
  have hPositive : 0 < 256 ^ n := Nat.pow_pos (by decide)
  unfold CWord.minInt at hMin
  unfold CWord.maxInt at hMax
  split <;> (rw [CWord.toInt, CWord.toNat_ofNat]; split <;> omega)

theorem CWord.minInt_le_toInt
  {n : Nat} (w : CWord n)
:
  CWord.minInt n ≤ w.toInt
:= by
  have hBound := w.toNat_lt
  unfold CWord.minInt CWord.toInt
  split <;> omega

theorem CWord.toInt_le_maxInt
  {n : Nat} (w : CWord n)
:
  w.toInt ≤ CWord.maxInt n
:= by
  have hBound := w.toNat_lt
  unfold CWord.maxInt CWord.toInt
  split <;> omega

theorem CWord.toInt_inj
  {n : Nat} {w₁ w₂ : CWord n}
:
  w₁.toInt = w₂.toInt ↔ w₁ = w₂
:= by
  constructor
  · intro hInt
    apply CWord.toNat_inj.mp
    have hBound₁ := w₁.toNat_lt
    have hBound₂ := w₂.toNat_lt
    unfold CWord.toInt at hInt
    split at hInt <;> split at hInt <;> omega
  · intro hWord
    rw [hWord]

theorem CWord.ofInt_toInt
  {n : Nat} (w : CWord n)
:
  CWord.ofInt n w.toInt w.minInt_le_toInt w.toInt_le_maxInt = w
:=
  CWord.toInt_inj.mp (CWord.toInt_ofInt n w.toInt _ _)

def CWord.iwrap (n : Nat) (v : Int) : CWord n :=
  CWord.wrap n (v % (256 ^ n : Nat)).toNat

theorem CWord.toInt_iwrap
  (n : Nat) (v : Int)
:
  (CWord.iwrap n v).toInt = v.bmod (256 ^ n)
:= by
  have hPositive : 0 < 256 ^ n := Nat.pow_pos (by decide)
  have hPositiveInt : (0 : Int) < (256 ^ n : Nat) := by exact_mod_cast hPositive
  have hModNonneg : 0 ≤ v % (256 ^ n : Nat) := Int.emod_nonneg v (by omega)
  have hModLt : v % (256 ^ n : Nat) < (256 ^ n : Nat) := Int.emod_lt_of_pos v hPositiveInt
  have hToNat : ((v % (256 ^ n : Nat)).toNat : Int) = v % (256 ^ n : Nat) :=
    Int.toNat_of_nonneg hModNonneg
  have hModLtNat : (v % (256 ^ n : Nat)).toNat < 256 ^ n := by omega
  unfold CWord.iwrap
  rw [CWord.toInt, CWord.toNat_wrap, Nat.mod_eq_of_lt hModLtNat, hToNat]
  unfold Int.bmod
  dsimp only
  split <;> split <;> omega

def CByte.ofSign (number : Int) : CByte :=
  if number < 0 then -1
  else if 0 < number then 1
  else 0

theorem CByte.toInt_ofSign
  (number : Int)
:
  (CByte.ofSign number).toInt = number.sign
:= by
  unfold CByte.ofSign
  split
  · next hNegative => rw [Int.sign_eq_neg_one_iff_neg.mpr hNegative]; decide
  · split
    · next hPositive => rw [Int.sign_eq_one_iff_pos.mpr hPositive]; decide
    · rw [show number = 0 by omega]; decide

structure TWord (n : Nat) where
  values   : CWord n
  poisoned : Taint n

def TWord.ripple {n : Nat}
  (op : CWord n → CWord n → CWord n × CByte)
  (w₁ w₂ : TWord n)
: TWord n × TWord 1 :=
  let result := op w₁.values w₂.values
  let taint := Taint.ripple w₁.poisoned w₂.poisoned
  (⟨result.1, taint⟩, ⟨#v[result.2], #v[!taint.isClean]⟩)

theorem TWord.ripple_clean
  {n : Nat}
  (op : CWord n → CWord n → CWord n × CByte)
  {w₁ w₂ : TWord n}
  (hClean₁ : w₁.poisoned.isClean)
  (hClean₂ : w₂.poisoned.isClean)
:
  (TWord.ripple op w₁ w₂).1.poisoned.isClean ∧
  (TWord.ripple op w₁ w₂).2.poisoned.isClean
:= by
  have hSum := (Taint.ripple_isClean _ _).mpr ⟨hClean₁, hClean₂⟩
  exact ⟨hSum, by simp only [TWord.ripple, hSum]; simp [Taint.isClean]⟩

def TWord.flood {n : Nat}
  (op : CWord n → CByte → CWord n × CByte)
  (word : TWord n) (carry : TWord 1)
: TWord n × TWord 1 :=
  let result := op word.values carry.values[0]
  let taint := Taint.ripple word.poisoned (Vector.replicate n carry.poisoned[0])
  (⟨result.1, taint⟩, ⟨#v[result.2], #v[!taint.isClean]⟩)

theorem TWord.flood_clean
  {n : Nat}
  (op : CWord n → CByte → CWord n × CByte)
  {word : TWord n} {carry : TWord 1}
  (hCleanWord : word.poisoned.isClean)
  (hCleanCarry : carry.poisoned.isClean)
:
  (TWord.flood op word carry).1.poisoned.isClean ∧
  (TWord.flood op word carry).2.poisoned.isClean
:= by
  simp [Taint.isClean] at hCleanCarry
  have hCleanReplicate : Taint.isClean (Vector.replicate n carry.poisoned[0]) := by
    simp [Taint.isClean, hCleanCarry]
  have hSum := (Taint.ripple_isClean _ _).mpr ⟨hCleanWord, hCleanReplicate⟩
  exact ⟨hSum, by simp only [TWord.flood, hSum]; simp [Taint.isClean]⟩

def TWord.isTrumped {n : Nat} (w₁ w₂ : TWord n) : Bool :=
  decide (∀ i : Fin n, w₁.poisoned[i] ∨ w₂.poisoned[i] →
    ∃ j : Fin n, i < j
      ∧ w₁.poisoned[j] = false ∧ w₂.poisoned[j] = false
      ∧ w₁.values[j] ≠ w₂.values[j])

def TWord.trump {n : Nat}
  (op : CWord n → CWord n → CByte)
  (w₁ w₂ : TWord n)
: TWord 1 :=
  ⟨#v[op w₁.values w₂.values], #v[!TWord.isTrumped w₁ w₂]⟩

theorem TWord.trump_clean
  {n : Nat}
  (op : CWord n → CWord n → CByte)
  {w₁ w₂ : TWord n}
  (hClean₁ : w₁.poisoned.isClean)
  (hClean₂ : w₂.poisoned.isClean)
:
  (TWord.trump op w₁ w₂).poisoned.isClean
:= by
  simp [Taint.isClean] at hClean₁ hClean₂
  simp [TWord.trump, TWord.isTrumped, Taint.isClean, hClean₁, hClean₂]

def CWord.uspill
  (n : Nat) (total : Int)
  (hMin : -(256 ^ n : Nat) ≤ total)
  (hMax : total < 2 * (256 ^ n : Nat))
: CWord n × CByte :=
  if hBelow : total < 0 then
    (CWord.ofNat n (total + (256 ^ n : Nat)).toNat (by omega), -1)
  else if hAbove : (256 ^ n : Nat) ≤ total then
    (CWord.ofNat n (total - (256 ^ n : Nat)).toNat (by omega), 1)
  else
    (CWord.ofNat n total.toNat (by omega), 0)

def CWord.ispill
  (n : Nat) (total : Int)
  (hMin : CWord.minInt n - (256 ^ n : Nat) ≤ total)
  (hMax : total ≤ CWord.maxInt n + (256 ^ n : Nat))
: CWord n × CByte :=
  have hRange := CWord.signed_range n
  if hBelow : total < CWord.minInt n then
    (CWord.ofInt n (total + (256 ^ n : Nat)) (by omega) (by omega), -1)
  else if hAbove : CWord.maxInt n < total then
    (CWord.ofInt n (total - (256 ^ n : Nat)) (by omega) (by omega), 1)
  else
    (CWord.ofInt n total (by omega) (by omega), 0)

theorem CWord.toNat_uspill
  (n : Nat) (total : Int)
  (hMin : -(256 ^ n : Nat) ≤ total)
  (hMax : total < 2 * (256 ^ n : Nat))
:
  total =
    (CWord.uspill n total hMin hMax).1.toNat
    + (256 ^ n : Nat) * (CWord.uspill n total hMin hMax).2.toInt
:= by
  simp only [CWord.uspill]
  split <;> try split
  all_goals
    simp only [CWord.toNat_ofNat, CByte.toInt_zero, CByte.toInt_one, CByte.toInt_negOne] <;>
    omega

theorem CWord.uspill_overflow_range
  (n : Nat) (total : Int)
  (hMin : -(256 ^ n : Nat) ≤ total)
  (hMax : total < 2 * (256 ^ n : Nat))
:
  -1 ≤ (CWord.uspill n total hMin hMax).2.toInt
  ∧ (CWord.uspill n total hMin hMax).2.toInt ≤ 1
:= by
  simp only [CWord.uspill]
  split <;> try split
  all_goals
    simp only [CByte.toInt_zero, CByte.toInt_one, CByte.toInt_negOne] <;>
    omega

theorem CWord.toInt_ispill
  (n : Nat) (total : Int)
  (hMin : CWord.minInt n - (256 ^ n : Nat) ≤ total)
  (hMax : total ≤ CWord.maxInt n + (256 ^ n : Nat))
:
  total =
    (CWord.ispill n total hMin hMax).1.toInt
    + (256 ^ n : Nat) * (CWord.ispill n total hMin hMax).2.toInt
:= by
  simp only [CWord.ispill]
  split <;> try split
  all_goals
    simp only [CWord.toInt_ofInt,
      CByte.toInt_negOne, CByte.toInt_zero, CByte.toInt_one] <;>
    omega

theorem CWord.ispill_overflow_range
  (n : Nat) (total : Int)
  (hMin : CWord.minInt n - (256 ^ n : Nat) ≤ total)
  (hMax : total ≤ CWord.maxInt n + (256 ^ n : Nat))
:
  -1 ≤ (CWord.ispill n total hMin hMax).2.toInt
  ∧ (CWord.ispill n total hMin hMax).2.toInt ≤ 1
:= by
  simp only [CWord.ispill]
  split <;> try split
  all_goals
    simp only [CByte.toInt_negOne, CByte.toInt_zero, CByte.toInt_one] <;>
    omega

def CWord.uadd {n : Nat} (w₁ w₂ : CWord n) : CWord n × CByte :=
  have hBound₁ := w₁.toNat_lt
  have hBound₂ := w₂.toNat_lt
  CWord.uspill n ((w₁.toNat : Int) + w₂.toNat) (by omega) (by omega)

def CWord.iadd {n : Nat} (w₁ w₂ : CWord n) : CWord n × CByte :=
  have hRange := CWord.signed_range n
  have hMin₁ := w₁.minInt_le_toInt
  have hMax₁ := w₁.toInt_le_maxInt
  have hMin₂ := w₂.minInt_le_toInt
  have hMax₂ := w₂.toInt_le_maxInt
  CWord.ispill n (w₁.toInt + w₂.toInt) (by omega) (by omega)

def CWord.usub {n : Nat} (w₁ w₂ : CWord n) : CWord n × CByte :=
  have hBound₁ := w₁.toNat_lt
  have hBound₂ := w₂.toNat_lt
  CWord.uspill n ((w₁.toNat : Int) - w₂.toNat) (by omega) (by omega)

def CWord.isub {n : Nat} (w₁ w₂ : CWord n) : CWord n × CByte :=
  have hRange := CWord.signed_range n
  have hMin₁ := w₁.minInt_le_toInt
  have hMax₁ := w₁.toInt_le_maxInt
  have hMin₂ := w₂.minInt_le_toInt
  have hMax₂ := w₂.toInt_le_maxInt
  CWord.ispill n (w₁.toInt - w₂.toInt) (by omega) (by omega)

def CWord.ucarry {n : Nat} [NeZero n] (word : CWord n) (carry : CByte) : CWord n × CByte :=
  have hSize : 256 ≤ 256 ^ n := Nat.le_self_pow (NeZero.ne n) 256
  have hCarryMin : -128 ≤ carry.toInt := CWord.minInt_le_toInt #v[carry]
  have hCarryMax : carry.toInt ≤ 127 := CWord.toInt_le_maxInt #v[carry]
  have hBound := word.toNat_lt
  CWord.uspill n ((word.toNat : Int) + carry.toInt) (by omega) (by omega)

def CWord.icarry {n : Nat} [NeZero n] (word : CWord n) (carry : CByte) : CWord n × CByte :=
  have hSize : 256 ≤ 256 ^ n := Nat.le_self_pow (NeZero.ne n) 256
  have hCarryMin : -128 ≤ carry.toInt := CWord.minInt_le_toInt #v[carry]
  have hCarryMax : carry.toInt ≤ 127 := CWord.toInt_le_maxInt #v[carry]
  have hRange := CWord.signed_range n
  have hMin := word.minInt_le_toInt
  have hMax := word.toInt_le_maxInt
  CWord.ispill n (word.toInt + carry.toInt) (by omega) (by omega)

def CWord.umul {n : Nat} (w₁ w₂ : CWord n) : CWord n × CWord n :=
  let product := w₁.toNat * w₂.toNat
  (CWord.wrap n product, CWord.wrap n (product / 256 ^ n))

def CWord.imul {n : Nat} (w₁ w₂ : CWord n) : CWord n × CWord n :=
  let product := w₁.toInt * w₂.toInt
  (CWord.iwrap n product, CWord.iwrap n (product.bdiv (256 ^ n)))

def CWord.ucmp {n : Nat} (w₁ w₂ : CWord n) : CByte :=
  CByte.ofSign ((w₁.toNat : Int) - w₂.toNat)

def CWord.icmp {n : Nat} (w₁ w₂ : CWord n) : CByte :=
  CByte.ofSign (w₁.toInt - w₂.toInt)

def TWord.uadd {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord 1 :=
  TWord.ripple CWord.uadd w₁ w₂

def TWord.iadd {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord 1 :=
  TWord.ripple CWord.iadd w₁ w₂

def TWord.usub {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord 1 :=
  TWord.ripple CWord.usub w₁ w₂

def TWord.isub {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord 1 :=
  TWord.ripple CWord.isub w₁ w₂

def TWord.ucarry {n : Nat} [NeZero n] (word : TWord n) (carry : TWord 1) : TWord n × TWord 1 :=
  TWord.flood CWord.ucarry word carry

def TWord.icarry {n : Nat} [NeZero n] (word : TWord n) (carry : TWord 1) : TWord n × TWord 1 :=
  TWord.flood CWord.icarry word carry

def TWord.umul {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord n :=
  let result := CWord.umul w₁.values w₂.values
  let taint := Taint.ripple w₁.poisoned w₂.poisoned
  (⟨result.1, taint⟩, ⟨result.2, Vector.replicate n (!taint.isClean)⟩)

def TWord.imul {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord n :=
  let result := CWord.imul w₁.values w₂.values
  let taint := Taint.ripple w₁.poisoned w₂.poisoned
  (⟨result.1, taint⟩, ⟨result.2, Vector.replicate n (!taint.isClean)⟩)

def TWord.ucmp {n : Nat} (w₁ w₂ : TWord n) : TWord 1 :=
  TWord.trump CWord.ucmp w₁ w₂

def TWord.icmp {n : Nat} (w₁ w₂ : TWord n) : TWord 1 :=
  TWord.trump CWord.icmp w₁ w₂

theorem CWord.toNat_uadd
  {n : Nat} (w₁ w₂ : CWord n)
:
  (w₁.toNat : Int) + w₂.toNat =
    (CWord.uadd w₁ w₂).1.toNat
    + (256 ^ n : Nat) * (CWord.uadd w₁ w₂).2.toInt
:= by
  simp only [CWord.uadd]
  exact CWord.toNat_uspill _ _ _ _

theorem CWord.uadd_overflow_range
  {n : Nat} (w₁ w₂ : CWord n)
:
  -1 ≤ (CWord.uadd w₁ w₂).2.toInt
  ∧ (CWord.uadd w₁ w₂).2.toInt ≤ 1
:= by
  simp only [CWord.uadd]
  exact CWord.uspill_overflow_range _ _ _ _

theorem CWord.toInt_iadd
  {n : Nat} (w₁ w₂ : CWord n)
:
  w₁.toInt + w₂.toInt =
    (CWord.iadd w₁ w₂).1.toInt
    + (256 ^ n : Nat) * (CWord.iadd w₁ w₂).2.toInt
:= by
  simp only [CWord.iadd]
  exact CWord.toInt_ispill _ _ _ _

theorem CWord.iadd_overflow_range
  {n : Nat} (w₁ w₂ : CWord n)
:
  -1 ≤ (CWord.iadd w₁ w₂).2.toInt
  ∧ (CWord.iadd w₁ w₂).2.toInt ≤ 1
:= by
  simp only [CWord.iadd]
  exact CWord.ispill_overflow_range _ _ _ _

theorem CWord.toNat_usub
  {n : Nat} (w₁ w₂ : CWord n)
:
  (w₁.toNat : Int) - w₂.toNat =
    (CWord.usub w₁ w₂).1.toNat
    + (256 ^ n : Nat) * (CWord.usub w₁ w₂).2.toInt
:= by
  simp only [CWord.usub]
  exact CWord.toNat_uspill _ _ _ _

theorem CWord.usub_overflow_range
  {n : Nat} (w₁ w₂ : CWord n)
:
  -1 ≤ (CWord.usub w₁ w₂).2.toInt
  ∧ (CWord.usub w₁ w₂).2.toInt ≤ 1
:= by
  simp only [CWord.usub]
  exact CWord.uspill_overflow_range _ _ _ _

theorem CWord.toInt_isub
  {n : Nat} (w₁ w₂ : CWord n)
:
  w₁.toInt - w₂.toInt =
    (CWord.isub w₁ w₂).1.toInt
    + (256 ^ n : Nat) * (CWord.isub w₁ w₂).2.toInt
:= by
  simp only [CWord.isub]
  exact CWord.toInt_ispill _ _ _ _

theorem CWord.isub_overflow_range
  {n : Nat} (w₁ w₂ : CWord n)
:
  -1 ≤ (CWord.isub w₁ w₂).2.toInt
  ∧ (CWord.isub w₁ w₂).2.toInt ≤ 1
:= by
  simp only [CWord.isub]
  exact CWord.ispill_overflow_range _ _ _ _

theorem CWord.toNat_ucarry
  {n : Nat} [NeZero n] (word : CWord n) (carry : CByte)
:
  (word.toNat : Int) + carry.toInt =
    (CWord.ucarry word carry).1.toNat
    + (256 ^ n : Nat) * (CWord.ucarry word carry).2.toInt
:= by
  simp only [CWord.ucarry]
  exact CWord.toNat_uspill _ _ _ _

theorem CWord.ucarry_overflow_range
  {n : Nat} [NeZero n] (word : CWord n) (carry : CByte)
:
  -1 ≤ (CWord.ucarry word carry).2.toInt
  ∧ (CWord.ucarry word carry).2.toInt ≤ 1
:= by
  simp only [CWord.ucarry]
  exact CWord.uspill_overflow_range _ _ _ _

theorem CWord.toInt_icarry
  {n : Nat} [NeZero n] (word : CWord n) (carry : CByte)
:
  word.toInt + carry.toInt =
    (CWord.icarry word carry).1.toInt
    + (256 ^ n : Nat) * (CWord.icarry word carry).2.toInt
:= by
  simp only [CWord.icarry]
  exact CWord.toInt_ispill _ _ _ _

theorem CWord.icarry_overflow_range
  {n : Nat} [NeZero n] (word : CWord n) (carry : CByte)
:
  -1 ≤ (CWord.icarry word carry).2.toInt
  ∧ (CWord.icarry word carry).2.toInt ≤ 1
:= by
  simp only [CWord.icarry]
  exact CWord.ispill_overflow_range _ _ _ _

theorem CWord.toNat_umul
  {n : Nat} (w₁ w₂ : CWord n)
:
  w₁.toNat * w₂.toNat =
    (CWord.umul w₁ w₂).1.toNat
    + 256 ^ n * (CWord.umul w₁ w₂).2.toNat
:= by
  simp only [CWord.umul, CWord.toNat_wrap]
  have hBound₁ := w₁.toNat_lt
  have hBound₂ := w₂.toNat_lt
  have hProductBound : w₁.toNat * w₂.toNat < 256 ^ n * 256 ^ n :=
    Nat.mul_lt_mul_of_lt_of_le hBound₁ (Nat.le_of_lt hBound₂) (Nat.pow_pos (by decide))
  have hDivLt : w₁.toNat * w₂.toNat / 256 ^ n < 256 ^ n := by
    rw [Nat.div_lt_iff_lt_mul (Nat.pow_pos (by decide))]
    omega
  rw [Nat.mod_eq_of_lt hDivLt]
  exact (Nat.mod_add_div _ _).symm

theorem CWord.toInt_imul
  {n : Nat} (w₁ w₂ : CWord n)
:
  w₁.toInt * w₂.toInt =
    (CWord.imul w₁ w₂).1.toInt
    + (256 ^ n : Nat) * (CWord.imul w₁ w₂).2.toInt
:= by
  simp only [CWord.imul, CWord.toInt_iwrap]
  have hMin₁ := w₁.minInt_le_toInt
  have hMax₁ := w₁.toInt_le_maxInt
  have hMin₂ := w₂.minInt_le_toInt
  have hMax₂ := w₂.toInt_le_maxInt
  generalize hA : w₁.toInt = a at *
  generalize hB : w₂.toInt = b at *
  clear hA hB w₁ w₂
  rcases n with _ | n
  · simp only [CWord.minInt, CWord.maxInt] at hMin₁ hMax₁ hMin₂ hMax₂
    have ha0 : a = 0 := by omega
    have hb0 : b = 0 := by omega
    subst ha0; subst hb0; decide
  · obtain ⟨half, hEq, hBig⟩ : ∃ half : Nat, 256 ^ (n+1) = 2 * half ∧ 128 ≤ half := by
      have hPositive : 0 < 256 ^ n := Nat.pow_pos (by decide)
      exact ⟨128 * 256 ^ n, by rw [Nat.pow_succ]; omega, by omega⟩
    simp only [CWord.minInt, CWord.maxInt, hEq] at hMin₁ hMax₁ hMin₂ hMax₂ ⊢
    have hAbsProd : (a*b).natAbs ≤ half*half := by
      rw [Int.natAbs_mul]; exact Nat.mul_le_mul (by omega) (by omega)
    have hDecomp := Int.bmod_add_bdiv (a*b) (2*half)
    have hRBound1 : -(half:Int) ≤ (a*b).bmod (2*half) := by
      simpa using Int.le_bmod (x:=a*b) (m:=2*half) (by omega)
    have hRBound2 : (a*b).bmod (2*half) < half := by
      have := Int.bmod_lt (x:=a*b) (m:=2*half) (by omega); omega
    generalize hP : a*b = p at *
    generalize hR : p.bmod (2*half) = r at *
    generalize hQ : p.bdiv (2*half) = q at *
    have hQNatAbsLt : q.natAbs < half := by
      rcases Nat.lt_or_ge q.natAbs half with h | h
      · exact h
      · exfalso
        have hKey : ((2*half:Nat):Int) * q = p - r := by omega
        have hAbsKey : 2*(half*q.natAbs) = (p - r).natAbs := by
          rw [← hKey, Int.natAbs_mul, ← Nat.mul_assoc]; congr 1
        have hContraMul : half*half ≤ half*q.natAbs := Nat.mul_le_mul_left half h
        have hHalfSq : 128*half ≤ half*half := Nat.mul_le_mul_right half hBig
        omega
    rw [Int.bmod_eq_of_le (n := q) (m := 2*half) (by omega) (by omega)]
    omega

theorem CWord.toInt_ucmp
  {n : Nat} (w₁ w₂ : CWord n)
:
  (CWord.ucmp w₁ w₂).toInt = ((w₁.toNat : Int) - w₂.toNat).sign
:=
  CByte.toInt_ofSign _

theorem CWord.toInt_icmp
  {n : Nat} (w₁ w₂ : CWord n)
:
  (CWord.icmp w₁ w₂).toInt = (w₁.toInt - w₂.toInt).sign
:=
  CByte.toInt_ofSign _

end Monda
