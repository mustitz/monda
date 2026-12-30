/-!
# Word

Machine numbers of `n` bytes, operations on them and theorems. Knows
nothing about pointers.
-/

namespace Monda

abbrev CByte := UInt8

abbrev CWord (n : Nat) := Vector CByte n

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

structure TWord (n : Nat) where
  values   : CWord n
  poisoned : Taint n

/-- Word to a number, least-significant byte first. -/

def CWord.toNat : {n : Nat} → CWord n → Nat
  | 0,     _ => 0
  | _ + 1, w => w.head.toNat + 256 * CWord.toNat w.tail

def CWord.cons {n : Nat} (b : CByte) (w : CWord n) : CWord (n+1) :=
  (#v[b] ++ w).cast (by omega : 1 + n = n + 1)


/-- Number to a word, excess discarded modulo `256 ^ n`. -/

def CWord.ofNat : (n : Nat) → (v : Nat) → v < 256 ^ n → CWord n
  | 0,     _, _ => #v[]
  | n + 1, v, h =>
    have hRest : v / 256 < 256 ^ n := by omega
    CWord.cons (UInt8.ofNat v) (CWord.ofNat n (v / 256) hRest)

def CWord.minInt (n : Nat) : Int := -(256 ^ n / 2 : Nat)
def CWord.maxInt (n : Nat) : Int := ((256 ^ n - 1) / 2 : Nat)

/-- Word to a signed number, two's complement. -/

def CWord.toInt {n : Nat} (w : CWord n) : Int :=
  if 2 * w.toNat < 256 ^ n
    then w.toNat
    else (w.toNat : Int) - (256 ^ n : Nat)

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

def CWord.wrap (n : Nat) (v : Nat) : CWord n :=
  CWord.ofNat n (v % 256 ^ n) (by omega)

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

theorem CWord.cons_head_tail
  {n : Nat} (w : CWord (n+1))
: CWord.cons w.head w.tail = w := by
  apply Vector.toArray_inj.mp
  rw [CWord.cons, Vector.toArray_cast, Vector.toArray_append]
  grind [Vector.head, Vector.tail]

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

theorem CWord.toNat_cons
  {n : Nat} (b : CByte) (w : CWord n)
:
  (CWord.cons b w).toNat = b.toNat + 256 * w.toNat
:= by
  rw [CWord.toNat, CWord.head_cons, CWord.tail_cons]
  rfl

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

theorem CWord.toNat_wrap
  (n : Nat) (v : Nat)
:
  (CWord.wrap n v).toNat = v % 256 ^ n
:=
  CWord.toNat_ofNat n (v % 256 ^ n) _

def CWord.uadd {n : Nat} (w₁ w₂ : CWord n) : CWord n × CWord n :=
  have hBound₁ := w₁.toNat_lt
  have hBound₂ := w₂.toNat_lt
  let total := w₁.toNat + w₂.toNat
  if hFits : total < 256 ^ n
    then (CWord.ofNat n total hFits, CWord.ofNat n 0 (by omega))
    else (CWord.ofNat n (total - 256 ^ n) (by omega), CWord.ofNat n 1 (by omega))

theorem CWord.toNat_uadd
  {n : Nat} (w₁ w₂ : CWord n)
:
  w₁.toNat + w₂.toNat =
    (CWord.uadd w₁ w₂).1.toNat
    + 256 ^ n * (CWord.uadd w₁ w₂).2.toNat
:= by
  have hBound₁ := w₁.toNat_lt
  have hBound₂ := w₂.toNat_lt
  simp only [CWord.uadd]
  split <;> simp only [CWord.toNat_ofNat] <;> omega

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

def CWord.iadd {n : Nat} (w₁ w₂ : CWord n) : CWord n × CWord n :=
  have hRange := CWord.signed_range n
  have hMin₁ := w₁.minInt_le_toInt
  have hMax₁ := w₁.toInt_le_maxInt
  have hMin₂ := w₂.minInt_le_toInt
  have hMax₂ := w₂.toInt_le_maxInt
  let total := w₁.toInt + w₂.toInt
  if hBelow : total < CWord.minInt n then
    (CWord.ofInt n (total + (256 ^ n : Nat)) (by omega) (by omega),
     CWord.ofInt n (-1) (by omega) (by omega))
  else if hAbove : CWord.maxInt n < total then
    (CWord.ofInt n (total - (256 ^ n : Nat)) (by omega) (by omega),
     CWord.ofInt n 1 (by omega) (by omega))
  else
    (CWord.ofInt n total (by omega) (by omega),
     CWord.ofInt n 0 (by omega) (by omega))

theorem CWord.toInt_iadd
  {n : Nat} (w₁ w₂ : CWord n)
:
  w₁.toInt + w₂.toInt =
    (CWord.iadd w₁ w₂).1.toInt
    + (256 ^ n : Nat) * (CWord.iadd w₁ w₂).2.toInt
:= by
  simp only [CWord.iadd]
  split <;> try split
  all_goals simp only [CWord.toInt_ofInt] <;> omega

def TWord.ripple {n : Nat}
  (op : CWord n → CWord n → CWord n × CWord n)
  (w₁ w₂ : TWord n)
: TWord n × TWord n :=
  let result := op w₁.values w₂.values
  let taint := Taint.ripple w₁.poisoned w₂.poisoned
  (⟨result.1, taint⟩, ⟨result.2, Vector.replicate n (!taint.isClean)⟩)

theorem TWord.ripple_clean
  {n : Nat}
  (op : CWord n → CWord n → CWord n × CWord n)
  {w₁ w₂ : TWord n}
  (hClean₁ : w₁.poisoned.isClean)
  (hClean₂ : w₂.poisoned.isClean)
:
  (TWord.ripple op w₁ w₂).1.poisoned.isClean ∧
  (TWord.ripple op w₁ w₂).2.poisoned.isClean
:= by
  have hSum := (Taint.ripple_isClean _ _).mpr ⟨hClean₁, hClean₂⟩
  exact ⟨hSum, by simp only [TWord.ripple, hSum]; simp [Taint.isClean]⟩

def TWord.uadd {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord n :=
  TWord.ripple CWord.uadd w₁ w₂

def TWord.iadd {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord n :=
  TWord.ripple CWord.iadd w₁ w₂

def CWord.usub {n : Nat} (w₁ w₂ : CWord n) : CWord n × CWord n :=
  have hBound₁ := w₁.toNat_lt
  have hBound₂ := w₂.toNat_lt
  if hFits : w₂.toNat ≤ w₁.toNat then
    (CWord.ofNat n (w₁.toNat - w₂.toNat) (by omega),
     CWord.ofInt n 0 (by unfold CWord.minInt; omega) (by unfold CWord.maxInt; omega))
  else
    (CWord.ofNat n (w₁.toNat + 256 ^ n - w₂.toNat) (by omega),
     CWord.ofInt n (-1) (by unfold CWord.minInt; omega) (by unfold CWord.maxInt; omega))

theorem CWord.toNat_usub
  {n : Nat} (w₁ w₂ : CWord n)
:
  (w₁.toNat : Int) - w₂.toNat =
    (CWord.usub w₁ w₂).1.toNat
    + (256 ^ n : Nat) * (CWord.usub w₁ w₂).2.toInt
:= by
  have hBound₁ := w₁.toNat_lt
  have hBound₂ := w₂.toNat_lt
  simp only [CWord.usub]
  split <;> simp only [CWord.toNat_ofNat, CWord.toInt_ofInt] <;> omega

def TWord.usub {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord n :=
  TWord.ripple CWord.usub w₁ w₂

def CWord.isub {n : Nat} (w₁ w₂ : CWord n) : CWord n × CWord n :=
  have hSize : 256 ^ n = 1 ∨ 256 ≤ 256 ^ n := by
    cases n with
    | zero => exact .inl rfl
    | succ n =>
      have hPositive : 0 < 256 ^ n := Nat.pow_pos (by decide)
      exact .inr (by rw [Nat.pow_succ]; omega)
  have hRange := CWord.signed_range n
  have hMin₁ := w₁.minInt_le_toInt
  have hMax₁ := w₁.toInt_le_maxInt
  have hMin₂ := w₂.minInt_le_toInt
  have hMax₂ := w₂.toInt_le_maxInt
  let total := w₁.toInt - w₂.toInt
  if hBelow : total < CWord.minInt n then
    (CWord.ofInt n (total + (256 ^ n : Nat))
       (by simp only [CWord.minInt, CWord.maxInt] at *; omega)
       (by simp only [CWord.minInt, CWord.maxInt] at *; omega),
     CWord.ofInt n (-1)
       (by simp only [CWord.minInt, CWord.maxInt] at *; omega)
       (by simp only [CWord.minInt, CWord.maxInt] at *; omega))
  else if hAbove : CWord.maxInt n < total then
    (CWord.ofInt n (total - (256 ^ n : Nat))
       (by simp only [CWord.minInt, CWord.maxInt] at *; omega)
       (by simp only [CWord.minInt, CWord.maxInt] at *; omega),
     CWord.ofInt n 1
       (by simp only [CWord.minInt, CWord.maxInt] at *; omega)
       (by simp only [CWord.minInt, CWord.maxInt] at *; omega))
  else
    (CWord.ofInt n total (by omega) (by omega),
     CWord.ofInt n 0 (by omega) (by omega))

theorem CWord.toInt_isub
  {n : Nat} (w₁ w₂ : CWord n)
:
  w₁.toInt - w₂.toInt =
    (CWord.isub w₁ w₂).1.toInt
    + (256 ^ n : Nat) * (CWord.isub w₁ w₂).2.toInt
:= by
  simp only [CWord.isub]
  split <;> try split
  all_goals simp only [CWord.toInt_ofInt] <;> omega

def TWord.isub {n : Nat} (w₁ w₂ : TWord n) : TWord n × TWord n :=
  TWord.ripple CWord.isub w₁ w₂

def CWord.ofSign (n : Nat) [NeZero n] (number : Int) : CWord n :=
  if number < 0 then CWord.wrap n (256 ^ n - 1)
  else if 0 < number then CWord.wrap n 1
  else CWord.wrap n 0

theorem CWord.toInt_ofSign
  (n : Nat) [NeZero n] (number : Int)
:
  (CWord.ofSign n number).toInt = number.sign
:= by
  have hNonzero : n ≠ 0 := NeZero.ne n
  cases n with
  | zero => exact absurd rfl hNonzero
  | succ n =>
    have hSize : 256 ≤ 256 ^ (n+1) := by
      have hPositive : 0 < 256 ^ n := Nat.pow_pos (by decide)
      rw [Nat.pow_succ]; omega
    rcases number with (_ | magnitude) | magnitude
    . simp [CWord.ofSign, CWord.toInt, CWord.toNat_wrap]
    . have hMod : 1 % 256 ^ (n+1) = 1 := Nat.mod_eq_of_lt (by omega)
      unfold CWord.ofSign
      have hAbove : 0 < Int.ofNat (magnitude + 1) := by
        show 0 < ((magnitude + 1 : Nat) : Int); omega
      rw [if_neg (by omega), if_pos hAbove]
      rw [CWord.toInt, CWord.toNat_wrap, hMod]
      rw [if_pos (by omega)]; rfl
    · have hBelow : Int.negSucc magnitude < 0 := by
        show -((magnitude + 1 : Nat) : Int) < 0; omega
      unfold CWord.ofSign
      rw [if_pos hBelow]
      have hMod : (256 ^ (n+1) - 1) % 256 ^ (n+1) = 256 ^ (n+1) - 1 :=
        Nat.mod_eq_of_lt (by omega)
      rw [CWord.toInt, CWord.toNat_wrap, hMod, if_neg (by omega)]
      show _ = -1; omega

def CWord.ucmp {n : Nat} [NeZero n] (w₁ w₂ : CWord n) : CWord n :=
  CWord.ofSign n ((w₁.toNat : Int) - w₂.toNat)

theorem CWord.toInt_ucmp
  {n : Nat} [NeZero n] (w₁ w₂ : CWord n)
:
  (CWord.ucmp w₁ w₂).toInt = ((w₁.toNat : Int) - w₂.toNat).sign
:=
  CWord.toInt_ofSign n _

def TWord.isTrumped {n : Nat} (w₁ w₂ : TWord n) : Bool :=
  decide (∀ i : Fin n, w₁.poisoned[i] ∨ w₂.poisoned[i] →
    ∃ j : Fin n, i < j
      ∧ w₁.poisoned[j] = false ∧ w₂.poisoned[j] = false
      ∧ w₁.values[j] ≠ w₂.values[j])

def TWord.trump {n : Nat}
  (op : CWord n → CWord n → CWord n)
  (w₁ w₂ : TWord n)
: TWord n :=
  ⟨op w₁.values w₂.values, Vector.replicate n (!TWord.isTrumped w₁ w₂)⟩

theorem TWord.trump_clean
  {n : Nat}
  (op : CWord n → CWord n → CWord n)
  {w₁ w₂ : TWord n}
  (hClean₁ : w₁.poisoned.isClean)
  (hClean₂ : w₂.poisoned.isClean)
:
  (TWord.trump op w₁ w₂).poisoned.isClean
:= by
  simp [Taint.isClean] at hClean₁ hClean₂
  simp [TWord.trump, TWord.isTrumped, Taint.isClean, hClean₁, hClean₂]

def TWord.ucmp {n : Nat} [NeZero n] (w₁ w₂ : TWord n) : TWord n :=
  TWord.trump CWord.ucmp w₁ w₂

def CWord.icmp {n : Nat} [NeZero n] (w₁ w₂ : CWord n) : CWord n :=
  CWord.ofSign n (w₁.toInt - w₂.toInt)

theorem CWord.toInt_icmp
  {n : Nat} [NeZero n] (w₁ w₂ : CWord n)
:
  (CWord.icmp w₁ w₂).toInt = (w₁.toInt - w₂.toInt).sign
:=
  CWord.toInt_ofSign n _

def TWord.icmp {n : Nat} [NeZero n] (w₁ w₂ : TWord n) : TWord n :=
  TWord.trump CWord.icmp w₁ w₂

end Monda
