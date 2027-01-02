import Monda

namespace Monda

def factorial_u32 : Fn := #fn
  frame := {
    args := [Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.u32, Ty.i8]
  }
  legend := #v["counter", "result", "one", "high", "borrow"]
  body := [
    #inst %one := set Ty.u32, 1,
    #inst %result := set Ty.u32, 1,
    #if %counter = 0 then [
      #break 0
    ] else [],
    #loop [
      #inst %result, %high := umul .b4 %result %counter,
      #inst %counter, %borrow := usub .b4 %counter %one,
      #if %counter = 0 then [
        #break 1
      ] else []
    ]
  ]

def factorial : Nat → Nat
  | 0          => 1
  | number + 1 => (number + 1) * factorial number

def factorial_u32_pre
  (number : Register)
  (number' : Nat)
: factorial_u32.Pre
  | args, _ => args = #v[number]
  ∧ number.HoldsNat .u32 number'
  ∧ factorial number' < 2 ^ 32

def factorial_u32_post
  (number' : Nat)
: factorial_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 (factorial number')

def factorial_u32_spec := #build_spec factorial_u32_pre factorial_u32_post


theorem factorial_pos (number : Nat) : 0 < factorial number := by
  induction number with
  | zero => decide
  | succ number ih =>
    rw [factorial]
    exact Nat.mul_pos (by omega) ih

theorem factorial_bound
  {result counter number : Nat}
  (hInvariant : result * factorial counter = factorial number)
  (hPositive : counter > 0)
:
  result * counter ≤ factorial number
:= by
  obtain ⟨rest, rfl⟩ : ∃ rest, counter = rest + 1 := ⟨counter - 1, by omega⟩
  rw [← hInvariant, factorial, ← Nat.mul_assoc]
  exact Nat.le_mul_of_pos_right _ (factorial_pos rest)

theorem factorial_step
  {result counter number product rest : Nat}
  (hInvariant : result * factorial counter = factorial number)
  (hProduct : product = result * counter)
  (hRest : counter = rest + 1)
:
  product * factorial rest = factorial number
:= by
  rw [← hInvariant, hProduct, hRest, factorial, Nat.mul_assoc]

theorem factorial_u32_satisfies (e : Endian) (linkage : Linkage factorial_u32.frame)
: Fn.Satisfies e factorial_u32 linkage factorial_u32_spec
:= by
  step_enter
  step_next
  step_next
  step_if with number' > 0
  · step_break
    step_finalize
    have hZero : number' = 0 := by omega
    rw [hZero, factorial]
  · step_finalize
    omega
  · step_loop with result' * factorial counter' = factorial number' ∧ counter' > 0
    · constructor <;> omega
    · step_next
      step_next
      have hBound := factorial_bound hInvariant.1 hInvariant.2
      have hStep : result' * factorial counter' = factorial number' :=
        factorial_step hInvariant.1 (by omega) (by omega)
      step_if
      · step_break
        step_finalize
        have hZero : counter' = 0 := by omega
        rw [← hStep, hZero, factorial, Nat.mul_one]
      · step_finalize
        all_goals omega

end Monda
