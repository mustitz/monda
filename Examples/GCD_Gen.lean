import Monda

namespace Monda

def gcd_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.u32, Ty.u32, Ty.i8, Ty.i8]
  }
  legend := #v["left", "right", "greatest", "x", "y", "diff", "borrow", "spill"]
  body := [
    #inst %x := copy Ty.u32 %left,
    #inst %y := copy Ty.u32 %right,
    #loop [
      #inst %diff, %borrow := usub .b4 %x %y,
      #if %borrow < 0 then [
        #inst %y, %spill := usub .b4 %y %x
      ] else [
        #if %diff = 0 then [
          #break 0
        ] else [
          #inst %x := copy Ty.u32 %diff
        ]
      ]
    ],
    #inst %greatest := copy Ty.u32 %x
  ]

def gcd_u32_pre
  (left right : Register)
  (left' right' : Nat)
: gcd_u32.Pre
  | args, _ => args = #v[left, right]
  ∧ left.HoldsNat .u32 left'
  ∧ right.HoldsNat .u32 right'
  ∧ left' > 0
  ∧ right' > 0

def gcd_u32_post
  (left' right' : Nat)
: gcd_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 (Nat.gcd left' right')

theorem gcd_u32_spec
  (e : Endian) (left right : Register) (left' right' : Nat)
:
  Fn.Triple e gcd_u32 (gcd_u32_pre left right left' right') (gcd_u32_post left' right')
:= by
  step_enter
  step_next
  step_next
  step_loop with Nat.gcd x' y' = Nat.gcd left' right' ∧ x' > 0 ∧ y' > 0
  · omega
  · step_next
    have hRangeX := hX.range
    have hRangeY := hY.range
    simp [Width.size] at hRangeX hRangeY
    step_if
    · step_next
      step_finalize
      · rw [← hInvariant.1, ← Nat.gcd_add_self_right]
        congr 1
        omega
      · omega
      · omega
    · step_if
      · step_break
        step_next
        step_finalize
        have hEqual : y' = x' := by omega
        rw [← hInvariant.1, hEqual, Nat.gcd_self]
      · step_next
        step_finalize
        · rw [← hInvariant.1, ← Nat.gcd_add_self_left]
          congr 1
          omega
        · omega
        · omega

end Monda
