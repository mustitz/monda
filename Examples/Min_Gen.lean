import Monda.Machine

namespace Monda

def min_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.i8]
  }
  legend := #v["left", "right", "smallest", none, "borrow"]
  body := [
    #inst %3, %borrow := usub .b4 %left %right,
    #if %borrow < 0 then [
      #inst %smallest := copy Ty.u32 %left
    ] else [
      #inst %smallest := copy Ty.u32 %right
    ]
  ]

def min_u32_pre
  (left right : Register)
  (left' right' : Nat)
: min_u32.Pre
  | args, _ => args = #v[left, right]
  ∧ left.HoldsNat .u32 left'
  ∧ right.HoldsNat .u32 right'

def min_u32_post
  (left' right' : Nat)
: min_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 (min left' right')

theorem min_u32_spec
  (e : Endian) (left right : Register) (left' right' : Nat)
:
  Fn.Triple e min_u32 (min_u32_pre left right left' right') (min_u32_post left' right')
:= by
  step_enter
  step_next
  step_if
  · step_next
    step_finalize
    omega
  · step_next
    step_finalize
    omega

end Monda
