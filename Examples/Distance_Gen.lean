import Monda.Machine

namespace Monda

def distance_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.i8, Ty.i8]
  }
  legend := #v["left", "right", "distance", "diff", "borrow", "spill"]
  body := [
    #inst %diff, %borrow := usub .b4 %left %right,
    #if %borrow < 0 then [
      #inst %diff, %spill := usub .b4 %right %left
    ] else [],
    #inst %distance := copy Ty.u32 %diff
  ]

def distance_u32_pre
  (left right : Register)
  (left' right' : Nat)
: distance_u32.Pre
  | args, _ => args = #v[left, right]
  ∧ left.HoldsNat .u32 left'
  ∧ right.HoldsNat .u32 right'

def distance_u32_post
  (left' right' : Nat)
: distance_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 (max left' right' - min left' right')

theorem distance_u32_spec
  (e : Endian) (left right : Register) (left' right' : Nat)
:
  Fn.Triple e distance_u32 (distance_u32_pre left right left' right')
    (distance_u32_post left' right')
:= by
  step_enter
  step_next
  step_if with diff' = max left' right' - min left' right'
  · step_next
    step_finalize
    omega
  · step_finalize
    omega
  · step_next
    step_finalize
    omega

end Monda
