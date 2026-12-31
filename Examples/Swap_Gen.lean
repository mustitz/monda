import Monda.Machine

namespace Monda

def swap_i32 : Fn := #fn
  frame := {
    args := [Ty.i32, Ty.i32]
    rets := [Ty.i32, Ty.i32]
    auxs := [Ty.i32, Ty.i8]
  }
  legend := #v["left", "right", "newLeft", "newRight", "sum", none]
  body := [
    #inst %sum, %5 := iadd .b4 %left %right,
    #inst %newRight, %5 := isub .b4 %sum %right,
    #inst %newLeft, %5 := isub .b4 %sum %newRight
  ]

def swap_i32_pre
  (a b : Register)
  (a' b' : Int)
: swap_i32.Pre
  | args, _ => args = #v[a, b]
  ∧ a.HoldsInt .i32 a'
  ∧ b.HoldsInt .i32 b'

def swap_i32_post
  (a' b' : Int)
: swap_i32.Post
  | rets, _ => rets[0].HoldsInt .i32 b'
  ∧ rets[1].HoldsInt .i32 a'

theorem swap_i32_spec
  (e : Endian) (a b : Register) (a' b' : Int)
:
  Fn.Triple e swap_i32 (swap_i32_pre a b a' b') (swap_i32_post a' b')
:= by
  step_enter

  rename_i hLeft hRight
  have hLeftRange := hLeft.range
  have hRightRange := hRight.range
  simp [Width.size, CWord.minInt, CWord.maxInt] at hLeftRange hRightRange

  step_next
  step_next
  step_next
  step_finalize
  all_goals try refine Register.HoldsInt.of_eq (by assumption) ?_
  all_goals omega


end Monda
