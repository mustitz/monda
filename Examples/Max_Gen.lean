import Monda.Machine

namespace Monda

def max_i32 : Fn := #fn
  frame := {
    args := [Ty.i32, Ty.i32]
    rets := [Ty.i32]
    auxs := [Ty.i32, Ty.i8, Ty.i32]
  }
  legend := #v["left", "right", "result", "diff", "spill", "larger"]
  body := [
    #inst %diff, %spill := isub .b4 %left %right,
    #if %spill = 0 then [
      #if %diff < 0 then [
        #inst %larger := copy Ty.i32 %right
      ] else [
        #inst %larger := copy Ty.i32 %left
      ]
    ] else [
      #if %spill < 0 then [
        #inst %larger := copy Ty.i32 %right
      ] else [
        #inst %larger := copy Ty.i32 %left
      ]
    ],
    #inst %result := copy Ty.i32 %larger
  ]

def max_i32_pre
  (left right : Register)
  (left' right' : Int)
: max_i32.Pre
  | args, _ => args = #v[left, right]
  ∧ left.HoldsInt .i32 left'
  ∧ right.HoldsInt .i32 right'

def max_i32_post
  (left' right' : Int)
: max_i32.Post
  | rets, _ => rets[0].HoldsInt .i32 (max left' right')

theorem max_i32_spec
  (e : Endian) (left right : Register) (left' right' : Int)
:
  Fn.Triple e max_i32 (max_i32_pre left right left' right') (max_i32_post left' right')
:= by
  step_enter
  step_next
  step_if with larger' = max left' right'
  · step_if
    · step_next
      step_finalize
      omega
    · step_next
      step_finalize
      omega
  · step_if
    · step_next
      step_finalize
      omega
    · step_next
      step_finalize
      omega
  · step_next
    step_finalize
    omega

end Monda
