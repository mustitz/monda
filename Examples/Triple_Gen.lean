import Monda

namespace Monda

def triple_u32 : Fn := #fn
  frame := {
    args := [Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.i8, Ty.i8]
  }
  legend := #v["value", "tripled", "doubled", none, none]
  body := [
    #inst %doubled, %3 := uadd .b4 %value %value,
    #inst %tripled, %4 := uadd .b4 %doubled %value
  ]

def triple_u32_pre
  (a : Register)
  (a' : Nat)
: triple_u32.Pre
  | args, _ => args = #v[a]
  ∧ a.HoldsNat .u32 a'
  ∧ 3 * a' < 2 ^ 32

def triple_u32_post
  (a' : Nat)
: triple_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 (3 * a')

theorem triple_u32_spec
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e triple_u32 (triple_u32_pre a a') (triple_u32_post a')
:= by
  step_enter
  step_next
  step_next
  step_finalize
  omega

end Monda
