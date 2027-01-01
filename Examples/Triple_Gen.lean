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

theorem triple_u32_correct
  (e : Endian) (fuel : Nat) (st st' : State) (oracle oracle' : Oracle) (a b : Register) (a' : Nat)
  (hArgTypes : SameTypes triple_u32.frame.args #v[a])
:
  triple_u32_pre a a' #v[a] st →
  (triple_u32.plan e fuel #v[a] hArgTypes).run st oracle = (.ok #v[b], st', oracle') →
  b.HoldsNat .u32 (3 * a')
:= fun hpre hrun =>
  triple_u32_spec e a a' fuel #v[a] hArgTypes st oracle hpre #v[b] st' oracle' hrun

end Monda
