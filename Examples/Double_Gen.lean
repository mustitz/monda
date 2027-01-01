import Monda

namespace Monda

def double_u32 : Fn := #fn
  frame := {
    args := [Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.i8]
  }
  legend := #v["value", "doubled", none]
  body := [#inst %doubled, %2 := uadd .b4 %value %value]

def double_u32_pre
  (a : Register)
  (a' : Nat)
: double_u32.Pre
  | args, _ => args = #v[a]
  ∧ a.HoldsNat .u32 a'
  ∧ 2 * a' < 2 ^ 32

def double_u32_post
  (a' : Nat)
: double_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 (2 * a')

theorem double_u32_spec
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e double_u32 (double_u32_pre a a') (double_u32_post a')
:= by
  step_enter
  step_next
  step_finalize
  omega

theorem double_u32_correct
  (e : Endian) (fuel : Nat) (st st' : State) (oracle oracle' : Oracle) (a b : Register) (a' : Nat)
  (hArgTypes : SameTypes double_u32.frame.args #v[a])
:
  double_u32_pre a a' #v[a] st →
  (double_u32.plan e fuel #v[a] hArgTypes).run st oracle = (.ok #v[b], st', oracle') →
  b.HoldsNat .u32 (2 * a')
:= fun hpre hrun =>
  double_u32_spec e a a' fuel #v[a] hArgTypes st oracle hpre #v[b] st' oracle' hrun

end Monda
