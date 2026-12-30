import Monda.Machine

namespace Monda

def double_u32 : Fn := #fn
  frame := {
    args := [Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32]
  }
  legend := #v["value", "doubled", none]
  body := [#inst %doubled, %2 := add Ty.u32 %value %value]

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

theorem double_u32_ahalts
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.AHalts e double_u32 (double_u32_pre a a')
:= by
  apply Fn.ahalts_of_body
  apply Body.ahalts_add e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨2, by decide⟩
    (by decide)

theorem double_u32_total
  (e : Endian) (st : State) (oracle : Oracle) (a : Register) (a' : Nat)
  (hArgTypes : SameTypes double_u32.frame.args #v[a])
:
  double_u32_pre a a' #v[a] st →
  ∃ rets st' oracle',
    (double_u32.plan e #v[a] hArgTypes).run st oracle = (.ok rets, st', oracle') ∧
    rets[0].HoldsNat .u32 (2 * a')
:= Fn.total_of_triple_ahalts e double_u32 _ _ (double_u32_spec e a a') (double_u32_ahalts e a a')
    #v[a] hArgTypes st oracle

theorem double_u32_correct
  (e : Endian) (st st' : State) (oracle oracle' : Oracle) (a b : Register) (a' : Nat)
  (hArgTypes : SameTypes double_u32.frame.args #v[a])
:
  double_u32_pre a a' #v[a] st →
  (double_u32.plan e #v[a] hArgTypes).run st oracle = (.ok #v[b], st', oracle') →
  b.HoldsNat .u32 (2 * a')
:= fun hpre hrun =>
  double_u32_spec e a a' #v[a] hArgTypes st oracle hpre #v[b] st' oracle' hrun

end Monda
