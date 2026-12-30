import Monda.Machine

namespace Monda

def triple_u32 : Fn := #fn
  frame := {
    args := [Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.u32, Ty.u32]
  }
  legend := #v["value", "tripled", "doubled", none, none]
  body := [
    #inst %doubled, %3 := add Ty.u32 %value %value,
    #inst %tripled, %4 := add Ty.u32 %doubled %value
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

theorem triple_u32_ahalts
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.AHalts e triple_u32 (triple_u32_pre a a')
:= by
  apply Fn.ahalts_of_body
  exact Body.ahalts_cons e _ (fun _ _ => True) _ _
    (Body.ahalts_add e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨2, by decide⟩ ⟨3, by decide⟩
      (by decide))
    (fun regs hTypes st oracle hP regs' st' oracle' hrun => trivial)
    (Body.ahalts_add e _ .u32 ⟨2, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨4, by decide⟩
      (by decide))

theorem triple_u32_total
  (e : Endian) (st : State) (oracle : Oracle) (a : Register) (a' : Nat)
  (hArgTypes : SameTypes triple_u32.frame.args #v[a])
:
  triple_u32_pre a a' #v[a] st →
  ∃ rets st' oracle',
    (triple_u32.plan e #v[a] hArgTypes).run st oracle = (.ok rets, st', oracle') ∧
    rets[0].HoldsNat .u32 (3 * a')
:= Fn.total_of_triple_ahalts e triple_u32 _ _ (triple_u32_spec e a a') (triple_u32_ahalts e a a')
    #v[a] hArgTypes st oracle

theorem triple_u32_correct
  (e : Endian) (st st' : State) (oracle oracle' : Oracle) (a b : Register) (a' : Nat)
  (hArgTypes : SameTypes triple_u32.frame.args #v[a])
:
  triple_u32_pre a a' #v[a] st →
  (triple_u32.plan e #v[a] hArgTypes).run st oracle = (.ok #v[b], st', oracle') →
  b.HoldsNat .u32 (3 * a')
:= fun hpre hrun =>
  triple_u32_spec e a a' #v[a] hArgTypes st oracle hpre #v[b] st' oracle' hrun

end Monda
