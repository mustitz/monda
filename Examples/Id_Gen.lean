import Monda.Machine

namespace Monda

def id_u32 : Fn := #fn
  frame := {
    args := [Ty.u32]
    rets := [Ty.u32]
    auxs := []
  }
  legend := #v["value", "result"]
  body := [#inst %result := copy Ty.u32 %value]

def id_u32_pre
  (a : Register)
  (a' : Nat)
: id_u32.Pre
  | args, _ => args = #v[a]
  ∧ a.HoldsNat .u32 a'

def id_u32_post
  (a' : Nat)
: id_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 a'

theorem id_u32_spec
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e id_u32 (id_u32_pre a a') (id_u32_post a')
:= by
  step_enter
  step_next
  step_finalize
  rfl

end Monda
