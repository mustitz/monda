import Monda.Machine

namespace Monda

def add_u64 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32, Ty.u32, Ty.u32]
    rets := [Ty.u32, Ty.u32]
    auxs := [Ty.u32, Ty.i8, Ty.i8]
  }
  legend := #v["hi₁", "lo₁", "hi₂", "lo₂", "hi", "lo", "hiSum", "carry", none]
  body := [
    #inst %lo, %carry := uadd .b4 %lo₁ %lo₂,
    #inst %hiSum, %8 := uadd .b4 %hi₁ %hi₂,
    #inst %hi, %8 := ucarry .b4 %hiSum %carry
  ]

def add_u64_pre
  (hi₁ lo₁ hi₂ lo₂ : Register)
  (hi₁' lo₁' hi₂' lo₂' : Nat)
: add_u64.Pre
  | args, _ => args = #v[hi₁, lo₁, hi₂, lo₂]
  ∧ hi₁.HoldsNat .u32 hi₁'
  ∧ lo₁.HoldsNat .u32 lo₁'
  ∧ hi₂.HoldsNat .u32 hi₂'
  ∧ lo₂.HoldsNat .u32 lo₂'
  ∧ (2 ^ 32 * hi₁' + lo₁') + (2 ^ 32 * hi₂' + lo₂') < 2 ^ 64

def add_u64_post
  (hi₁' lo₁' hi₂' lo₂' : Nat)
: add_u64.Post
  | rets, _ =>
    let total := (2 ^ 32 * hi₁' + lo₁') + (2 ^ 32 * hi₂' + lo₂')
    rets[0].HoldsNat .u32 (total / 2 ^ 32)
    ∧ rets[1].HoldsNat .u32 (total % 2 ^ 32)

theorem add_u64_spec
  (e : Endian)
  (hi₁ lo₁ hi₂ lo₂ : Register)
  (hi₁' lo₁' hi₂' lo₂' : Nat)
:
  Fn.Triple e add_u64
    (add_u64_pre hi₁ lo₁ hi₂ lo₂ hi₁' lo₁' hi₂' lo₂')
    (add_u64_post hi₁' lo₁' hi₂' lo₂')
:= by
  step_enter
  step_next
  step_next
  step_next
  step_finalize
  all_goals omega

end Monda
