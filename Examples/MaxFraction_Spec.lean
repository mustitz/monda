import Examples.MaxFraction_Gen

namespace Monda

def max_fraction_u32_pre
  (num₁ den₁ num₂ den₂ : Register)
  (num₁' den₁' num₂' den₂' : Nat)
: max_fraction_u32.Pre
  | args, _ => args = #v[num₁, den₁, num₂, den₂]
  ∧ num₁.HoldsNat .u32 num₁'
  ∧ den₁.HoldsNat .u32 den₁'
  ∧ num₂.HoldsNat .u32 num₂'
  ∧ den₂.HoldsNat .u32 den₂'

def max_fraction_u32_post
  (num₁' den₁' num₂' den₂' : Nat)
: max_fraction_u32.Post
  | rets, _ =>
    rets[0].HoldsNat .u32 (if num₂' * den₁' ≤ num₁' * den₂' then num₁' else num₂')
    ∧ rets[1].HoldsNat .u32 (if num₂' * den₁' ≤ num₁' * den₂' then den₁' else den₂')

def max_fraction_u32_spec := #build_spec max_fraction_u32_pre max_fraction_u32_post

end Monda
