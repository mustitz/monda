import Examples.Mod_Gen

namespace Monda

def mod_u32_pre
  (dividend divisor : Register)
  (dividend' divisor' : Nat)
: mod_u32.Pre
  | args, _ => args = #v[dividend, divisor]
  ∧ dividend.HoldsNat .u32 dividend'
  ∧ divisor.HoldsNat .u32 divisor'
  ∧ divisor' > 0

def mod_u32_post
  (dividend' divisor' : Nat)
: mod_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 (dividend' % divisor')

def mod_u32_spec : Spec mod_u32.frame.signature where
  Witness := Register × Register × Nat × Nat
  pre := fun _ ⟨dividend, divisor, dividend', divisor'⟩ =>
    mod_u32_pre dividend divisor dividend' divisor'
  post := fun _ ⟨_, _, dividend', divisor'⟩ =>
    mod_u32_post dividend' divisor'

end Monda
