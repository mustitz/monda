import Examples.Euclid_Gen
import Examples.Mod_Spec

namespace Monda

def euclid_u32_pre
  (left right : Register)
  (left' right' : Nat)
: euclid_u32.Pre
  | args, _ => args = #v[left, right]
  ∧ left.HoldsNat .u32 left'
  ∧ right.HoldsNat .u32 right'

def euclid_u32_post
  (left' right' : Nat)
: euclid_u32.Post
  | rets, _ => rets[0].HoldsNat .u32 (Nat.gcd left' right')

def euclid_u32_spec := #build_spec euclid_u32_pre euclid_u32_post

end Monda
