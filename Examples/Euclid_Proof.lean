import Examples.Euclid_Spec

namespace Monda

theorem euclid_u32_satisfies (e : Endian) (linkage : Linkage euclid_u32.frame)
  (hCallees : linkage.Satisfies (#callee_specs euclid_u32))
: Fn.Satisfies e euclid_u32 linkage euclid_u32_spec
:= by
  step_enter
  step_if
  · step_next
    step_finalize
    have hZero : right' = 0 := by omega
    rw [hZero, Nat.gcd_zero_right]
  · step_call
    · omega
    step_call
    step_finalize
    rw [Nat.gcd_comm right', ← Nat.gcd_rec, Nat.gcd_comm]

end Monda
