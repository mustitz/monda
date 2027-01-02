import Examples.MaxFraction_Spec

namespace Monda

theorem max_fraction_u32_satisfies (e : Endian) (linkage : Linkage max_fraction_u32.frame)
: Fn.Satisfies e max_fraction_u32 linkage max_fraction_u32_spec
:= by
  step_enter
  step_next
  step_next
  step_next
  step_if with high₂' ≤ high₁'
  · step_next
    step_next
    step_break
    step_finalize
    all_goals (split <;> omega)
  · step_finalize
    omega
  · step_if with high₁' = high₂'
    · step_next
      step_next
      step_break
      step_finalize
      all_goals (split <;> omega)
    · step_finalize
      omega
    · step_next
      step_if
      · step_next
        step_next
        step_finalize
        all_goals (split <;> omega)
      · step_next
        step_next
        step_finalize
        all_goals (split <;> omega)

end Monda
