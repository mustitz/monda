import Examples.Mod_Spec

namespace Monda

def mod_u32_invariant
  (dividend' divisor' : Nat)
: mod_u32.Pre
  | args, st => ∃ (left right : Register) (left' right' : Nat),
    mod_u32_pre left right left' right' args st
    ∧ left' % right' = dividend' % divisor'

theorem mod_u32_satisfies (e : Endian) (linkage : Linkage mod_u32.frame)
: Fn.Satisfies e mod_u32 linkage mod_u32_spec
:= by
  apply Fn.satisfies_of_inventory e mod_u32 linkage mod_u32_spec
    (fun ⟨_, _, dividend', divisor'⟩ => mod_u32_invariant dividend' divisor')
  · rintro ⟨dividend, divisor, dividend', divisor'⟩ args st hPre
    exact ⟨dividend, divisor, dividend', divisor', hPre, rfl⟩
  · rintro ⟨_, _, dividend', divisor'⟩ args st ⟨left, right, left', right', ⟨rfl, hLeft, hRight, hPositive⟩, hSame⟩
    clear st
    compute_inventory
    derive_ranges
    step_next
    step_if
    · step_next
      step_finalize
      rw [← hSame]
      exact (Nat.mod_eq_of_lt (by omega)).symm
    · step_next
      step_continue
      refine Body.triple_nil_arguments e mod_u32 (mod_u32_invariant dividend' divisor') ?_
      intro args st
      refine ⟨diff, right, diff', right', ⟨rfl, hDiff, hRight, hPositive⟩, ?_⟩
      have hSum : left' = diff' + right' := by omega
      rw [← hSame, hSum, Nat.add_mod_right]

end Monda
