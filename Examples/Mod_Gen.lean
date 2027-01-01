import Monda

namespace Monda

def mod_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.i8]
  }
  legend := #v["dividend", "divisor", "remainder", "diff", "borrow"]
  body := [
    #inst %diff, %borrow := usub .b4 %dividend %divisor,
    #if %borrow < 0 then [
      #inst %remainder := copy Ty.u32 %dividend
    ] else [
      #inst %dividend := copy Ty.u32 %diff,
      #continue 0
    ]
  ]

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

def mod_u32_invariant
  (dividend' divisor' : Nat)
: mod_u32.Pre
  | args, st => ∃ (left right : Register) (left' right' : Nat),
    mod_u32_pre left right left' right' args st
    ∧ left' % right' = dividend' % divisor'

theorem mod_u32_spec
  (e : Endian) (dividend divisor : Register) (dividend' divisor' : Nat)
:
  Fn.Triple e mod_u32 (mod_u32_pre dividend divisor dividend' divisor')
    (mod_u32_post dividend' divisor')
:= by
  refine Fn.triple_conseq e mod_u32 _ (mod_u32_invariant dividend' divisor') _ _
    ?_ ?_ (fun _ _ hPost => hPost)
  · intro args st hPre
    exact ⟨dividend, divisor, dividend', divisor', hPre, rfl⟩
  · apply Fn.triple_of_inventory
    rintro linkage args st ⟨left, right, left', right', ⟨rfl, hLeft, hRight, hPositive⟩, hSame⟩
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
