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

end Monda
