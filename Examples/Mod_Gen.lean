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

end Monda
