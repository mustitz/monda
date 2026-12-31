import Monda.Machine

namespace Monda

def min_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.i8]
  }
  legend := #v["left", "right", "smallest", none, "borrow"]
  body := [
    #inst %3, %borrow := usub .b4 %left %right,
    #if %borrow < 0 then [
      #inst %smallest := copy Ty.u32 %left
    ] else [
      #inst %smallest := copy Ty.u32 %right
    ]
  ]

end Monda
