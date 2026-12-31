import Monda.Machine

namespace Monda

def distance_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.i8, Ty.i8]
  }
  legend := #v["left", "right", "distance", "diff", "borrow", "spill"]
  body := [
    #inst %diff, %borrow := usub .b4 %left %right,
    #if %borrow < 0 then [
      #inst %diff, %spill := usub .b4 %right %left
    ] else [],
    #inst %distance := copy Ty.u32 %diff
  ]

end Monda
