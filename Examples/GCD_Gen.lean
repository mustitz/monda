import Monda

namespace Monda

def gcd_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32, Ty.u32, Ty.u32, Ty.i8, Ty.i8]
  }
  legend := #v["left", "right", "greatest", "x", "y", "diff", "borrow", "spill"]
  body := [
    #inst %x := copy Ty.u32 %left,
    #inst %y := copy Ty.u32 %right,
    #loop [
      #inst %diff, %borrow := usub .b4 %x %y,
      #if %borrow < 0 then [
        #inst %y, %spill := usub .b4 %y %x
      ] else [
        #if %diff = 0 then [
          #break 0
        ] else [
          #inst %x := copy Ty.u32 %diff
        ]
      ]
    ],
    #inst %greatest := copy Ty.u32 %x
  ]

end Monda
