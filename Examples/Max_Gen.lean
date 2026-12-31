import Monda.Machine

namespace Monda

def max_i32 : Fn := #fn
  frame := {
    args := [Ty.i32, Ty.i32]
    rets := [Ty.i32]
    auxs := [Ty.i32, Ty.i8, Ty.i32]
  }
  legend := #v["left", "right", "result", "diff", "spill", "larger"]
  body := [
    #inst %diff, %spill := isub .b4 %left %right,
    #if %spill = 0 then [
      #if %diff < 0 then [
        #inst %larger := copy Ty.i32 %right
      ] else [
        #inst %larger := copy Ty.i32 %left
      ]
    ] else [
      #if %spill < 0 then [
        #inst %larger := copy Ty.i32 %right
      ] else [
        #inst %larger := copy Ty.i32 %left
      ]
    ],
    #inst %result := copy Ty.i32 %larger
  ]

end Monda
