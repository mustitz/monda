import Examples.Mod_Gen

namespace Monda

def euclid_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32]
    rets := [Ty.u32]
    auxs := [Ty.u32]
  }
  legend := #v["left", "right", "greatest", "remainder"]
  body := [
    #if %right = 0 then [
      #inst %greatest := copy Ty.u32 %left
    ] else [
      #call %remainder := mod_u32 %left %right,
      #call %greatest := euclid_u32 %right %remainder
    ]
  ]

end Monda
