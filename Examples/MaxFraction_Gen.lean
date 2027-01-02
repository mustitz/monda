import Monda

namespace Monda

def max_fraction_u32 : Fn := #fn
  frame := {
    args := [Ty.u32, Ty.u32, Ty.u32, Ty.u32]
    rets := [Ty.u32, Ty.u32]
    auxs := [Ty.u32, Ty.u32, Ty.u32, Ty.u32, Ty.u32, Ty.i8]
  }
  legend := #v[
    "num₁", "den₁", "num₂", "den₂",
    "num", "den",
    "low₁", "high₁", "low₂", "high₂", "diff", "borrow"
  ]
  body := [
    #inst %low₁, %high₁ := umul .b4 %num₁ %den₂,
    #inst %low₂, %high₂ := umul .b4 %num₂ %den₁,
    #inst %diff, %borrow := usub .b4 %high₁ %high₂,
    #if %borrow < 0 then [
      #inst %num := copy Ty.u32 %num₂,
      #inst %den := copy Ty.u32 %den₂,
      #break 0
    ] else [],
    #if %diff > 0 then [
      #inst %num := copy Ty.u32 %num₁,
      #inst %den := copy Ty.u32 %den₁,
      #break 0
    ] else [],
    #inst %diff, %borrow := usub .b4 %low₁ %low₂,
    #if %borrow < 0 then [
      #inst %num := copy Ty.u32 %num₂,
      #inst %den := copy Ty.u32 %den₂
    ] else [
      #inst %num := copy Ty.u32 %num₁,
      #inst %den := copy Ty.u32 %den₁
    ]
  ]

end Monda
