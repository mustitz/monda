import Monda.Machine

namespace Monda

def double_u32_raw : Fn.Raw where
  frame := {
    args := [⟨.b4, .unsigned⟩]
    rets := [⟨.b4, .unsigned⟩]
    auxs := [⟨.b4, .unsigned⟩]
  }
  body := [#inst %1, %2 := add ⟨.b4, .unsigned⟩ %0 %0]


def double_u32 : Fn := ⟨double_u32_raw, by decide⟩

end Monda
