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

def double_u32_pre (a : Register) (a' : Nat) : Prop :=
  a.Holds .u32 a' ∧ 2 * a' < 2 ^ 32

theorem double_u32_correct
  (e : Endian) (st st' : State) (a b : Register) (a' : Nat)
:
  double_u32_pre a a' →
  double_u32.Exec e #v[a] st #v[b] st' →
  b.Holds .u32 (2 * a')
:= by
  sorry

theorem double_u32_total
  (e : Endian) (st : State) (a : Register) (a' : Nat)
:
  double_u32_pre a a' →
  ∃ b st',
    double_u32.Exec e #v[a] st #v[b] st' ∧
    b.Holds .u32 (2 * a')
:= by
  sorry

end Monda
