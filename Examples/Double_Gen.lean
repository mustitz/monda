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
  intro hpre hexec
  obtain ⟨ha, hlt⟩ := hpre
  obtain ⟨regs', hrun, hrets⟩ := hexec
  obtain ⟨outs, htick, rfl⟩ := Frame.run_singleton_inv _ _ _ _ _ _ hrun
  have hw₁ : a.ty.w = Width.b4 := by rw [ha.1]
  have hf₁ : a.ty.f = Facet.unsigned := by rw [ha.1]
  have hr : Facet.unsigned ≠ Facet.raw := by decide
  have htick' : Tick e .add #v[a, a] st outs st' := htick
  obtain ⟨sum, ovf, rfl, heq, rfl⟩ := (Tick.add_iff hw₁ hw₁ hf₁ hf₁ hr).mp htick'
  have hb : b = sum := by
    simpa [Fn.Exec.leave, Frame.scatter, double_u32, double_u32_raw]
      using congrArg (·[0]) hrets
  subst hb
  obtain ⟨s', o, hs, -, hsum⟩ :=
    Register.add_unsigned (t := .u32) hw₁ hw₁ hf₁ hf₁ rfl ha.2 ha.2 heq
  simp [Width.size] at hsum hlt
  have : s' = 2 * a' := by omega
  exact this ▸ hs

theorem double_u32_total
  (e : Endian) (st : State) (a : Register) (a' : Nat)
:
  double_u32_pre a a' →
  ∃ b st',
    double_u32.Exec e #v[a] st #v[b] st' ∧
    b.Holds .u32 (2 * a')
:= by
  intro hpre
  obtain ⟨ha, hlt⟩ := hpre
  have hr : a.ty.f ≠ Facet.raw := by rw [ha.1]; decide
  have htick : Tick e .add #v[a, a] st
      #v[(Register.add a a rfl rfl rfl rfl).1, (Register.add a a rfl rfl rfl rfl).2] st :=
    Tick.add rfl rfl rfl rfl rfl rfl rfl rfl hr rfl
  have hexec : double_u32.Exec e #v[a] st #v[(Register.add a a rfl rfl rfl rfl).1] st :=
    ⟨Frame.scatter (Vector.ofFn (Fn.Exec.enter double_u32 #v[a])) [⟨1, by decide⟩, ⟨2, by decide⟩]
        #v[(Register.add a a rfl rfl rfl rfl).1, (Register.add a a rfl rfl rfl rfl).2],
     by
       apply Frame.run_singleton_intro
       simpa [Frame.gather, Fn.Exec.enter, double_u32, double_u32_raw] using htick,
     by
       simp only [Frame.scatter, double_u32, double_u32_raw]
       rfl⟩
  exact ⟨_, st, hexec, double_u32_correct e st st a _ a' ⟨ha, hlt⟩ hexec⟩

end Monda
