import Monda.Machine

namespace Monda

def triple_u32 : Fn := ⟨{
  frame := {
    args := [⟨.b4, .unsigned⟩]
    rets := [⟨.b4, .unsigned⟩]
    auxs := [⟨.b4, .unsigned⟩, ⟨.b4, .unsigned⟩, ⟨.b4, .unsigned⟩]
  }
  body := [
    #inst %2, %3 := add ⟨.b4, .unsigned⟩ %0 %0,
    #inst %1, %4 := add ⟨.b4, .unsigned⟩ %2 %0
  ]
}, by decide⟩

def triple_u32_pre (a : Register) (a' : Nat) : Prop :=
  a.Holds .u32 a' ∧ 3 * a' < 2 ^ 32

theorem triple_u32_correct
  (e : Endian) (st st' : State) (a b : Register) (a' : Nat)
:
  triple_u32_pre a a' →
  triple_u32.Exec e #v[a] st #v[b] st' →
  b.Holds .u32 (3 * a')
:= by
  intro hpre hexec
  obtain ⟨ha, hlt⟩ := hpre
  obtain ⟨regs', hrun, hrets⟩ := hexec
  obtain ⟨outs1, st₁, htick1, hrun2⟩ := Frame.run_cons_inv _ _ _ _ _ _ _ hrun
  obtain ⟨outs2, htick2, rfl⟩ := Frame.run_singleton_inv _ _ _ _ _ _ hrun2
  generalize hin1 : Frame.gather _ _ = ins1 at htick1
  cases htick1 with
  | @add _ w₁ f₁ x₁ x₂ sum₁ ovf₁ hw₁a hw₁b hws₁ hwo₁ hf₁a hf₁b hfs₁ hfo₁ hr₁ heq₁ =>
    have hx₁ : a = x₁ := by
      simpa [Frame.gather, Fn.Exec.enter, triple_u32]
        using congrArg (·[0]) hin1
    have hx₂ : a = x₂ := by
      simpa [Frame.gather, Fn.Exec.enter, triple_u32]
        using congrArg (·[1]) hin1
    subst hx₁ hx₂
    have hw₁ : w₁ = .b4 := by rw [← hw₁a, ha.1]
    have hf₁ : f₁ = .unsigned := by rw [← hf₁a, ha.1]
    subst hw₁ hf₁
    have hlt2 : 2 * a' < 2 ^ 32 := by omega
    obtain ⟨s₁, o₁, hs₁, -, hsum₁⟩ :=
      Register.add_unsigned (t := .u32) hw₁a hw₁b hf₁a hf₁b rfl ha.2 ha.2 heq₁
    simp [Width.size] at hsum₁ hlt2
    have hs₁eq : s₁ = 2 * a' := by omega
    subst hs₁eq
    generalize hin2 : Frame.gather _ _ = ins2 at htick2
    cases htick2 with
    | @add _ w₂ f₂ y₁ y₂ sum₂ ovf₂ hw₂a hw₂b hws₂ hwo₂ hf₂a hf₂b hfs₂ hfo₂ hr₂ heq₂ =>
      have hy₁ : sum₁ = y₁ := by
        simpa [Frame.gather, Frame.scatter, Fn.Exec.enter, triple_u32]
          using congrArg (·[0]) hin2
      have hy₂ : a = y₂ := by
        simpa [Frame.gather, Frame.scatter, Fn.Exec.enter, triple_u32]
          using congrArg (·[1]) hin2
      have hb : b = sum₂ := by
        simpa [Fn.Exec.leave, Frame.scatter, triple_u32]
          using congrArg (·[0]) hrets
      subst hy₁ hy₂ hb
      have hw₂ : w₂ = .b4 := by rw [← hw₂a, hs₁.1]
      have hf₂ : f₂ = .unsigned := by rw [← hf₂a, hs₁.1]
      subst hw₂ hf₂
      obtain ⟨s₂, o₂, hs₂, -, hsum₂⟩ :=
        Register.add_unsigned (t := .u32) hw₂a hw₂b hf₂a hf₂b rfl hs₁.2 ha.2 heq₂
      simp [Width.size] at hsum₂ hlt
      have hs₂eq : s₂ = 3 * a' := by omega
      exact hs₂eq ▸ hs₂

theorem triple_u32_total
  (e : Endian) (st : State) (a : Register) (a' : Nat)
:
  triple_u32_pre a a' →
  ∃ b st',
    triple_u32.Exec e #v[a] st #v[b] st' ∧
    b.Holds .u32 (3 * a')
:= by
  intro hpre
  obtain ⟨ha, hlt⟩ := hpre
  have hr : a.ty.f ≠ Facet.raw := by rw [ha.1]; decide
  have htick1 : Tick e .add #v[a, a] st
      #v[(Register.add a a rfl rfl rfl rfl).1, (Register.add a a rfl rfl rfl rfl).2] st :=
    Tick.add rfl rfl rfl rfl rfl rfl rfl rfl hr rfl
  have htick2 : Tick e .add #v[(Register.add a a rfl rfl rfl rfl).1, a] st
      #v[(Register.add (Register.add a a rfl rfl rfl rfl).1 a rfl rfl rfl rfl).1,
         (Register.add (Register.add a a rfl rfl rfl rfl).1 a rfl rfl rfl rfl).2] st :=
    Tick.add rfl rfl rfl rfl rfl rfl rfl rfl hr rfl
  have hexec : triple_u32.Exec e #v[a] st
      #v[(Register.add (Register.add a a rfl rfl rfl rfl).1 a rfl rfl rfl rfl).1] st :=
    ⟨Frame.scatter
        (Frame.scatter (Vector.ofFn (Fn.Exec.enter triple_u32 #v[a]))
          [⟨2, by decide⟩, ⟨3, by decide⟩]
          #v[(Register.add a a rfl rfl rfl rfl).1, (Register.add a a rfl rfl rfl rfl).2])
        [⟨1, by decide⟩, ⟨4, by decide⟩]
        #v[(Register.add (Register.add a a rfl rfl rfl rfl).1 a rfl rfl rfl rfl).1,
           (Register.add (Register.add a a rfl rfl rfl rfl).1 a rfl rfl rfl rfl).2],
     by
       apply Frame.run_cons_intro
       . simpa [Frame.gather, Fn.Exec.enter, triple_u32] using htick1
       . apply Frame.run_singleton_intro
         simpa [Frame.gather, Frame.scatter, Fn.Exec.enter, triple_u32] using htick2,
     by
       simp only [Frame.scatter, triple_u32]
       rfl⟩
  exact ⟨_, st, hexec, triple_u32_correct e st st a _ a' ⟨ha, hlt⟩ hexec⟩

end Monda
