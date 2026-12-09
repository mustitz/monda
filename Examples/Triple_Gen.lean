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
  have hw₁ : a.ty.w = Width.b4 := by rw [ha.1]
  have hf₁ : a.ty.f = Facet.unsigned := by rw [ha.1]
  have hr : Facet.unsigned ≠ Facet.raw := by decide
  have htick1' : Tick e .add #v[a, a] st outs1 st₁ := htick1
  obtain ⟨sum₁, ovf₁, rfl, heq₁, rfl⟩ := (Tick.add_iff hw₁ hw₁ hf₁ hf₁ hr).mp htick1'
  have hlt2 : 2 * a' < 2 ^ 32 := by omega
  obtain ⟨s₁, o₁, hs₁, -, hsum₁⟩ :=
    Register.add_unsigned (t := .u32) hw₁ hw₁ hf₁ hf₁ rfl ha.2 ha.2 heq₁
  simp [Width.size] at hsum₁ hlt2
  have hs₁eq : s₁ = 2 * a' := by omega
  subst hs₁eq
  have hw₂ : sum₁.ty.w = Width.b4 := by rw [hs₁.1]
  have hf₂ : sum₁.ty.f = Facet.unsigned := by rw [hs₁.1]
  have htick2' : Tick e .add #v[sum₁, a] st₁ outs2 st' := htick2
  obtain ⟨sum₂, ovf₂, rfl, heq₂, rfl⟩ := (Tick.add_iff hw₂ hw₁ hf₂ hf₁ hr).mp htick2'
  have hb : b = sum₂ := by
    simpa [Fn.Exec.leave, Frame.scatter, triple_u32]
      using congrArg (·[0]) hrets
  subst hb
  obtain ⟨s₂, o₂, hs₂, -, hsum₂⟩ :=
    Register.add_unsigned (t := .u32) hw₂ hw₁ hf₂ hf₁ rfl hs₁.2 ha.2 heq₂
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
