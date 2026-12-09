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
  have htick1' : Tick e .add #v[a, a] st outs1 st₁ := htick1
  obtain ⟨sum₁, ovf₁, s₁, o₁, rfl, hs₁, -, hsum₁, rfl⟩ := Tick.add_unsigned rfl ha ha htick1'
  have htick2' : Tick e .add #v[sum₁, a] st₁ outs2 st' := htick2
  obtain ⟨sum₂, ovf₂, s₂, o₂, rfl, hs₂, -, hsum₂, rfl⟩ := Tick.add_unsigned rfl hs₁ ha htick2'
  have hb : b = sum₂ := by
    simpa [Fn.Exec.leave, triple_u32]
      using congrArg (·[0]) hrets
  subst hb
  simp [Width.size] at hsum₁ hsum₂ hlt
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
         simpa [Frame.gather, Fn.Exec.enter, triple_u32] using htick2,
     by
       simp only [triple_u32]
       rfl⟩
  exact ⟨_, st, hexec, triple_u32_correct e st st a _ a' ⟨ha, hlt⟩ hexec⟩

end Monda
