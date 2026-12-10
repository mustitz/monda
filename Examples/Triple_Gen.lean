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

def triple_u32_pre
  (a : Register)
  (a' : Nat)
: triple_u32.Pre
  | args, _ => args = #v[a]
  ∧ a.Holds .u32 a'
  ∧ 3 * a' < 2 ^ 32

theorem triple_u32_correct
  (e : Endian) (st st' : State) (a b : Register) (a' : Nat)
:
  triple_u32_pre a a' #v[a] st →
  triple_u32.Exec e #v[a] st #v[b] st' →
  b.Holds .u32 (3 * a')
:= by
  intro hpre hexec
  obtain ⟨-, ha, hlt⟩ := hpre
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
  triple_u32_pre a a' #v[a] st →
  ∃ b st',
    triple_u32.Exec e #v[a] st #v[b] st' ∧
    b.Holds .u32 (3 * a')
:= by
  intro hpre
  obtain ⟨-, ha, hlt⟩ := hpre
  obtain ⟨sum₁, ovf₁, s₁, -, htick1, hs₁, -, -⟩ := Tick.add_unsigned_exists rfl ha ha
  obtain ⟨sum₂, ovf₂, -, -, htick2, -, -, -⟩ := Tick.add_unsigned_exists rfl hs₁ ha
  have hexec : triple_u32.Exec e #v[a] st #v[sum₂] st :=
    ⟨Frame.scatter
        (Frame.scatter (Vector.ofFn (Fn.Exec.enter triple_u32 #v[a]))
          [⟨2, by decide⟩, ⟨3, by decide⟩]
          #v[sum₁, ovf₁])
        [⟨1, by decide⟩, ⟨4, by decide⟩]
        #v[sum₂, ovf₂],
     by
       apply Frame.run_cons_intro
       . simpa [Frame.gather, Fn.Exec.enter, triple_u32] using htick1
       . apply Frame.run_singleton_intro
         simpa [Frame.gather, Fn.Exec.enter, triple_u32] using htick2,
     by
       simp only [triple_u32]
       rfl⟩
  exact ⟨_, st, hexec, triple_u32_correct e st st a _ a' ⟨rfl, ha, hlt⟩ hexec⟩

theorem triple_u32_spec_wp
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e triple_u32
    (triple_u32_pre a a')
    (fun rets _ => rets[0].Holds .u32 (3 * a'))
:= by
  apply Fn.triple_of_body
  refine Frame.triple_cons e _ _ _ _ _ ?_
    (Frame.triple_add_unsigned_wp e _ .u32 ⟨2, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨4, by decide⟩ rfl
      (by decide))
  refine Frame.triple_conseq e _ _ _ _ _ ?_
    (Frame.triple_add_unsigned_wp e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨2, by decide⟩ ⟨3, by decide⟩ rfl
      (by decide))
    (fun _ _ h => h)
  rintro regs st ⟨args, rfl, rfl, ha, hlt⟩
  refine ⟨a', a', ?_, ?_, ?_⟩
  · simpa [Fn.Exec.enter] using ha
  · simpa [Fn.Exec.enter] using ha
  · intro sum ovf s o hs ho hsum
    refine ⟨s, a', ?_, ?_, ?_⟩
    · rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
      simpa using hs
    · rw [Frame.scatter_get_of_not_mem _ _ _ _ (by decide)]
      simpa [Fn.Exec.enter] using ha
    · intro sum2 ovf2 s2 o2 hs2 ho2 hsum2
      have h4 : (Ty.u32).w.size = 4 := rfl
      simp [h4] at hsum hsum2
      have hseq : s2 = 3 * a' := by omega
      simp only [triple_u32, Fn.Exec.leave, Vector.getElem_ofFn]
      show ((Frame.scatter
              (Frame.scatter (Vector.ofFn (Fn.Exec.enter triple_u32 #v[a])) [⟨2, by decide⟩, ⟨3, by decide⟩]
                #v[sum, ovf])
              [⟨1, by decide⟩, ⟨4, by decide⟩] #v[sum2, ovf2])[(⟨1, by decide⟩ : Fin triple_u32.frame.vars.length)]).Holds
          Ty.u32 (3 * a')
      rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
      simp
      rw [hseq] at hs2
      exact hs2

theorem triple_u32_spec_sp
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e triple_u32
    (triple_u32_pre a a')
    (fun rets _ => rets[0].Holds .u32 (3 * a'))
:= by
  apply Fn.triple_of_body
  let hR : Frame.Assert triple_u32.frame := fun regs st =>
    regs[(⟨2, by decide⟩ : Fin triple_u32.frame.vars.length)].Holds Ty.u32 (2 * a') ∧
    regs[(⟨0, by decide⟩ : Fin triple_u32.frame.vars.length)].Holds Ty.u32 a' ∧
    3 * a' < 2 ^ 32
  refine Frame.triple_cons e _ hR _ _ _
    (Frame.triple_conseq e _ _ hR _ _ (fun _ _ h => h)
      (Frame.triple_add_unsigned_sp (frame := triple_u32.frame) e _ .u32
        ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨2, by decide⟩ ⟨3, by decide⟩
        a' a' rfl (by decide) ?_) ?_)
    (Frame.triple_conseq e hR _ _ _ _ (fun _ _ h => h)
      (Frame.triple_add_unsigned_sp (frame := triple_u32.frame) e hR .u32
        ⟨2, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨4, by decide⟩
        (2 * a') a' rfl (by decide) (fun regs st h => ⟨h.1, h.2.1⟩)) ?_)
  · rintro regs st ⟨args, rfl, rfl, ha, -⟩
    exact ⟨by simpa [Fn.Exec.enter] using ha, by simpa [Fn.Exec.enter] using ha⟩
  · rintro regs' st ⟨regs, sum, ovf, s, o, ⟨args, rfl, rfl, ha, hlt⟩, rfl, hs, -, hsum⟩
    have h4 : (Ty.u32).w.size = 4 := rfl
    simp [h4] at hsum
    have hseq : s = 2 * a' := by omega
    refine ⟨?_, ?_, hlt⟩
    · rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
      simpa [hseq] using hs
    · rw [Frame.scatter_get_of_not_mem _ _ _ _ (by decide)]
      simpa [Fn.Exec.enter] using ha
  · rintro regs'' st ⟨regs', sum2, ovf2, s2, o2, ⟨h2, h0, hlt⟩, rfl, hs2, -, hsum2⟩
    have h4 : (Ty.u32).w.size = 4 := rfl
    simp [h4] at hsum2
    have hseq2 : s2 = 3 * a' := by omega
    simp only [triple_u32, Fn.Exec.leave, Vector.getElem_ofFn]
    show (Frame.scatter regs' [⟨1, by decide⟩, ⟨4, by decide⟩]
        #v[sum2, ovf2])[(⟨1, by decide⟩ : Fin triple_u32.frame.vars.length)].Holds
        Ty.u32 (3 * a')
    rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
    simp
    rw [hseq2] at hs2
    exact hs2

theorem triple_u32_ahalts
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.AHalts e triple_u32 (triple_u32_pre a a')
:= by
  apply Fn.ahalts_of_body
  let hR2 : Frame.Assert triple_u32.frame := fun regs st =>
    ∃ x y,
      regs[(⟨2, by decide⟩ : Fin triple_u32.frame.vars.length)].Holds Ty.u32 x ∧
      regs[(⟨0, by decide⟩ : Fin triple_u32.frame.vars.length)].Holds Ty.u32 y
  refine Frame.ahalts_cons e _ hR2 _ _
    (Frame.ahalts_add_unsigned e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨2, by decide⟩ ⟨3, by decide⟩ rfl
      (by decide) ?_)
    (Frame.triple_conseq e _ _ hR2 _ _ ?_
      (Frame.triple_add_unsigned_wp (frame := triple_u32.frame) e hR2 .u32
        ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨2, by decide⟩ ⟨3, by decide⟩ rfl (by decide))
      (fun _ _ h => h))
    (Frame.ahalts_add_unsigned e hR2 .u32 ⟨2, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨4, by decide⟩ rfl
      (by decide) (fun regs st h => h))
  · rintro regs st ⟨args, rfl, rfl, ha, -⟩
    exact ⟨a', a', by simpa [Fn.Exec.enter] using ha, by simpa [Fn.Exec.enter] using ha⟩
  · rintro regs st ⟨args, rfl, rfl, ha, -⟩
    refine ⟨a', a', ?_, ?_, ?_⟩
    · simpa [Fn.Exec.enter] using ha
    · simpa [Fn.Exec.enter] using ha
    · intro sum ovf s o hs ho hsum
      refine ⟨s, a', ?_, ?_⟩
      · rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
        simpa using hs
      · rw [Frame.scatter_get_of_not_mem _ _ _ _ (by decide)]
        simpa [Fn.Exec.enter] using ha

theorem triple_u32_total_via_wp
  (e : Endian) (st : State) (a : Register) (a' : Nat)
:
  triple_u32_pre a a' #v[a] st →
  ∃ rets st',
    triple_u32.Exec e #v[a] st rets st' ∧
    rets[0].Holds .u32 (3 * a')
:= Fn.total_of_triple_ahalts e triple_u32 _ _ (triple_u32_spec_wp e a a') (triple_u32_ahalts e a a') #v[a] st

theorem triple_u32_correct_via_wp
  (e : Endian) (st st' : State) (a b : Register) (a' : Nat)
:
  triple_u32_pre a a' #v[a] st →
  triple_u32.Exec e #v[a] st #v[b] st' →
  b.Holds .u32 (3 * a')
:= fun hpre hexec =>
  triple_u32_spec_wp e a a' #v[a] st hpre #v[b] st' hexec

end Monda
