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
  have htick' : Tick e .add #v[a, a] st outs st' := htick
  obtain ⟨sum, ovf, s', o, rfl, hs, -, hsum, rfl⟩ := Tick.add_unsigned rfl ha ha htick'
  have hb : b = sum := by
    simpa [Fn.Exec.leave, double_u32, double_u32_raw]
      using congrArg (·[0]) hrets
  subst hb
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
  obtain ⟨sum, ovf, -, -, htick, -, -, -⟩ := Tick.add_unsigned_exists rfl ha ha
  have hexec : double_u32.Exec e #v[a] st #v[sum] st :=
    ⟨Frame.scatter (Vector.ofFn (Fn.Exec.enter double_u32 #v[a])) [⟨1, by decide⟩, ⟨2, by decide⟩]
        #v[sum, ovf],
     by
       apply Frame.run_singleton_intro
       simpa [Frame.gather, Fn.Exec.enter, double_u32, double_u32_raw] using htick,
     by
       simp only [double_u32, double_u32_raw]
       rfl⟩
  exact ⟨_, st, hexec, double_u32_correct e st st a _ a' ⟨ha, hlt⟩ hexec⟩

theorem double_u32_spec_wp
  (e : Endian) (a' : Nat)
:
  Fn.Triple e double_u32
    (fun args _ => double_u32_pre args[0] a')
    (fun rets _ => rets[0].Holds .u32 (2 * a'))
:= by
  apply Fn.triple_of_body
  refine Frame.triple_conseq e _ _ _ _ _ ?_
    (Frame.triple_add_unsigned_wp e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨2, by decide⟩ rfl)
    (fun _ _ h => h)
  rintro regs st ⟨args, rfl, ha, hlt⟩
  refine ⟨a', a', ?_, ?_, ?_⟩
  · simpa [Fn.Exec.enter] using ha
  · simpa [Fn.Exec.enter] using ha
  · intro sum ovf s o hs ho hsum
    have h4 : (Ty.u32).w.size = 4 := rfl
    simp [h4] at hsum
    have hseq : s = 2 * a' := by omega
    simp only [double_u32, double_u32_raw, Fn.Exec.leave, Vector.getElem_ofFn]
    show ((Frame.scatter (Vector.ofFn (Fn.Exec.enter double_u32 args))
          [⟨1, by decide⟩, ⟨2, by decide⟩] #v[sum, ovf])[(⟨1, by decide⟩ : Fin double_u32.frame.vars.length)]).Holds
        Ty.u32 (2 * a')
    rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
    simp
    rw [hseq] at hs
    exact hs

theorem double_u32_spec_sp
  (e : Endian) (a' : Nat)
:
  Fn.Triple e double_u32
    (fun args _ => double_u32_pre args[0] a')
    (fun rets _ => rets[0].Holds .u32 (2 * a'))
:= by
  apply Fn.triple_of_body
  refine Frame.triple_conseq e _ _ _ _ _ (fun _ _ h => h)
    (Frame.triple_add_unsigned_sp e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨2, by decide⟩
      a' a' rfl ?_) ?_
  · rintro regs st ⟨args, rfl, ha, -⟩
    exact ⟨by simpa [Fn.Exec.enter] using ha, by simpa [Fn.Exec.enter] using ha⟩
  · rintro regs' st ⟨regs, sum, ovf, s, o, ⟨args, rfl, -, hlt⟩, rfl, hs, -, hsum⟩
    have h4 : (Ty.u32).w.size = 4 := rfl
    simp [h4] at hsum
    have hseq : s = 2 * a' := by omega
    simp only [double_u32, double_u32_raw, Fn.Exec.leave, Vector.getElem_ofFn]
    show ((Frame.scatter (Vector.ofFn (Fn.Exec.enter double_u32 args))
          [⟨1, by decide⟩, ⟨2, by decide⟩] #v[sum, ovf])[(⟨1, by decide⟩ : Fin double_u32.frame.vars.length)]).Holds
        Ty.u32 (2 * a')
    rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
    simp
    rw [hseq] at hs
    exact hs

theorem double_u32_ahalts
  (e : Endian) (a' : Nat)
:
  Fn.AHalts e double_u32 (fun args _ => double_u32_pre args[0] a')
:= by
  apply Fn.ahalts_of_body
  apply Frame.ahalts_add_unsigned e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨2, by decide⟩ rfl
  rintro regs st ⟨args, rfl, ha, hlt⟩
  exact ⟨a', a', by simpa [Fn.Exec.enter] using ha, by simpa [Fn.Exec.enter] using ha⟩

theorem double_u32_total_via_wp
  (e : Endian) (st : State) (a : Register) (a' : Nat)
:
  double_u32_pre a a' →
  ∃ b st',
    double_u32.Exec e #v[a] st #v[b] st' ∧
    b.Holds .u32 (2 * a')
:= by
  intro hpre
  obtain ⟨rets, st', hexec⟩ := double_u32_ahalts e a' #v[a] st hpre
  have hr : rets = #v[rets[0]] := by
    ext i hi
    have h1 : double_u32.frame.rets.length = 1 := rfl
    obtain rfl : i = 0 := by omega
    rfl
  refine ⟨rets[0], st', ?_, double_u32_spec_wp e a' #v[a] st hpre rets st' hexec⟩
  rwa [← hr]

theorem double_u32_correct_via_wp
  (e : Endian) (st st' : State) (a b : Register) (a' : Nat)
:
  double_u32_pre a a' →
  double_u32.Exec e #v[a] st #v[b] st' →
  b.Holds .u32 (2 * a')
:= fun hpre hexec =>
  double_u32_spec_wp e a' #v[a] st hpre #v[b] st' hexec

end Monda
