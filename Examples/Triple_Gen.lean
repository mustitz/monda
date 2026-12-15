import Monda.Machine

namespace Monda

def triple_u32 : Fn := #fn
  frame := {
    args := [⟨.b4, .unsigned⟩]
    rets := [⟨.b4, .unsigned⟩]
    auxs := [⟨.b4, .unsigned⟩, ⟨.b4, .unsigned⟩, ⟨.b4, .unsigned⟩]
  }
  legend := #v["value", "tripled", "doubled", none, none]
  body := [
    #inst %doubled, %3 := add ⟨.b4, .unsigned⟩ %value %value,
    #inst %tripled, %4 := add ⟨.b4, .unsigned⟩ %doubled %value
  ]

def triple_u32_pre
  (a : Register)
  (a' : Nat)
: triple_u32.Pre
  | args, _ => args = #v[a]
  ∧ a.Holds .u32 a'
  ∧ 3 * a' < 2 ^ 32

def triple_u32_post
  (a' : Nat)
: triple_u32.Post
  | rets, _ => rets[0].Holds .u32 (3 * a')

theorem triple_u32_spec_wp
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e triple_u32
    (triple_u32_pre a a')
    (fun rets _ => rets[0].Holds .u32 (3 * a'))
:= by
  apply Fn.triple_of_body
  refine Body.triple_cons e _ _ _ _ _ ?_
    (Body.triple_add_unsigned_wp e _ .u32 ⟨2, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨4, by decide⟩ rfl
      (by decide))
  refine Body.triple_conseq e _ _ _ _ _ ?_
    (Body.triple_add_unsigned_wp e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨2, by decide⟩ ⟨3, by decide⟩ rfl
      (by decide))
    (fun _ _ h => h)
  rintro regs st ⟨args, rfl, rfl, ha, hlt⟩
  refine ⟨a', a', ?_, ?_, ?_⟩
  · simpa [Fn.enter] using ha
  · simpa [Fn.enter] using ha
  · intro sum ovf s o hs ho hsum
    refine ⟨s, a', ?_, ?_, ?_⟩
    · rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
      simpa using hs
    · rw [Frame.scatter_get_of_not_mem _ _ _ _ (by decide)]
      simpa [Fn.enter] using ha
    · intro sum2 ovf2 s2 o2 hs2 ho2 hsum2
      simp [Width.size] at hsum hsum2
      have hseq : s2 = 3 * a' := by omega
      simp only [triple_u32, Fn.leave, Vector.getElem_ofFn]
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
    regs[(⟨2, by decide⟩ : Slot triple_u32.frame)].Holds Ty.u32 (2 * a') ∧
    regs[(⟨0, by decide⟩ : Slot triple_u32.frame)].Holds Ty.u32 a' ∧
    3 * a' < 2 ^ 32
  refine Body.triple_cons e _ hR _ _ _
    (Body.triple_conseq e _ _ hR _ _ (fun _ _ h => h)
      (Body.triple_add_unsigned_sp (frame := triple_u32.frame) e _ .u32
        ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨2, by decide⟩ ⟨3, by decide⟩
        a' a' rfl (by decide) ?_) ?_)
    (Body.triple_conseq e hR _ _ _ _ (fun _ _ h => h)
      (Body.triple_add_unsigned_sp (frame := triple_u32.frame) e hR .u32
        ⟨2, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨4, by decide⟩
        (2 * a') a' rfl (by decide) (fun regs st h => ⟨h.1, h.2.1⟩)) ?_)
  · rintro regs st ⟨args, rfl, rfl, ha, -⟩
    exact ⟨by simpa [Fn.enter] using ha, by simpa [Fn.enter] using ha⟩
  · rintro regs' st ⟨regs, sum, ovf, s, o, ⟨args, rfl, rfl, ha, hlt⟩, rfl, hs, -, hsum⟩
    simp [Width.size] at hsum
    have hseq : s = 2 * a' := by omega
    refine ⟨?_, ?_, hlt⟩
    · rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
      simpa [hseq] using hs
    · rw [Frame.scatter_get_of_not_mem _ _ _ _ (by decide)]
      simpa [Fn.enter] using ha
  · rintro regs'' st ⟨regs', sum2, ovf2, s2, o2, ⟨h2, h0, hlt⟩, rfl, hs2, -, hsum2⟩
    simp [Width.size] at hsum2
    have hseq2 : s2 = 3 * a' := by omega
    simp only [triple_u32, Fn.leave, Vector.getElem_ofFn]
    show (Frame.scatter regs' [⟨1, by decide⟩, ⟨4, by decide⟩]
        #v[sum2, ovf2])[(⟨1, by decide⟩ : Slot triple_u32.frame)].Holds
        Ty.u32 (3 * a')
    rw [Frame.scatter_get_of_mem _ _ _ _ (by decide) (by decide)]
    simp
    rw [hseq2] at hs2
    exact hs2

theorem triple_u32_spec_inventory
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e triple_u32 (triple_u32_pre a a') (triple_u32_post a')
:= by
  apply Fn.triple_of_inventory
  rintro args st ⟨rfl, ha, hlt⟩
  refine Body.triple_add_unsigned_inventory e rfl rfl rfl rfl ha ha ?_
  intro doubled ovf₁ doubled' ovf₁' hDoubled hOvf₁ hRel₁
  refine Body.triple_add_unsigned_inventory e rfl rfl rfl rfl hDoubled ha ?_
  intro tripled ovf₂ tripled' ovf₂' hTripled hOvf₂ hRel₂
  refine Body.triple_nil_inventory e triple_u32 (triple_u32_post a') ?_
  intro rets st hLeave
  have hRet : rets[0] = tripled := hLeave ⟨0, by decide⟩ tripled rfl
  simp [Width.size] at hRel₁ hRel₂
  have hEq : tripled' = 3 * a' := by omega
  simp only [triple_u32_post]
  rw [hRet, ← hEq]
  exact hTripled

theorem triple_u32_ahalts
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.AHalts e triple_u32 (triple_u32_pre a a')
:= by
  apply Fn.ahalts_of_body
  exact Body.ahalts_cons e _ (fun _ _ => True) _ _
    (Body.ahalts_add e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨2, by decide⟩ ⟨3, by decide⟩
      (by decide))
    (fun regs hTypes st hP regs' st' hrun => trivial)
    (Body.ahalts_add e _ .u32 ⟨2, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨4, by decide⟩
      (by decide))

theorem triple_u32_total_via_wp
  (e : Endian) (st : State) (a : Register) (a' : Nat)
  (hArgTypes : SameTypes triple_u32.frame.args #v[a])
:
  triple_u32_pre a a' #v[a] st →
  ∃ rets st',
    (triple_u32.plan e #v[a] hArgTypes).run st = (.ok rets, st') ∧
    rets[0].Holds .u32 (3 * a')
:= Fn.total_of_triple_ahalts e triple_u32 _ _ (triple_u32_spec_wp e a a') (triple_u32_ahalts e a a')
    #v[a] hArgTypes st

theorem triple_u32_correct_via_wp
  (e : Endian) (st st' : State) (a b : Register) (a' : Nat)
  (hArgTypes : SameTypes triple_u32.frame.args #v[a])
:
  triple_u32_pre a a' #v[a] st →
  (triple_u32.plan e #v[a] hArgTypes).run st = (.ok #v[b], st') →
  b.Holds .u32 (3 * a')
:= fun hpre hrun =>
  triple_u32_spec_wp e a a' #v[a] hArgTypes st hpre #v[b] st' hrun

end Monda
