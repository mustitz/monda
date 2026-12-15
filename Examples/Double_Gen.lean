import Monda.Machine

namespace Monda

def double_u32 : Fn := #fn
  frame := {
    args := [⟨.b4, .unsigned⟩]
    rets := [⟨.b4, .unsigned⟩]
    auxs := [⟨.b4, .unsigned⟩]
  }
  legend := #v["value", "doubled", none]
  body := [#inst %doubled, %2 := add ⟨.b4, .unsigned⟩ %value %value]

def double_u32_pre
  (a : Register)
  (a' : Nat)
: double_u32.Pre
  | args, _ => args = #v[a]
  ∧ a.Holds .u32 a'
  ∧ 2 * a' < 2 ^ 32

def double_u32_post
  (a' : Nat)
: double_u32.Post
  | rets, _ => rets[0].Holds .u32 (2 * a')

theorem double_u32_spec_wp
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e double_u32
    (double_u32_pre a a')
    (fun rets _ => rets[0].Holds .u32 (2 * a'))
:= by
  apply Fn.triple_of_body
  refine Body.triple_conseq e _ _ _ _ _ ?_
    (Body.triple_add_unsigned_wp e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨2, by decide⟩ rfl
      (by decide))
    (fun _ _ h => h)
  rintro regs st ⟨args, rfl, rfl, ha, hlt⟩
  refine ⟨a', a', ?_, ?_, ?_⟩
  · simpa [Fn.enter] using ha
  · simpa [Fn.enter] using ha
  · intro sum ovf s o hs ho hsum
    simp [Width.size] at hsum
    have hseq : s = 2 * a' := by omega
    simp only [double_u32, Fn.leave, Vector.getElem_ofFn]
    simp
    rw [hseq] at hs
    exact hs

theorem double_u32_spec_sp
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e double_u32
    (double_u32_pre a a')
    (fun rets _ => rets[0].Holds .u32 (2 * a'))
:= by
  apply Fn.triple_of_body
  refine Body.triple_conseq e _ _ _ _ _ (fun _ _ h => h)
    (Body.triple_add_unsigned_sp e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨2, by decide⟩
      a' a' rfl (by decide) ?_) ?_
  · rintro regs st ⟨args, rfl, rfl, ha, -⟩
    exact ⟨by simpa [Fn.enter] using ha, by simpa [Fn.enter] using ha⟩
  · rintro regs' st ⟨regs, sum, ovf, s, o, ⟨args, rfl, -, -, hlt⟩, rfl, hs, -, hsum⟩
    simp [Width.size] at hsum
    have hseq : s = 2 * a' := by omega
    simp only [double_u32, Fn.leave, Vector.getElem_ofFn]
    simp
    rw [hseq] at hs
    exact hs

theorem double_u32_spec_inventory
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.Triple e double_u32 (double_u32_pre a a') (double_u32_post a')
:= by
  apply Fn.triple_of_inventory
  rintro args st ⟨rfl, ha, hlt⟩
  refine Body.triple_add_unsigned_inventory e _ [] _ _ .u32
    _ _ _ _ _ _ _ _ rfl (by decide) rfl rfl ha ha ?_
  intro sum ovf sum' ovf' hSum hOvf hRel
  refine Body.triple_nil_inventory e double_u32 (double_u32_post a') _ ?_
  intro rets st hLeave
  have hRet : rets[0] = sum := hLeave ⟨0, by decide⟩ sum rfl
  simp [Width.size] at hRel
  have hEq : sum' = 2 * a' := by omega
  simp only [double_u32_post]
  rw [hRet, ← hEq]
  exact hSum

theorem double_u32_ahalts
  (e : Endian) (a : Register) (a' : Nat)
:
  Fn.AHalts e double_u32 (double_u32_pre a a')
:= by
  apply Fn.ahalts_of_body
  apply Body.ahalts_add e _ .u32 ⟨0, by decide⟩ ⟨0, by decide⟩ ⟨1, by decide⟩ ⟨2, by decide⟩
    (by decide)

theorem double_u32_total_via_wp
  (e : Endian) (st : State) (a : Register) (a' : Nat)
  (hArgTypes : SameTypes double_u32.frame.args #v[a])
:
  double_u32_pre a a' #v[a] st →
  ∃ rets st',
    (double_u32.plan e #v[a] hArgTypes).run st = (.ok rets, st') ∧
    rets[0].Holds .u32 (2 * a')
:= Fn.total_of_triple_ahalts e double_u32 _ _ (double_u32_spec_wp e a a') (double_u32_ahalts e a a')
    #v[a] hArgTypes st

theorem double_u32_correct_via_wp
  (e : Endian) (st st' : State) (a b : Register) (a' : Nat)
  (hArgTypes : SameTypes double_u32.frame.args #v[a])
:
  double_u32_pre a a' #v[a] st →
  (double_u32.plan e #v[a] hArgTypes).run st = (.ok #v[b], st') →
  b.Holds .u32 (2 * a')
:= fun hpre hrun =>
  double_u32_spec_wp e a a' #v[a] hArgTypes st hpre #v[b] st' hrun

end Monda
