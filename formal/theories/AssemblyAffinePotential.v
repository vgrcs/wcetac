(* SPDX-License-Identifier: BSD-3-Clause
   Local signed affine count obligations over separately checked value rows. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis PotentialCount AssemblyPotentialBase AssemblyAffineForm.
Import ListNotations.
Open Scope Z_scope.
Definition affine_potential terms offsets s :=
  affine_eval terms (loop_registers s)+potential_offset offsets (loop_pc s).
Definition affine_difference terms rd rn := affine_normalize
  [(rn,affine_coefficient terms rd);(rd,-affine_coefficient terms rd)].
Definition affine_nonwrap a rn k :=
  (word_minimum <=? interval_lower (register_read (value_registers a) rn)+k) &&
  (interval_upper (register_read (value_registers a) rn)+k <=? word_maximum).
Definition affine_update_bound terms a rd rn k :=
  let c := affine_coefficient terms rd in
  if c =? 0 then 0 else
  if affine_nonwrap a rn k then
    affine_upper (affine_difference terms rd rn) (value_registers a)+c*k
  else affine_scale_upper c (value_shift (register_read (value_registers a) rn) k)
       - affine_scale_lower c (register_read (value_registers a) rd).
Lemma affine_update_bound_sound terms a s rd rn k :
  value_gamma a s -> loop_regular rd=true -> loop_regular rn=true ->
  affine_eval terms (register_write (loop_registers s) rd
    (word_wrap (register_read (loop_registers s) rn+k))) <=
  affine_eval terms (loop_registers s)+affine_update_bound terms a rd rn k.
Proof.
  intros Hg Hd Hn; rewrite affine_eval_write; unfold affine_update_bound.
  destruct (affine_coefficient terms rd =? 0) eqn:Hc.
  - apply Z.eqb_eq in Hc; rewrite Hc; lia.
  - assert (Hdiff : affine_valid (affine_difference terms rd rn)=true).
    { apply affine_normalize_valid. change (loop_regular rn && (loop_regular rd && true)=true).
      now rewrite Hd,Hn. }
    pose proof (affine_bounds _ _ _ Hdiff Hg) as Hbounds.
    unfold affine_difference in Hbounds; rewrite affine_normalize_eval in Hbounds.
    change (affine_lower (affine_difference terms rd rn) (value_registers a) <=
      affine_coefficient terms rd * register_read (loop_registers s) rn +
      (-affine_coefficient terms rd * register_read (loop_registers s) rd + 0) <=
      affine_upper (affine_difference terms rd rn) (value_registers a)) in Hbounds.
    destruct Hg as [_ [_ Hregs]].
    unfold loop_regular in Hd,Hn; apply Nat.ltb_lt in Hd,Hn.
    pose proof (Hregs _ Hd) as Hrd; pose proof (Hregs _ Hn) as Hrn.
    destruct (affine_nonwrap a rn k) eqn:Hw.
    + unfold affine_nonwrap in Hw; apply andb_true_iff in Hw as [Hl Hu].
      apply Z.leb_le in Hl; apply Z.leb_le in Hu.
      rewrite word_wrap_signed_identity by (unfold interval_gamma,register_read in *; lia).
      nia.
    + pose proof (affine_scale_bounds (affine_coefficient terms rd) _ _ Hrd) as Hb.
      pose proof (affine_scale_bounds (affine_coefficient terms rd) _ _
        (value_shift_sound _ k _ Hrn)) as Ha.
      unfold register_read in *; nia.
Qed.
Definition affine_effect terms a instruction : option (Z*Z) :=
  match instruction with
  | LoopAdd rd rn k => if loop_regular rd && loop_regular rn then
      Some (affine_update_bound terms a rd rn k,value_pc a+4) else None
  | LoopSub rd rn k => if loop_regular rd && loop_regular rn then
      Some (affine_update_bound terms a rd rn (-k),value_pc a+4) else None
  | LoopCompareZero _ => Some (0,value_pc a+4)
  | LoopBranchNE target => Some (0,if value_zero a then value_pc a+4 else target)
  | LoopCompareImmediate _ _ => Some (0,value_pc a+4)
  | LoopBranchEQ target => Some (0,if value_zero a then target else value_pc a+4)
  end.
Theorem affine_effect_sound program terms a s t instruction delta next :
  value_gamma a s -> program (value_pc a)=Some instruction ->
  affine_effect terms a instruction=Some (delta,next) -> loop_step program s t ->
  affine_eval terms (loop_registers t) <= affine_eval terms (loop_registers s)+delta /\ loop_pc t=next.
Proof.
  intros Hg Hi He Hstep; destruct Hg as [Hp [Hz Hr]].
  assert (Hg : value_gamma a s) by (split; [exact Hp|]; split; assumption).
  unfold loop_step,loop_next in Hstep; rewrite Hp,Hi in Hstep.
  destruct instruction as [rd rn k|rd rn k|rn|target|rn k|target]; unfold affine_effect in He.
  - destruct (loop_regular rd && loop_regular rn) eqn:E; [|discriminate].
    inversion He; inversion Hstep; subst; split; [|reflexivity].
    apply andb_true_iff in E as [Hd Hn]; eapply affine_update_bound_sound; eauto.
  - destruct (loop_regular rd && loop_regular rn) eqn:E; [|discriminate].
    inversion He; inversion Hstep; subst; split; [|reflexivity].
    cbn; replace (register_read (loop_registers s) rn-k) with
      (register_read (loop_registers s) rn + -k) by lia.
    apply andb_true_iff in E as [Hd Hn]; eapply affine_update_bound_sound; eauto.
  - inversion He; subst; destruct (loop_regular rn); [|discriminate].
    inversion Hstep; subst; split; cbn; lia.
  - inversion He; inversion Hstep; subst; split; cbn; [lia|now rewrite Hz].
  - inversion He; subst; destruct (loop_regular rn); [|discriminate].
    inversion Hstep; subst; split; cbn; lia.
  - inversion He; inversion Hstep; subst; split; cbn; [lia|now rewrite Hz].

Qed.
Definition affine_check_row program sites terms offsets a :=
  (0 <=? affine_lower terms (value_registers a)+potential_offset offsets (value_pc a)) &&
  match program (value_pc a) with
  | None => true
  | Some instruction => match affine_effect terms a instruction with
    | None => false
    | Some (delta,next) => delta+potential_offset offsets next+potential_charge sites (value_pc a)
        <=? potential_offset offsets (value_pc a)
    end end.
Definition affine_check program exit initial rows sites terms offsets upper :=
  value_check program exit initial rows && affine_valid terms &&
  (affine_upper terms (value_registers initial)+potential_offset offsets (value_pc initial) <=? upper) &&
  forallb (affine_check_row program sites terms offsets) rows.
Lemma affine_checked_values program exit initial rows sites terms offsets upper :
  affine_check program exit initial rows sites terms offsets upper=true ->
  value_check program exit initial rows=true.
Proof. unfold affine_check; repeat rewrite andb_true_iff; tauto. Qed.
Lemma affine_checked_initial_upper program exit initial rows sites terms offsets upper s :
  affine_check program exit initial rows sites terms offsets upper=true -> value_gamma initial s ->
  affine_potential terms offsets s <= upper.
Proof.
  unfold affine_check; repeat rewrite andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] Hg.
  apply Z.leb_le in Hu; pose proof (affine_bounds _ _ _ Hterms Hg).
  destruct Hg as [Hp _]; unfold affine_potential; rewrite Hp; lia.
Qed.
Lemma affine_checked_nonnegative program exit initial rows sites terms offsets upper s :
  affine_check program exit initial rows sites terms offsets upper=true -> values_gamma rows s ->
  0 <= affine_potential terms offsets s.
Proof.
  unfold affine_check; repeat rewrite andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] [a [Ha Hg]].
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold affine_check_row in Hrows; apply andb_true_iff in Hrows as [Hn _]; apply Z.leb_le in Hn.
  pose proof (affine_bounds _ _ _ Hterms Hg); destruct Hg as [Hp _].
  unfold affine_potential; rewrite Hp; lia.
Qed.
Lemma affine_checked_local program exit initial rows sites terms offsets upper s t :
  affine_check program exit initial rows sites terms offsets upper=true -> values_gamma rows s ->
  loop_step program s t -> 0 <= potential_increment sites s t /\
  affine_potential terms offsets t+potential_increment sites s t <= affine_potential terms offsets s.
Proof.
  unfold affine_check; repeat rewrite andb_true_iff; intros [[[Hv Hterms] Hu] Hrows] [a [Ha Hg]] Hstep.
  apply forallb_forall with (x:=a) in Hrows; [|exact Ha].
  unfold affine_check_row in Hrows; apply andb_true_iff in Hrows as [_ Hc].
  destruct (program (value_pc a)) as [ins|] eqn:Hi.
  - destruct (affine_effect terms a ins) as [[delta next]|] eqn:He; [|discriminate].
    apply Z.leb_le in Hc.
    destruct (affine_effect_sound _ _ _ _ _ _ _ _ Hg Hi He Hstep) as [Hd Hp].
    destruct Hg as [Hpc _]; unfold affine_potential,potential_increment; rewrite Hp,Hpc.
    unfold potential_charge in Hc; destruct (existsb (Z.eqb (value_pc a)) sites); split; lia.
  - destruct Hg as [Hp _]; unfold loop_step,loop_next in Hstep; rewrite Hp,Hi in Hstep; discriminate.
Qed.
Theorem affine_check_prefix_bound program exit initial rows sites terms offsets upper s t count length :
  affine_check program exit initial rows sites terms offsets upper=true -> value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length -> 0 <= count <= upper.
Proof.
  intros Hc Hi Hpath; pose proof (affine_checked_values _ _ _ _ _ _ _ _ Hc) as Hv.
  eapply potential_prefix_bound with (invariant:=values_gamma rows)
    (potential:=affine_potential terms offsets) (s:=s) (t:=t) (length:=length).
  - intros x y Hx Hxy; eapply value_check_closed; eauto.
  - intros x y Hx Hxy; eapply affine_checked_local; eauto.
  - intros x Hx; eapply affine_checked_nonnegative; eauto.
  - unfold value_check in Hv; apply andb_true_iff in Hv as [Hinit _]. eapply value_covered_sound; eauto.
  - eapply affine_checked_initial_upper; eauto.
  - exact Hpath.
Qed.
Record affine_witness := AffineWitness {
  affine_witness_terms : affine_terms;
  affine_witness_offsets : list (Z*Z);
  affine_witness_upper : Z
}.
Definition affine_witness_check program exit initial rows sites witness :=
  affine_check program exit initial rows sites (affine_normalize (affine_witness_terms witness))
    (affine_witness_offsets witness) (affine_witness_upper witness).
