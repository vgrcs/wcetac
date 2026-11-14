(* SPDX-License-Identifier: BSD-3-Clause
   Executable local potential checks over independently checked value invariants.
   Count = visits to selected source PCs. No timing or execution unfolding.
   Template: one signed register plus a static-PC-dependent integer offset. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis PotentialCount.
Import ListNotations.
Open Scope Z_scope.

Definition potential_increment sites (s t : loop_state) :=
  if existsb (Z.eqb (loop_pc s)) sites then 1 else 0.
Definition potential_charge sites pc := if existsb (Z.eqb pc) sites then 1 else 0.
Fixpoint potential_offset (offsets : list (Z * Z)) pc :=
  match offsets with
  | [] => 0
  | (p,k)::rest => if pc =? p then k else potential_offset rest pc end.
Definition assembly_potential r offsets s :=
  register_read (loop_registers s) r + potential_offset offsets (loop_pc s).

Definition potential_update a r rd rn k : option Z :=
  if register_eqb rd r then
    if register_eqb rn r &&
      (word_minimum <=? interval_lower (register_read (value_registers a) r)+k) &&
      (interval_upper (register_read (value_registers a) r)+k <=? word_maximum)
    then Some k else None
  else Some 0.

Lemma potential_update_sound a s r rd rn k delta :
  value_gamma a s -> loop_regular r = true ->
  potential_update a r rd rn k = Some delta ->
  register_read (register_write (loop_registers s) rd
    (word_wrap (register_read (loop_registers s) rn+k))) r =
  register_read (loop_registers s) r + delta.
Proof.
  intros [_ [_ Hg]] Hr Hu; unfold potential_update in Hu.
  unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
  destruct (register_eqb rd r) eqn:Hd.
  - destruct (register_eqb rn r &&
      (word_minimum <=? interval_lower (register_read (value_registers a) r)+k) &&
      (interval_upper (register_read (value_registers a) r)+k <=? word_maximum)) eqn:E;
      [|discriminate].
    inversion Hu; subst delta.
    apply andb_true_iff in E as [E Hhi]; apply andb_true_iff in E as [Hn Hlo].
    apply Z.leb_le in Hlo; apply Z.leb_le in Hhi.
    apply register_eqb_spec in Hd; apply register_eqb_spec in Hn.
    rewrite (register_write_alias _ _ _ _ _ Hd).
    rewrite (register_alias_read _ _ _ _ Hn).
    apply word_wrap_signed_identity.
    specialize (Hg _ Hr); unfold interval_gamma, register_read in *; lia.
  - inversion Hu; subst delta.
    rewrite register_write_distinct; [lia|].
    intro H;
    apply register_eqb_spec in H; congruence.
Qed.

(* Exact self-update differences retain their correlation. For a write from a
   different register, reuse the value transformer's modular result interval.
   The upper result minus the old lower value bounds the potential change;
   it is not asserted to be an exact concrete difference. *)
Definition potential_update_bound a r rd rn k : option Z :=
  match potential_update a r rd rn k with
  | Some delta => Some delta
  | None =>
      if register_eqb rd r && negb (register_eqb rn r) && loop_regular rn then
        Some (interval_upper (value_shift (register_read (value_registers a) rn) k)
          - interval_lower (register_read (value_registers a) r))
      else None
  end.

Lemma potential_update_bound_sound a s r rd rn k delta :
  value_gamma a s -> loop_regular r = true ->
  potential_update_bound a r rd rn k = Some delta ->
  register_read (register_write (loop_registers s) rd
    (word_wrap (register_read (loop_registers s) rn+k))) r <=
  register_read (loop_registers s) r + delta.
Proof.
  intros Hg Hr Hu; unfold potential_update_bound in Hu.
  destruct (potential_update a r rd rn k) as [exact_delta|] eqn:He.
  - inversion Hu; subst delta.
    rewrite (potential_update_sound _ _ _ _ _ _ _ Hg Hr He); lia.
  - destruct (register_eqb rd r && negb (register_eqb rn r) && loop_regular rn) eqn:Htest;
      [|discriminate].
    inversion Hu; subst delta.
    apply andb_true_iff in Htest as [Htest Hrn].
    apply andb_true_iff in Htest as [Hd _].
    apply register_eqb_spec in Hd; rewrite (register_write_alias _ _ _ _ _ Hd).
    unfold loop_regular in Hr,Hrn; apply Nat.ltb_lt in Hr,Hrn.
    destruct Hg as [_ [_ Hregs]].
    pose proof (Hregs _ Hr) as Hold.
    pose proof (value_shift_sound _ k _ (Hregs _ Hrn)) as Hnew.
    unfold interval_gamma,register_read in *; lia.
Qed.

Definition potential_effect a r instruction : option (Z * Z) :=
  match instruction with
  | LoopAdd rd rn k => option_map (fun d => (d,value_pc a+4)) (potential_update_bound a r rd rn k)
  | LoopSub rd rn k => option_map (fun d => (d,value_pc a+4)) (potential_update_bound a r rd rn (-k))
  | LoopCompareZero _ => Some (0,value_pc a+4)
  | LoopBranchNE target => Some (0,if value_zero a then value_pc a+4 else target)
  | LoopCompareImmediate _ _ => Some (0,value_pc a+4)
  | LoopBranchEQ target => Some (0,if value_zero a then target else value_pc a+4)
  end.

Theorem potential_effect_bound_sound program a s t r instruction delta next :
  value_gamma a s -> loop_regular r = true ->
  program (value_pc a) = Some instruction ->
  potential_effect a r instruction = Some (delta,next) -> loop_step program s t ->
  register_read (loop_registers t) r <= register_read (loop_registers s) r+delta /\
  loop_pc t = next.
Proof.
  intros Hg Hr Hi He Hstep; destruct Hg as [Hp [Hz Hregs]].
  assert (Hg : value_gamma a s) by (split; [exact Hp|]; split; assumption).
  unfold loop_step, loop_next in Hstep; rewrite Hp, Hi in Hstep.
  destruct instruction as [rd rn k|rd rn k|rn|target|rn k|target]; cbn in He.
  - destruct (potential_update_bound a r rd rn k) eqn:Hu; [|discriminate].
    inversion He; subst delta next.
    destruct (loop_regular rd && loop_regular rn); [|discriminate].
    inversion Hstep; subst t; split; [|reflexivity].
    eapply potential_update_bound_sound; eauto.
  - destruct (potential_update_bound a r rd rn (-k)) eqn:Hu; [|discriminate].
    inversion He; subst delta next.
    destruct (loop_regular rd && loop_regular rn); [|discriminate].
    inversion Hstep; subst t; split; [|reflexivity].
    cbn. replace (register_read (loop_registers s) rn-k)
      with (register_read (loop_registers s) rn + -k) by lia.
    eapply potential_update_bound_sound; eauto.
  - inversion He; subst delta next. destruct (loop_regular rn); [|discriminate].
    inversion Hstep; subst t; split; cbn; [unfold register_read; cbn; lia|reflexivity].
  - inversion He; subst delta next. inversion Hstep; subst t.
    split; cbn; [unfold register_read; cbn; lia|now rewrite Hz].
  - inversion He; subst delta next. destruct (loop_regular rn); [|discriminate].
    inversion Hstep; subst t; split; cbn; [unfold register_read; cbn; lia|reflexivity].
  - inversion He; subst delta next. inversion Hstep; subst t.
    split; cbn; [unfold register_read; cbn; lia|now rewrite Hz].

Qed.
