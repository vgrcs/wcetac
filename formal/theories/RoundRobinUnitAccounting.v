(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Delivered work of an original request is the sum of its actual unit grants. *)
From Stdlib Require Import List Arith Lia QArith Lqa.
From WcetProof Require Import RoundRobinResource RoundRobinOwnerService
  RoundRobinHistoryUnits LRUnitService.
Import ListNotations.
Local Open Scope Q_scope.
Definition rr_group_credit units time := unit_service rr_completed_unit units time.

Lemma rr_group_credit_bounds units time :
  0 <= rr_group_credit units time <= rr_qnat (length units).
Proof.
  induction units as [|f rest IH]; [split; apply Qle_refl|].
  change (0 <= rr_completed_unit f time + rr_group_credit rest time <= rr_qnat (1+length rest)).
  rewrite rr_qnat_add. change (rr_qnat 1) with 1.
  unfold rr_completed_unit. destruct (Qle_bool (rr_qnat f) time); lra.
Qed.
Lemma rr_group_fully_delivered units time :
  rr_group_credit units time == rr_qnat (length units) <->
  Forall (fun f => rr_qnat f <= time) units.
Proof.
  induction units as [|f rest IH]; [split; intros; [constructor|reflexivity]|].
  change (rr_completed_unit f time + rr_group_credit rest time == rr_qnat (1+length rest) <-> Forall (fun f => rr_qnat f <= time) (f::rest)).
  rewrite rr_qnat_add. change (rr_qnat 1) with 1.
  pose proof (rr_group_credit_bounds rest time) as Hb.
  unfold rr_completed_unit. destruct (Qle_bool (rr_qnat f) time) eqn:E.
  - apply Qle_bool_iff in E. split.
    + intros H. constructor; [exact E|apply IH; lra].
    + intros H. inversion H; subst. apply IH in H3. lra.
  - assert (Hnot : ~ rr_qnat f <= time).
    { intros H. apply Qle_bool_iff in H. congruence. }
    split; [intros H; exfalso; lra|]. intros H. inversion H; contradiction.
Qed.
Lemma rr_group_credit_zero units time :
  Forall (fun f => time < rr_qnat f) units -> rr_group_credit units time == 0.
Proof.
  intros H. apply unit_service_zero. intros f Hin.
  apply Forall_forall with (x:=f) in H; [|exact Hin].
  unfold rr_completed_unit. destruct (Qle_bool (rr_qnat f) time) eqn:E; [|reflexivity].
  apply Qle_bool_iff in E. exfalso; lra.
Qed.

Lemma rr_grouped_future clock requests finishes groups :
  rr_grouped_observations clock requests finishes groups ->
  Forall (fun t => (clock < t)%nat) (concat groups).
Proof.
  intros H. induction H; [constructor|].
  assert (Hfinish : (clock < finish)%nat).
  { destruct units as [|f us]; [simpl in H; lia|].
    inversion H2; subst; lia. }
  simpl. apply Forall_app; split.
  - apply Forall_forall; intros f Hin. apply Forall_forall with (x:=f) in H2; [lia|exact Hin].
  - apply Forall_forall; intros f Hin. apply Forall_forall with (x:=f) in IHrr_grouped_observations;
      [lia|exact Hin].
Qed.

Theorem rr_grouped_fifo clock requests finishes groups :
  rr_grouped_observations clock requests finishes groups ->
  unit_fifo (fun units => rr_qnat (length units)) rr_group_credit groups.
Proof.
  intros Hobs. induction Hobs as [clock|clock arrival size rest finish later units groups
    Hlen Hpositive Hlast Hbounds Htail IH].
  - intros before r after time E. destruct before; discriminate.
  - intros before r after time E Hpending younger Hyounger.
    destruct before as [|prior before].
    + simpl in E. inversion E; subst r after.
      assert (Htime : time < rr_qnat finish).
      { destruct (Qlt_le_dec time (rr_qnat finish)); [assumption|].
        assert (Hfull : rr_group_credit units time == rr_qnat (length units)).
        { apply rr_group_fully_delivered. apply Forall_forall. intros f Hin.
          apply Forall_forall with (x:=f) in Hbounds; [|exact Hin].
          pose proof (rr_qnat_le f finish (proj2 Hbounds)). lra. }
        exfalso; lra. }
      apply rr_group_credit_zero. apply Forall_forall; intros f Hf.
      pose proof (rr_grouped_future _ _ _ _ Htail) as Hfuture.
      apply Forall_forall with (x:=f) in Hfuture.
      * pose proof (rr_qnat_le (S finish) f Hfuture) as Hle.
        assert (Hle' : rr_qnat finish <= rr_qnat f) by (apply rr_qnat_le; lia). lra.
      * apply in_concat. exists younger; auto.
    + simpl in E. injection E as Ehead Etail.
      eapply IH; eauto.
Qed.

Lemma rr_last_member (units : list nat) default : units <> [] -> In (last units default) units.
Proof.
  induction units as [|f rest IH]; intros H; [contradiction|].
  destruct rest as [|g rest]; [left; reflexivity|]. right. apply IH; discriminate.
Qed.
Theorem rr_group_full_credit_departure (units : list nat) finish time :
  units <> [] -> last units 0%nat = finish ->
  rr_group_credit units time == rr_qnat (length units) -> rr_qnat finish <= time.
Proof.
  intros Hnonempty Hlast Hfull. apply rr_group_fully_delivered in Hfull.
  apply Forall_forall with (x:=finish) in Hfull; [exact Hfull|].
  rewrite <- Hlast. apply rr_last_member; exact Hnonempty.
Qed.
Print Assumptions rr_group_credit_bounds.
Print Assumptions rr_grouped_fifo.
Print Assumptions rr_group_full_credit_departure.

Lemma rr_group_service_flatten groups time :
  unit_service rr_group_credit groups time ==
    unit_service rr_completed_unit (concat groups) time.
Proof.
  induction groups as [|units rest IH]; [reflexivity|].
  cbn [concat unit_service]. rewrite unit_service_app, <- IH. reflexivity.
Qed.
Lemma rr_group_work_flatten (groups : list (list nat)) :
  unit_work (fun units => rr_qnat (length units)) groups == rr_qnat (length (concat groups)).
Proof.
  induction groups as [|units rest IH]; [reflexivity|].
  cbn [concat unit_work]. rewrite length_app, rr_qnat_add, IH. reflexivity.
Qed.
Theorem rr_group_accounting groups :
  unit_accounting (fun units => rr_qnat (length units)) rr_group_credit groups.
Proof. intros units time Hin. apply rr_group_credit_bounds. Qed.
Theorem rr_grouped_sizes clock requests finishes groups :
  rr_grouped_observations clock requests finishes groups ->
  Forall2 (fun request units => length units = snd request) requests groups.
Proof. intros H. induction H; constructor; auto. Qed.
Print Assumptions rr_group_service_flatten.
Print Assumptions rr_grouped_sizes.

From WcetProof Require Import LRDiscreteService.
Lemma rr_group_pending_unit units time :
  rr_group_credit units time < rr_qnat (length units) ->
  exists f, In f units /\ rr_completed_unit f time < 1.
Proof.
  induction units as [|f rest IH]; intros Hp.
  - change (0 < 0) in Hp. lra.
  - change (rr_completed_unit f time + rr_group_credit rest time < rr_qnat (1+length rest)) in Hp.
    rewrite rr_qnat_add in Hp. change (rr_qnat 1) with 1 in Hp.
    destruct (Qlt_le_dec (rr_completed_unit f time) 1) as [Hpending|Hdone].
    + exists f; split; [left; reflexivity|exact Hpending].
    + destruct (IH ltac:(lra)) as [q [Hin Hq]]. exists q; split; [right; exact Hin|exact Hq].
Qed.

Theorem rr_group_owner_service groups theta rho base :
  lr_cycle_owner_service (fun _ : nat => 1) rr_completed_unit theta rho base (concat groups) ->
  lr_cycle_owner_service (fun units => rr_qnat (length units)) rr_group_credit theta rho base groups.
Proof.
  intros Hservice cycle Hcycle [units [Hin Hpending]].
  destruct (rr_group_pending_unit units _ Hpending) as [f [Hf Hp]].
  specialize (Hservice cycle Hcycle ltac:(exists f; split;
    [apply in_concat; exists units; auto|exact Hp])).
  rewrite rr_group_service_flatten. exact Hservice.
Qed.
Print Assumptions rr_group_owner_service.
