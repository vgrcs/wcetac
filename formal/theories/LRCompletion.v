(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Existence of bounded completion, without first assigning a finite finish
   to a request.  The pending-service contract is stated on cumulative service
   while the selected busy-period prefix still lacks its required work.  It
   applies to indefinitely pending histories as well as completed ones.

   LRHistory's finite-request records already contain finish times.  Their
   service theorem bounds those times; it alone does not establish termination.
   The theorem here closes that numerical circularity for a pending-service
   contract and an operational work-to-completion implication.  Establishing
   those premises from a machine's possibly infinite transition semantics,
   and relating its service notion to the paper's busy-period definition,
   remain explicit semantic adapter obligations. *)
From Stdlib Require Import QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic LRService.
Local Open Scope Q_scope.

Definition lr_pending_service theta rho block (served : Q -> Q) : Prop :=
  forall t, lr_busy_base block <= t -> served t < lr_busy_work block ->
    Qmax 0 (rho * (t - lr_busy_base block - theta)) <= served t.

Theorem lr_pending_service_reaches_work theta rho block served :
  0 <= theta -> 0 < rho -> 0 <= lr_busy_work block ->
  lr_pending_service theta rho block served ->
  lr_busy_work block <= served (lr_busy_deadline theta rho block).
Proof.
  intros Htheta Hr Hwork Hservice.
  destruct (Qlt_le_dec (served (lr_busy_deadline theta rho block))
                      (lr_busy_work block)) as [Hpending|Hdone]; [|exact Hdone].
  assert (Hbase : lr_busy_base block <= lr_busy_deadline theta rho block).
  { unfold lr_busy_deadline, lr_busy_end, Qdiv.
    pose proof (Qinv_le_0_compat rho ltac:(lra)) as Hi.
    pose proof (Qmult_le_0_compat _ _ Hwork Hi). lra. }
  specialize (Hservice _ Hbase Hpending).
  assert (Hidentity : rho * (lr_busy_deadline theta rho block -
                    lr_busy_base block - theta) == lr_busy_work block).
  { unfold lr_busy_deadline, lr_busy_end. field. lra. }
  rewrite Hidentity in Hservice.
  pose proof (Q.le_max_r 0 (lr_busy_work block)). lra.
Qed.

Theorem lr_pending_service_completion_exists theta rho block served
    (completed : Q -> Prop) :
  0 <= theta -> 0 < rho -> 0 <= lr_busy_work block ->
  lr_pending_service theta rho block served ->
  (forall t, lr_busy_work block <= served t -> completed t) ->
  exists t, t <= lr_busy_deadline theta rho block /\ completed t.
Proof.
  intros Htheta Hr Hw Hservice Hcomplete.
  exists (lr_busy_deadline theta rho block). split; [apply Qle_refl|].
  apply Hcomplete. eapply lr_pending_service_reaches_work; eauto.
Qed.

Theorem lr_pending_extended_completion_exists theta rho block arrival size served
    (completed : Q -> Prop) :
  0 <= theta -> 0 < rho -> 0 <= lr_busy_work block -> 0 <= size ->
  lr_pending_service theta rho (lr_busy_extend rho block arrival size) served ->
  (forall t, lr_busy_work (lr_busy_extend rho block arrival size) <= served t ->
             completed t) ->
  exists t,
    t <= lr_finish theta rho arrival (lr_busy_deadline theta rho block) size /\
    completed t.
Proof.
  intros Htheta Hr Hw Hsize Hservice Hcomplete.
  assert (Hnonneg : 0 <= lr_busy_work (lr_busy_extend rho block arrival size))
    by (apply lr_busy_extend_nonnegative; assumption).
  destruct (lr_pending_service_completion_exists theta rho
    (lr_busy_extend rho block arrival size) served completed
    Htheta Hr Hnonneg Hservice Hcomplete) as [t [Ht Hcompleted]].
  exists t. split; [|exact Hcompleted].
  rewrite <- lr_busy_extend_deadline. exact Ht.
Qed.

(* A finite completed busy period satisfies the pending contract when service
   remains at least the selected prefix's work after its last completion.
   This adapter assumes that last completion exists; it is NOT the argument
   for existence on potentially unfinished traces. *)
Theorem lr_completed_period_implies_pending theta rho block lastFinish served :
  lr_server_service theta rho (lr_busy_base block) lastFinish served ->
  (forall t, lastFinish <= t -> lr_busy_work block <= served t) ->
  lr_pending_service theta rho block served.
Proof.
  intros Hservice Hfinished t Hbase Hpending.
  destruct (Qlt_le_dec t lastFinish) as [Hbefore|Hafter].
  - apply Hservice; [exact Hbase|lra].
  - specialize (Hfinished t Hafter). exfalso. lra.
Qed.
