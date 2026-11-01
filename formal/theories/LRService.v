(* SPDX-License-Identifier: BSD-3-Clause
   Service-to-finish bridges for cumulative-service contracts.

   A virtual busy block starts at [base], accumulates [work], and ends at
   [base + work/rho]. Requests that arrive no later than that end extend
   the block. The service premises below bound AMOUNT of service, not finish
   time; FIFO prefix completion is interpreted separately.

   [lr_server_service] encodes Definition 4 of Stiliadis and Varma (1998),
   IEEE/ACM TON 6(5), p.612, DOI 10.1109/90.731196: service belonging to
   one session busy period, through the completion of its last request.
   The inequality extends to that completion, not merely to the end of the
   virtual busy interval. This distinction is needed in the derivation.
   Source: https://www.cse.iitb.ac.in/~cs680/resources/lr_server.pdf

   A supplied block must denote a PREFIX of that same busy period, and
   [served] must denote service of that period (not all session traffic).
   The finite-block update theorem proves the numerical recurrence; a full
   arrival-stream model must additionally establish those ownership facts.
   No particular arbiter is implemented or assumed verified here. *)
From Stdlib Require Import QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic.
Local Open Scope Q_scope.

Record lr_busy_block := {
  lr_busy_base : Q;
  lr_busy_work : Q
}.

Definition lr_busy_end rho block :=
  lr_busy_base block + lr_busy_work block / rho.

Definition lr_busy_deadline theta rho block :=
  lr_busy_end rho block + theta.

Definition lr_busy_extend rho block arrival size : lr_busy_block :=
  if Qlt_le_dec (lr_busy_end rho block) arrival
  then {| lr_busy_base := arrival; lr_busy_work := size |}
  else {| lr_busy_base := lr_busy_base block;
          lr_busy_work := lr_busy_work block + size |}.

Theorem lr_busy_extend_deadline theta rho block arrival size :
  lr_busy_deadline theta rho (lr_busy_extend rho block arrival size) ==
  lr_finish theta rho arrival (lr_busy_deadline theta rho block) size.
Proof.
  unfold lr_busy_extend. destruct (Qlt_le_dec (lr_busy_end rho block) arrival).
  - unfold lr_finish. rewrite Q.max_l.
    + unfold lr_busy_deadline, lr_busy_end. simpl. ring.
    + unfold lr_busy_deadline. lra.
  - unfold lr_finish. rewrite Q.max_r.
    + unfold lr_busy_deadline, lr_busy_end, Qdiv. simpl. ring.
    + unfold lr_busy_deadline. lra.
Qed.

Theorem lr_first_busy_deadline theta rho arrival size :
  0 <= theta -> 0 <= arrival ->
  lr_busy_deadline theta rho
    {| lr_busy_base := arrival; lr_busy_work := size |} ==
  lr_finish theta rho arrival 0 size.
Proof.
  intros. unfold lr_finish. rewrite Q.max_l by lra.
  unfold lr_busy_deadline, lr_busy_end. simpl. ring.
Qed.

Definition lr_busy_service theta rho block (served : Q -> Q) : Prop :=
  forall t, lr_busy_base block <= t -> t <= lr_busy_end rho block ->
    rho * (t - lr_busy_base block) <= served (t + theta).

Definition lr_completion_semantics work (served : Q -> Q) finish : Prop :=
  forall t, work <= served t -> finish <= t.

Theorem lr_service_implies_finish theta rho block served finish :
  0 < rho -> 0 <= lr_busy_work block ->
  lr_busy_service theta rho block served ->
  lr_completion_semantics (lr_busy_work block) served finish ->
  finish <= lr_busy_deadline theta rho block.
Proof.
  intros Hr Hw Hservice Hcomplete. apply Hcomplete.
  assert (Hend : lr_busy_base block <= lr_busy_end rho block).
  { unfold lr_busy_end, Qdiv.
    pose proof (Qinv_le_0_compat rho ltac:(lra)) as Hi.
    pose proof (Qmult_le_0_compat _ _ Hw Hi). lra. }
  specialize (Hservice (lr_busy_end rho block) Hend (Qle_refl _)).
  unfold lr_busy_deadline.
  assert (Hwork : rho * (lr_busy_end rho block - lr_busy_base block) ==
                  lr_busy_work block).
  { unfold lr_busy_end. field. lra. }
  rewrite Hwork in Hservice. exact Hservice.
Qed.

Theorem lr_extended_service_implies_recurrence
    theta rho block arrival size served finish :
  0 < rho -> 0 <= lr_busy_work (lr_busy_extend rho block arrival size) ->
  lr_busy_service theta rho (lr_busy_extend rho block arrival size) served ->
  lr_completion_semantics
    (lr_busy_work (lr_busy_extend rho block arrival size)) served finish ->
  finish <= lr_finish theta rho arrival (lr_busy_deadline theta rho block) size.
Proof.
  intros. rewrite <- lr_busy_extend_deadline.
  eapply lr_service_implies_finish; eauto.
Qed.

Theorem lr_busy_extend_nonnegative rho block arrival size :
  0 <= lr_busy_work block -> 0 <= size ->
  0 <= lr_busy_work (lr_busy_extend rho block arrival size).
Proof.
  intros. unfold lr_busy_extend.
  destruct (Qlt_le_dec (lr_busy_end rho block) arrival); simpl; lra.
Qed.

(* In the published LR definition the interval ends when the last request
   from the busy period completes. A prefix request finishes no later than
   that [lastFinish]. [served] counts ordered work from this busy period. *)
Definition lr_server_service theta rho base lastFinish (served : Q -> Q) :=
  forall t, base <= t -> t <= lastFinish ->
    Qmax 0 (rho * (t - base - theta)) <= served t.

Theorem lr_server_implies_finish theta rho block lastFinish served finish :
  0 <= theta -> 0 < rho -> 0 <= lr_busy_work block ->
  finish <= lastFinish ->
  lr_server_service theta rho (lr_busy_base block) lastFinish served ->
  lr_completion_semantics (lr_busy_work block) served finish ->
  finish <= lr_busy_deadline theta rho block.
Proof.
  intros Ht Hr Hw Hlast Hservice Hcomplete.
  destruct (Qlt_le_dec lastFinish (lr_busy_deadline theta rho block)) as [Hdone|Hpending].
  - lra.
  - apply Hcomplete.
    assert (Hbase : lr_busy_base block <= lr_busy_deadline theta rho block).
    { unfold lr_busy_deadline, lr_busy_end, Qdiv.
      pose proof (Qinv_le_0_compat rho ltac:(lra)) as Hi.
      pose proof (Qmult_le_0_compat _ _ Hw Hi). lra. }
    specialize (Hservice _ Hbase Hpending).
    assert (Hwork : rho * (lr_busy_deadline theta rho block -
                    lr_busy_base block - theta) == lr_busy_work block).
    { unfold lr_busy_deadline, lr_busy_end. field. lra. }
    rewrite Hwork in Hservice.
    pose proof (Q.le_max_r 0 (lr_busy_work block)). lra.
Qed.

Theorem lr_server_implies_recurrence theta rho block arrival size
    lastFinish served finish :
  0 <= theta -> 0 < rho ->
  0 <= lr_busy_work block -> 0 <= size -> finish <= lastFinish ->
  lr_server_service theta rho
    (lr_busy_base (lr_busy_extend rho block arrival size)) lastFinish served ->
  lr_completion_semantics
    (lr_busy_work (lr_busy_extend rho block arrival size)) served finish ->
  finish <= lr_finish theta rho arrival (lr_busy_deadline theta rho block) size.
Proof.
  intros. rewrite <- lr_busy_extend_deadline.
  eapply lr_server_implies_finish; eauto.
  apply lr_busy_extend_nonnegative; assumption.
Qed.
