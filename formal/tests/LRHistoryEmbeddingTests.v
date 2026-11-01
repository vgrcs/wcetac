(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRArithmetic LRService LRHistory LRSemantics
  LRStateDomain LRAbstraction LRHistoryEmbedding.
Import ListNotations.
Local Open Scope Q_scope.

(* A coherent completed-packet history: the boundary arrival at one extends
   the first virtual busy period; arrival four starts a new period. *)
Definition embedding_r0 := LRHistoryRequest 0 1 1.
Definition embedding_r1 := LRHistoryRequest 1 1 2.
Definition embedding_r4 := LRHistoryRequest 4 1 5.
Definition embedding_requests := [embedding_r0; embedding_r1; embedding_r4].
Definition embedding_period0 := LRHistoryPeriod 0 [embedding_r0; embedding_r1].
Definition embedding_period4 := LRHistoryPeriod 4 [embedding_r4].

Example embedding_partition_is_computed :
  lr_history_partition 1 embedding_requests = [embedding_period0; embedding_period4].
Proof. reflexivity. Qed.

Lemma embedding_requests_positive : lr_history_positive embedding_requests.
Proof. repeat constructor. Qed.

Lemma embedding_requests_fifo : lr_history_fifo embedding_requests.
Proof.
  intros before r after Hsplit later Hin.
  destruct before as [|a [|b [|c tail]]]; simpl in Hsplit; inversion Hsplit; subst;
    simpl in Hin; try contradiction.
  - destruct Hin as [<-|[<-|[]]]; apply Qle_bool_iff; reflexivity.
  - destruct Hin as [<-|[]]; apply Qle_bool_iff; reflexivity.
  - destruct tail; discriminate.
Qed.

Lemma embedding_period0_service : lr_period_service 1 1 embedding_period0.
Proof.
  change (forall time, 0 <= time -> time <= Qmax 1 (Qmax 2 0) ->
    Qmax 0 (1 * (time - 0 - 1)) <=
      (if Qle_bool 1 time then 1 else 0) +
      ((if Qle_bool 2 time then 1 else 0) + 0)).
  intros time Hbase Hlast. change (time <= 2) in Hlast.
  destruct (Qle_bool 1 time) eqn:Hone.
  - apply Qle_bool_iff in Hone. rewrite Q.max_r by lra.
    destruct (Qle_bool 2 time); lra.
  - assert (Htime : time < 1).
    { destruct (Qlt_le_dec time 1); [assumption|].
      assert (Qle_bool 1 time = true) by (apply Qle_bool_iff; assumption). congruence. }
    rewrite Q.max_l by lra. destruct (Qle_bool 2 time); lra.
Qed.

Lemma embedding_period4_service : lr_period_service 1 1 embedding_period4.
Proof.
  change (forall time, 4 <= time -> time <= Qmax 5 0 ->
    Qmax 0 (1 * (time - 4 - 1)) <= (if Qle_bool 5 time then 1 else 0) + 0).
  intros time Hbase Hlast. change (time <= 5) in Hlast.
  rewrite Q.max_l by lra. destruct (Qle_bool 5 time); lra.
Qed.

Lemma embedding_periods_service : forall p,
  In p (lr_history_partition 1 embedding_requests) -> lr_period_service 1 1 p.
Proof.
  rewrite embedding_partition_is_computed. intros p [<-|[<-|[]]].
  - exact embedding_period0_service.
  - exact embedding_period4_service.
Qed.

Example embedding_first_request_from_history :
  lr_service_step 1 1 (LRServiceRequest 1)
    (lr_history_request_before 1 1 [] embedding_r0)
    (lr_history_request_after 1 1 [] embedding_r0).
Proof.
  eapply lr_history_request_service_step with
    (r:=embedding_r0) (before:=[]) (requests:=embedding_requests) (after:=[embedding_r1;embedding_r4]);
    try reflexivity; try (vm_compute; easy).
  - exact embedding_requests_positive.
  - exact embedding_requests_fifo.
  - exact embedding_periods_service.
Qed.

Example embedding_continued_request_from_history :
  lr_service_step 1 1 (LRServiceRequest 1)
    (lr_history_request_before 1 1 [embedding_r0] embedding_r1)
    (lr_history_request_after 1 1 [embedding_r0] embedding_r1).
Proof.
  eapply lr_history_request_service_step with
    (r:=embedding_r1) (before:=[embedding_r0]) (requests:=embedding_requests) (after:=[embedding_r4]);
    try reflexivity; try (vm_compute; easy).
  - exact embedding_requests_positive.
  - exact embedding_requests_fifo.
  - exact embedding_periods_service.
Qed.

Example embedding_reset_request_from_history :
  lr_service_step 1 1 (LRServiceRequest 1)
    (lr_history_request_before 1 1 [embedding_r0;embedding_r1] embedding_r4)
    (lr_history_request_after 1 1 [embedding_r0;embedding_r1] embedding_r4).
Proof.
  eapply lr_history_request_service_step with
    (r:=embedding_r4) (before:=[embedding_r0;embedding_r1]) (requests:=embedding_requests) (after:=[]);
    try reflexivity; try (vm_compute; easy).
  - exact embedding_requests_positive.
  - exact embedding_requests_fifo.
  - exact embedding_periods_service.
Qed.

Example embedding_history_keeps_current_prefix :
  lr_busy_base (lr_service_block
    (lr_history_request_after 1 1 [embedding_r0] embedding_r1)) == 0 /\
  lr_busy_work (lr_service_block
    (lr_history_request_after 1 1 [embedding_r0] embedding_r1)) == 2 /\
  lr_service_envelope 1 1
    (lr_history_request_after 1 1 [embedding_r0] embedding_r1) == 3.
Proof. repeat split; reflexivity. Qed.

Example embedding_history_resets_after_gap :
  lr_busy_base (lr_service_block
    (lr_history_request_after 1 1 [embedding_r0;embedding_r1] embedding_r4)) == 4 /\
  lr_busy_work (lr_service_block
    (lr_history_request_after 1 1 [embedding_r0;embedding_r1] embedding_r4)) == 1 /\
  lr_service_envelope 1 1
    (lr_history_request_after 1 1 [embedding_r0;embedding_r1] embedding_r4) == 6.
Proof. repeat split; reflexivity. Qed.

Example embedding_history_abstract_step_nonleast :
  lr_embedding_gamma 1 1
    (lr_abstract_event 1 1 (LRServiceRequest 1) (lr_pair_principal (2,4)))
    (lr_history_request_after 1 1 [embedding_r0] embedding_r1).
Proof.
  eapply lr_history_request_embedding with
    (r:=embedding_r1) (before:=[embedding_r0]) (requests:=embedding_requests) (after:=[embedding_r4]);
    try reflexivity; try (vm_compute; easy).
  - exact embedding_requests_positive.
  - exact embedding_requests_fifo.
  - exact embedding_periods_service.
  - apply lr_embedding_gamma_principal. split; apply Qle_bool_iff; reflexivity.
Qed.

(* Theta zero and first arrival zero select the arithmetic sentinel's
   continuation branch, yet its base/work represent the new singleton. *)
Example embedding_zero_latency_sentinel :
  lr_busy_base (lr_service_block (lr_history_request_after 0 1 [] embedding_r0)) == 0 /\
  lr_busy_work (lr_service_block (lr_history_request_after 0 1 [] embedding_r0)) == 1.
Proof. split; reflexivity. Qed.

Print Assumptions embedding_first_request_from_history.
Print Assumptions embedding_continued_request_from_history.
Print Assumptions embedding_reset_request_from_history.
Print Assumptions embedding_history_abstract_step_nonleast.
