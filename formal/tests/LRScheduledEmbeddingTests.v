(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRArithmetic LRService LRHistory LRSemantics
  LRStateDomain LRAbstraction LRHistoryEmbedding LRScheduledEmbedding
  LRHistoryEmbeddingTests.
Import ListNotations.
Local Open Scope Q_scope.

(* Reuse the independently proved FIFO and per-period service facts for this
   same immutable history.  Explicit idle rounds align its third arrival. *)
Definition embedding_schedule :=
  [LRScheduledRequest 0 embedding_r0;
   LRScheduledRequest 0 embedding_r1;
   LRScheduledRequest 2 embedding_r4].
Example scheduled_history_immutable :
  lr_scheduled_requests embedding_schedule = embedding_requests.
Proof. reflexivity. Qed.
Example scheduled_clock_alignment : lr_scheduled_aligned 0 embedding_schedule.
Proof. repeat split; reflexivity. Qed.
Example scheduled_events_are_idle_and_request :
  lr_scheduled_events embedding_schedule =
    [LRServiceRequest 1;LRServiceRequest 1;LRServiceIdle;LRServiceIdle;LRServiceRequest 1].
Proof. reflexivity. Qed.

Example scheduled_collecting_coverage :
  lr_embedding_gamma 1 1
    (lr_abstract_run 1 1 (lr_scheduled_events embedding_schedule) (lr_pair_principal (0,0)))
    (lr_history_boundary 1 1 embedding_requests (lr_scheduled_final_clock 0 embedding_schedule)).
Proof.
  change (lr_embedding_gamma 1 1
    (lr_abstract_run 1 1 (lr_scheduled_events embedding_schedule) (lr_pair_principal (0,0)))
    (lr_history_boundary 1 1 (lr_scheduled_requests embedding_schedule)
      (lr_scheduled_final_clock 0 embedding_schedule))).
  apply lr_scheduled_embedding_initial.
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - exact embedding_requests_positive.
  - exact embedding_requests_fifo.
  - exact embedding_periods_service.
  - exact scheduled_clock_alignment.
Qed.

Example scheduled_computed_actual_bound :
  lr_scheduled_final_clock 0 embedding_schedule <= 8 /\
  lr_history_envelope 1 1 embedding_requests <= 8.
Proof.
  exact (lr_scheduled_computed_bound 1 1 embedding_schedule
    ltac:(apply Qle_bool_iff; reflexivity) ltac:(vm_compute; reflexivity)
    embedding_requests_positive embedding_requests_fifo embedding_periods_service
    scheduled_clock_alignment).
Qed.
Example scheduled_actual_and_abstract_clocks_differ :
  lr_scheduled_final_clock 0 embedding_schedule == 5 /\
  lr_observation_run 1 1 (lr_scheduled_events embedding_schedule) 0 0 = (8,8).
Proof. split; reflexivity. Qed.

Example scheduled_missing_idle_gap_does_not_align :
  ~ lr_scheduled_aligned 0
    [LRScheduledRequest 0 embedding_r0;
     LRScheduledRequest 0 embedding_r1;
     LRScheduledRequest 0 embedding_r4].
Proof.
  intros [_ [_ [Hwrong _]]]. change ((4:Q) == 2) in Hwrong. discriminate.
Qed.

Example scheduled_idle_prefix_keeps_history :
  lr_service_run 1 1 (repeat LRServiceIdle 3)
    (lr_history_boundary 1 1 [embedding_r0;embedding_r1] 2)
    (lr_history_boundary 1 1 [embedding_r0;embedding_r1] 5).
Proof. apply lr_scheduled_idle_run. Qed.

Example scheduled_empty_coverage theta rho :
  0 <= theta -> 0 < rho ->
  lr_embedding_gamma theta rho
    (lr_abstract_run theta rho (lr_scheduled_events []) (lr_pair_principal (0,0)))
    (lr_history_boundary theta rho [] (lr_scheduled_final_clock 0 [])).
Proof.
  intros Htheta Hrate. change (lr_embedding_gamma theta rho
    (lr_pair_principal (0,0)) (lr_service_initial theta)).
  apply lr_embedding_initial.
Qed.

Example scheduled_fraction_encoding_alignment :
  lr_scheduled_aligned 0
    [LRScheduledRequest 0 embedding_r0;
     LRScheduledRequest 0 (LRHistoryRequest (2#2) (1#2) (3#2))].
Proof. repeat split; reflexivity. Qed.
Example scheduled_gap_is_mathematical_integer :
  lr_idle_clock 3 (1#2) == 7#2.
Proof. reflexivity. Qed.

Print Assumptions scheduled_collecting_coverage.
Print Assumptions scheduled_computed_actual_bound.
Print Assumptions scheduled_idle_prefix_keeps_history.
