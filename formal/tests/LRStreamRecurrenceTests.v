(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRPendingEvents
  LRPendingOwnership LRPendingStreams LRPendingWork LRDepartureIdentity
  LRSemantics LRStateDomain LRAbstraction LRStreamRecurrence LRPendingStreamsTests.
Import ListNotations.
Local Open Scope Q_scope.

Definition sr_first := LRPendingRequest 3 99 0 1.
Definition sr_tie := LRPendingRequest 4 123 (1#2) 1.
Definition sr_restart := LRPendingRequest 5 3 2 1.

Example sr_empty_envelope_zero : lr_pending_prefix_envelope (1#2) 2 [] == 0.
Proof. reflexivity. Qed.
Example sr_first_envelope_one : lr_pending_prefix_envelope (1#2) 2 [sr_first] == 1.
Proof. reflexivity. Qed.
Example sr_tied_arrival_extends_envelope :
  lr_pending_prefix_envelope (1#2) 2 [sr_first;sr_tie] == 3#2.
Proof. reflexivity. Qed.
Example sr_gap_restarts_from_new_arrival :
  lr_pending_prefix_envelope (1#2) 2 [sr_first;sr_tie;sr_restart] == 3.
Proof. reflexivity. Qed.
Example sr_first_recurrence_uses_zero_previous :
  lr_pending_prefix_envelope (1#2) 2 [sr_first] == lr_finish (1#2) 2 0 0 1.
Proof. apply (lr_pending_prefix_recurrence (1#2) 2 [] sr_first); simpl; lra. Qed.
Example sr_tie_recurrence_uses_previous_envelope :
  lr_pending_prefix_envelope (1#2) 2 [sr_first;sr_tie] == lr_finish (1#2) 2 (1#2) 1 1.
Proof.
  pose proof (lr_pending_prefix_recurrence (1#2) 2 [sr_first] sr_tie ltac:(lra) ltac:(simpl;lra)).
  exact H.
Qed.
Example sr_zero_latency_zero_arrival_sentinel :
  lr_busy_base (lr_busy_extend 2 (lr_pending_active_block 0 lr_pending_partition_empty) 0 1) == 0 /\
  lr_busy_work (lr_busy_extend 2 (lr_pending_active_block 0 lr_pending_partition_empty) 0 1) == 1.
Proof. split; reflexivity. Qed.
Example sr_nonzero_latency_empty_sentinel :
  lr_busy_deadline (1#2) 2 (lr_pending_active_block (1#2) lr_pending_partition_empty) == 0.
Proof. reflexivity. Qed.
Example sr_equivalent_rational_arrivals_have_equal_deadline :
  lr_pending_prefix_envelope (1#2) 2 [sr_first;LRPendingRequest 4 0 (2#4) 1] ==
  lr_pending_prefix_envelope (1#2) 2 [sr_first;sr_tie].
Proof. reflexivity. Qed.

Example sr_negative_first_arrival_needs_clock_origin_adapter :
  ~ (lr_pending_prefix_envelope 0 1 [LRPendingRequest 0 0 (-2) 1] ==
     lr_finish 0 1 (-2) 0 1).
Proof. vm_compute; discriminate. Qed.

Definition sr_unit_block := {| lr_busy_base := 0; lr_busy_work := 1 |}.
Example sr_saturated_service_satisfies_pending :
  lr_pending_service 0 1 sr_unit_block (fun _ => 1).
Proof. intros t Hb Hw; simpl in Hw; lra. Qed.
Example sr_bounded_horizon_follows_from_pending :
  lr_server_service 0 1 0 1 (fun _ => 1).
Proof.
  apply (lr_pending_service_completed_horizon 0 1 sr_unit_block (fun _ => 1) 1).
  - lra.
  - cbv; easy.
  - cbv; easy.
  - exact sr_saturated_service_satisfies_pending.
Qed.
Example sr_pending_does_not_imply_unbounded_service_curve :
  ~ lr_server_service 0 1 0 2 (fun _ => 1).
Proof. intros H; specialize (H 2 ltac:(lra) ltac:(lra)). vm_compute in H; easy. Qed.

Example sr_partition_and_extended_work_match_without_finish theta rho before request :
  0 <= theta -> 0 <= lr_pending_arrival request ->
  lr_busy_base (lr_busy_extend rho (lr_pending_active_block theta (lr_stream_selected_state rho before))
    (lr_pending_arrival request) (lr_pending_size request)) ==
    lr_busy_base (lr_pending_step_block rho (lr_stream_selected_state rho before) request) /\
  lr_busy_work (lr_busy_extend rho (lr_pending_active_block theta (lr_stream_selected_state rho before))
    (lr_pending_arrival request) (lr_pending_size request)) ==
    lr_busy_work (lr_pending_step_block rho (lr_stream_selected_state rho before) request).
Proof. apply lr_pending_extended_block. Qed.

Lemma sr_departures_unique : lr_departure_ids_unique ps_departures.
Proof.
  intros time. unfold ps_departures, ps_two_prefix.
  destruct (Qle_bool (1#2) time), (Qle_bool 1 time);
    repeat constructor; simpl; intuition discriminate.
Qed.
Lemma sr_first_computed_contract : lr_pending_service (1#2) 2
    (lr_pending_step_block 2 (lr_stream_selected_state 2 []) ps_first)
    (lr_stream_service 2 ps_arrivals ps_departures (lr_stream_selected_owner 2 [] ps_first)).
Proof.
  rewrite <- lr_stream_selected_block_is_step.
  - exact ps_first_pending_contract.
  - apply (lr_stream_selection_stable_prefix ps_arrivals); [exact ps_arrivals_stable_ids|exact ps_first_selected].
Qed.
Lemma sr_second_computed_contract : lr_pending_service (1#2) 2
    (lr_pending_step_block 2 (lr_stream_selected_state 2 [ps_first]) ps_second)
    (lr_stream_service 2 ps_arrivals ps_departures (lr_stream_selected_owner 2 [ps_first] ps_second)).
Proof.
  rewrite <- lr_stream_selected_block_is_step.
  - exact ps_second_pending_contract.
  - apply (lr_stream_selection_stable_prefix ps_arrivals); [exact ps_arrivals_stable_ids|exact ps_second_selected].
Qed.

(* These are service-stream examples. The second arrival precedes the first
   unit-round machine clock, so they are not claimed to be a blocking machine
   execution. The operational arrival/clock connection is a separate proof. *)
Example sr_stream_departure_at_recurrence_deadline :
  exists departure, In departure (ps_departures
    (lr_finish (1#2) 2 (lr_pending_arrival ps_second)
      (lr_pending_prefix_envelope (1#2) 2 [ps_first]) (lr_pending_size ps_second))) /\
    lr_departure_id departure = lr_pending_id ps_second /\
    lr_pending_arrival ps_second <= lr_departure_time departure /\
    lr_departure_time departure <= lr_finish (1#2) 2 (lr_pending_arrival ps_second)
      (lr_pending_prefix_envelope (1#2) 2 [ps_first]) (lr_pending_size ps_second).
Proof.
  apply (lr_stream_pending_recurrence_departure (1#2) 2 ps_arrivals ps_departures [ps_first] ps_second);
    try (simpl; lra).
  - exact ps_arrivals_coherent.
  - exact ps_arrivals_positive.
  - exact ps_arrivals_stable_ids.
  - exact ps_departures_fifo.
  - exact ps_second_selected.
  - exact ps_departures_causal.
  - exact ps_departures_coherent.
  - exact sr_second_computed_contract.
Qed.

Example sr_observed_first_departure_gives_service_step :
  lr_service_step (1#2) 2 (LRServiceRequest (lr_pending_size ps_first))
    (lr_stream_request_before (1#2) 2 [] ps_first)
    (lr_stream_request_after (1#2) 2 [] ps_first ps_first_departure).
Proof.
  eapply lr_stream_observed_departure_step with
    (arrivals := ps_arrivals) (departures := ps_departures) (observation := 1);
    try (simpl; lra).
  - exact ps_arrivals_coherent.
  - exact ps_arrivals_positive.
  - exact ps_arrivals_stable_ids.
  - exact ps_departures_fifo.
  - exact ps_first_selected.
  - exact ps_departures_causal.
  - exact ps_departures_coherent.
  - exact sr_departures_unique.
  - exact sr_first_computed_contract.
  - simpl; auto.
  - reflexivity.
Qed.

Example sr_observed_second_departure_gives_service_step :
  lr_service_step (1#2) 2 (LRServiceRequest (lr_pending_size ps_second))
    (lr_stream_request_before (1#2) 2 [ps_first] ps_second)
    (lr_stream_request_after (1#2) 2 [ps_first] ps_second ps_second_departure).
Proof.
  eapply lr_stream_observed_departure_step with
    (arrivals := ps_arrivals) (departures := ps_departures) (observation := 2);
    try (simpl; lra).
  - exact ps_arrivals_coherent.
  - exact ps_arrivals_positive.
  - exact ps_arrivals_stable_ids.
  - exact ps_departures_fifo.
  - exact ps_second_selected.
  - exact ps_departures_causal.
  - exact ps_departures_coherent.
  - exact sr_departures_unique.
  - exact sr_second_computed_contract.
  - simpl; auto.
  - reflexivity.
Qed.

Example sr_nonleast_incoming_annotation_covers_observed_departure :
  lr_embedding_gamma (1#2) 2
    (lr_abstract_event (1#2) 2 (LRServiceRequest (lr_pending_size ps_second))
      (lr_pair_principal (4, 5)))
    (lr_stream_request_after (1#2) 2 [ps_first] ps_second ps_second_departure).
Proof.
  eapply lr_stream_observed_embedding with
    (arrivals := ps_arrivals) (departures := ps_departures) (observation := 2);
    try (simpl; lra).
  - exact ps_arrivals_coherent.
  - exact ps_arrivals_positive.
  - exact ps_arrivals_stable_ids.
  - exact ps_departures_fifo.
  - exact ps_second_selected.
  - exact ps_departures_causal.
  - exact ps_departures_coherent.
  - exact sr_departures_unique.
  - exact sr_second_computed_contract.
  - simpl; auto.
  - reflexivity.
  - apply lr_embedding_gamma_principal. split; vm_compute; easy.
Qed.

Example sr_post_envelope_is_partition_recurrence :
  lr_service_envelope (1#2) 2
    (lr_stream_request_after (1#2) 2 [ps_first] ps_second ps_second_departure) ==
    lr_pending_prefix_envelope (1#2) 2 [ps_first;ps_second].
Proof. apply lr_stream_request_after_envelope; simpl; lra. Qed.

Example sr_service_fixture_does_not_claim_sequential_machine_alignment :
  ~ (lr_service_clock (lr_stream_request_after (1#2) 2 [] ps_first ps_first_departure) ==
     lr_service_clock (lr_stream_request_before (1#2) 2 [ps_first] ps_second)).
Proof. vm_compute; discriminate. Qed.

Print Assumptions sr_stream_departure_at_recurrence_deadline.
Print Assumptions sr_observed_first_departure_gives_service_step.
Print Assumptions sr_observed_second_departure_gives_service_step.
Print Assumptions sr_nonleast_incoming_annotation_covers_observed_departure.
