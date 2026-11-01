(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List QArith Lqa Lia.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRPendingOwnership
  LRPendingStreams LRRoundHistory MachineRequestTrace.
Import ListNotations.
Local Open Scope Q_scope.

Definition mt_first := LRPendingRequest 1 99 0 1.
Definition mt_second := LRPendingRequest 2 88 1 1.
Definition mt_history := [mt_first;mt_second].
Definition mt_service : lr_service_state :=
  {| lr_service_clock := 2; lr_service_block := {| lr_busy_base := 0; lr_busy_work := 2 |} |}.

Example mt_early_observation_is_empty : machine_request_observation mt_history (-1) = [].
Proof. reflexivity. Qed.
Example mt_intermediate_observation_has_only_first :
  machine_request_observation mt_history (1#2) = [mt_first].
Proof. reflexivity. Qed.
Example mt_arrival_endpoint_is_included : machine_request_observation mt_history 1 = mt_history.
Proof. reflexivity. Qed.
Example mt_future_head_stops_observation : machine_request_observation [mt_second;mt_first] (1#2) = [].
Proof. reflexivity. Qed.
Example mt_coherence_does_not_assume_arrival_sorting :
  lr_arrival_prefix_coherent (machine_request_observation [mt_second;mt_first]).
Proof. apply machine_request_observation_coherent. Qed.
Example mt_pending_request_selection_is_constructed :
  lr_stream_selection
    (machine_request_observation (mt_history ++ [lr_round_request 3 1 mt_service]))
    mt_history (lr_round_request 3 1 mt_service).
Proof. apply machine_request_selection; repeat constructor; simpl; lra. Qed.
Example mt_generated_request_id_remains_unique :
  lr_event_stable_ids (mt_history ++ [lr_round_request 3 1 mt_service]).
Proof.
  apply machine_request_fresh.
  - repeat constructor; simpl; intuition discriminate.
  - repeat constructor; simpl; lia.
Qed.
Example mt_observation_inherits_fresh_ids :
  lr_stream_stable_ids (machine_request_observation (mt_history ++ [lr_round_request 3 1 mt_service])).
Proof. apply machine_request_observation_stable_ids, mt_generated_request_id_remains_unique. Qed.
Example mt_cannot_select_a_future_prefix_member :
  ~ lr_stream_selection (machine_request_observation [mt_second;mt_first]) [mt_second] mt_first.
Proof. intros [after Hselection]. discriminate Hselection. Qed.
Example mt_duplicate_request_id_is_not_fresh :
  ~ lr_event_stable_ids (mt_history ++ [lr_round_request 1 1 mt_service]).
Proof. intros Hids. inversion Hids as [|? ? Hfresh _]; subst. apply Hfresh; simpl; auto. Qed.

Definition mt_second_departure := LRDepartureEvent 2 1.
Definition mt_first_departure := LRDepartureEvent 1 2.
Definition mt_reversed_departures time :=
  if Qle_bool 2 time then [mt_second_departure;mt_first_departure]
  else if Qle_bool 1 time then [mt_second_departure] else [].

Example mt_completed_by_current_clock_does_not_prove_prior_fifo :
  (forall request, In request mt_history -> lr_event_completed_by mt_reversed_departures request 3) /\
  ~ lr_event_fifo mt_history mt_reversed_departures.
Proof.
  split.
  - intros request [<-|[<-|[]]].
    + exists mt_first_departure. split; [simpl; auto|]. split; [reflexivity|simpl; lra].
    + exists mt_second_departure. split; [simpl; auto|]. split; [reflexivity|simpl; lra].
  - intros Hfifo. pose proof (Hfifo [] mt_first [mt_second] eq_refl mt_second ltac:(simpl; auto) 1 eq_refl)
      as Hbad. discriminate Hbad.
Qed.

Example mt_owner_annotations_do_not_use_input_owner_fields :
  map lr_pending_owner (lr_pending_catalogue 1 mt_history) = [1;1]%nat.
Proof. reflexivity. Qed.

Definition mt_delayed_publication time :=
  if Qle_bool 2 time then [mt_second_departure] else [].

Example mt_prefix_coherence_does_not_give_timely_visibility :
  lr_departure_prefix_coherent mt_delayed_publication /\
  ~ machine_departures_visible mt_delayed_publication.
Proof.
  split.
  - intros earlier later Htime. unfold mt_delayed_publication.
    destruct (Qle_bool 2 earlier) eqn:He, (Qle_bool 2 later) eqn:Hl.
    + exists []; reflexivity.
    + apply Qle_bool_iff in He.
      assert (Htrue : Qle_bool 2 later = true) by (apply Qle_bool_iff; lra). congruence.
    + exists [mt_second_departure]; reflexivity.
    + exists []; reflexivity.
  - intros Hvisible. specialize (Hvisible 2 mt_second_departure ltac:(simpl; auto)).
    contradiction Hvisible.
Qed.

Example mt_timestamp_query_supplies_visibility :
  machine_departures_visible (machine_departure_observation [mt_second_departure;mt_first_departure]).
Proof. apply machine_departure_observation_visible. Qed.

Print Assumptions mt_pending_request_selection_is_constructed.
Print Assumptions mt_generated_request_id_remains_unique.
Print Assumptions mt_completed_by_current_clock_does_not_prove_prior_fifo.
