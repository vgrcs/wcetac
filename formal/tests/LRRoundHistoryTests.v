(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List QArith Qminmax Lqa Lia.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRSemantics LRPendingEvents LRPendingOwnership
  LRPendingStreams LRDepartureIdentity LRStreamRecurrence LRRoundHistory.
Import ListNotations.
Local Open Scope Q_scope.

Definition rh_history := [LRPendingRequest 4 123 0 3].
Definition rh_service : lr_service_state :=
  {| lr_service_clock := 1;
     lr_service_block := {| lr_busy_base := 0#7; lr_busy_work := 6#2 |} |}.

Example rh_unreduced_components_match : lr_round_history_matches 5 1 rh_history rh_service.
Proof. split; [cbv; easy|split; reflexivity]. Qed.

Example rh_matches_need_not_dominate_prior_envelope :
  lr_service_clock rh_service < lr_service_envelope 5 1 rh_service.
Proof. vm_compute; reflexivity. Qed.

Example rh_idle_keeps_prior_history :
  lr_round_history_matches 5 1 rh_history
    {| lr_service_clock := 2; lr_service_block := lr_service_block rh_service |}.
Proof. apply (lr_round_history_idle 5 1 rh_history rh_service), rh_unreduced_components_match. Qed.

Example rh_request_uses_incoming_clock :
  lr_pending_arrival (lr_round_request 8 2 rh_service) = lr_service_clock rh_service.
Proof. reflexivity. Qed.

Example rh_request_does_not_use_prior_envelope :
  ~ (lr_pending_arrival (lr_round_request 8 2 rh_service) == lr_service_envelope 5 1 rh_service).
Proof. vm_compute; discriminate. Qed.

Example rh_resume_keeps_unreduced_history :
  lr_round_history_matches 5 1 (rh_history ++ [lr_round_request 8 2 rh_service])
    (lr_round_after 1 rh_service (lr_round_request 8 2 rh_service) (LRDepartureEvent 8 2)).
Proof. apply lr_round_history_after; [lra|apply rh_unreduced_components_match|reflexivity]. Qed.

Example rh_zero_time_sync_preserves_history :
  lr_round_history_matches 5 1 rh_history
    {| lr_service_clock := 1; lr_service_block := {| lr_busy_base := 0; lr_busy_work := 3 |} |}.
Proof.
  eapply lr_round_history_sync with (before := rh_service).
  - reflexivity.
  - split; reflexivity.
  - exact rh_unreduced_components_match.
Qed.

Example rh_different_work_is_not_admitted :
  ~ lr_round_history_matches 5 1 rh_history
    {| lr_service_clock := 1; lr_service_block := {| lr_busy_base := 0; lr_busy_work := 2 |} |}.
Proof. intros [_ [_ Hwork]]. vm_compute in Hwork; discriminate. Qed.

Example rh_equivalent_tied_boundaries_extend_together :
  lr_round_block_equiv
    (lr_busy_extend 2 {| lr_busy_base := 0#7; lr_busy_work := 2#2 |} (1#2) 1)
    (lr_busy_extend 2 {| lr_busy_base := 0; lr_busy_work := 1 |} (1#2) 1).
Proof. apply lr_round_busy_extend_equiv; split; reflexivity. Qed.

Definition rh_initial : lr_service_state :=
  {| lr_service_clock := 0; lr_service_block := {| lr_busy_base := -2#2; lr_busy_work := 0#3 |} |}.
Definition rh_request := lr_round_request 29 1 rh_initial.
Definition rh_departure := LRDepartureEvent 29 1.
Definition rh_single_prefix {A : Type} (item : A) start time :=
  if Qle_bool start time then [item] else [].
Definition rh_arrivals := rh_single_prefix rh_request 0.
Definition rh_departures := rh_single_prefix rh_departure 1.

Lemma rh_single_prefix_coherent {A : Type} (item : A) start earlier later :
  earlier <= later -> exists suffix,
    rh_single_prefix item start later = rh_single_prefix item start earlier ++ suffix.
Proof.
  intros Htime. unfold rh_single_prefix.
  destruct (Qle_bool start earlier) eqn:He, (Qle_bool start later) eqn:Hl.
  - exists []; reflexivity.
  - apply Qle_bool_iff in He.
    assert (Htrue : Qle_bool start later = true) by (apply Qle_bool_iff; lra). congruence.
  - exists [item]; reflexivity.
  - exists []; reflexivity.
Qed.

Lemma rh_arrivals_coherent : lr_arrival_prefix_coherent rh_arrivals.
Proof. intros earlier later H; apply rh_single_prefix_coherent; exact H. Qed.
Lemma rh_departures_coherent : lr_departure_prefix_coherent rh_departures.
Proof. intros earlier later H; apply rh_single_prefix_coherent; exact H. Qed.
Lemma rh_arrivals_positive : lr_stream_positive rh_arrivals.
Proof. intros time. unfold rh_arrivals,rh_single_prefix.
  destruct (Qle_bool 0 time); repeat constructor; simpl; lra. Qed.
Lemma rh_arrivals_unique : lr_stream_stable_ids rh_arrivals.
Proof. intros time. unfold lr_event_stable_ids,rh_arrivals,rh_single_prefix.
  destruct (Qle_bool 0 time); simpl; repeat constructor; simpl; tauto. Qed.
Lemma rh_departures_unique : lr_departure_ids_unique rh_departures.
Proof. intros time. unfold rh_departures,rh_single_prefix.
  destruct (Qle_bool 1 time); simpl; repeat constructor; simpl; tauto. Qed.
Lemma rh_selected : lr_stream_selection rh_arrivals [] rh_request.
Proof. exists []; reflexivity. Qed.

Lemma rh_departures_causal : lr_stream_departures_causal rh_arrivals rh_departures.
Proof.
  intros horizon request Hin time departure Hdeparture Hid.
  unfold rh_arrivals,rh_departures,rh_single_prefix in *.
  destruct (Qle_bool 0 horizon), (Qle_bool 1 time); simpl in *; try contradiction.
  destruct Hin as [<-|[]]. destruct Hdeparture as [<-|[]]. simpl; lra.
Qed.

Lemma rh_departures_fifo : lr_stream_fifo 1 rh_arrivals rh_departures.
Proof.
  intros horizon owner before request after Hsplit later Hin time Hcomplete.
  assert (Hlength : (length (lr_event_owner_requests owner (lr_stream_catalogue 1 rh_arrivals horizon)) <= 1)%nat).
  { unfold lr_stream_catalogue,rh_arrivals,rh_single_prefix.
    destruct (Qle_bool 0 horizon); [|simpl; lia].
    change (length (if Nat.eqb 29 owner then [lr_pending_assign_owner 29 rh_request] else []) <= 1)%nat.
    destruct (Nat.eqb 29 owner); simpl; lia. }
  rewrite Hsplit,length_app in Hlength; simpl in Hlength.
  assert (Hempty : length after = 0%nat) by lia.
  apply length_zero_iff_nil in Hempty; subst after; contradiction.
Qed.

Lemma rh_no_departure_before_one time : time < 1 ->
  lr_stream_service 1 rh_arrivals rh_departures 29 time == 0.
Proof.
  intros Htime. assert (Hfalse : Qle_bool 1 time = false).
  { destruct (Qle_bool 1 time) eqn:H; [apply Qle_bool_iff in H; lra|reflexivity]. }
  unfold lr_stream_service,lr_stream_catalogue,rh_arrivals,rh_single_prefix,lr_event_owner_service.
  destruct (Qle_bool 0 time); simpl; [|reflexivity].
  unfold lr_event_completed,rh_departures,rh_single_prefix. rewrite Hfalse; reflexivity.
Qed.

Lemma rh_completed_service_from_one time : 1 <= time ->
  lr_stream_service 1 rh_arrivals rh_departures 29 time == 1.
Proof.
  intros Htime. assert (Harrival : Qle_bool 0 time = true) by (apply Qle_bool_iff; lra).
  assert (Hdeparture : Qle_bool 1 time = true) by (apply Qle_bool_iff; exact Htime).
  unfold lr_stream_service,lr_stream_catalogue,rh_arrivals,rh_single_prefix,lr_event_owner_service.
  rewrite Harrival. simpl.
  unfold lr_event_completed,rh_departures,rh_single_prefix. rewrite Hdeparture; simpl.
  rewrite Hdeparture; reflexivity.
Qed.

Lemma rh_pending_contract : lr_pending_service 1 1
  (lr_pending_step_block 1 (lr_stream_selected_state 1 []) rh_request)
  (lr_stream_service 1 rh_arrivals rh_departures (lr_stream_selected_owner 1 [] rh_request)).
Proof.
  intros time Hbase Hpending. change (0 <= time) in Hbase.
  change (lr_stream_service 1 rh_arrivals rh_departures 29 time < 1 + 0) in Hpending.
  change (Qmax 0 (1 * (time - 0 - 1)) <= lr_stream_service 1 rh_arrivals rh_departures 29 time).
  destruct (Qlt_le_dec time 1) as [Hbefore|Hafter].
  - rewrite rh_no_departure_before_one by exact Hbefore. apply lr_qmax_upper; lra.
  - rewrite rh_completed_service_from_one in Hpending by exact Hafter; lra.
Qed.

Example rh_observed_actual_departure_resumes_unreduced_state :
  lr_service_step 1 1 (LRServiceRequest 1) rh_initial
    (lr_round_after 1 rh_initial rh_request rh_departure) /\
  lr_round_history_matches 1 1 [rh_request] (lr_round_after 1 rh_initial rh_request rh_departure).
Proof.
  apply (lr_round_observed_departure_resume 1 1 rh_arrivals rh_departures [] rh_initial 29 1 2 rh_departure).
  - lra.
  - lra.
  - split; [cbv; easy|split; reflexivity].
  - exact rh_arrivals_coherent.
  - exact rh_arrivals_positive.
  - exact rh_arrivals_unique.
  - exact rh_departures_fifo.
  - exact rh_selected.
  - exact rh_departures_causal.
  - exact rh_departures_coherent.
  - exact rh_departures_unique.
  - exact rh_pending_contract.
  - simpl; auto.
  - reflexivity.
Qed.

Example rh_progress_produces_an_actual_event :
  exists departure, In departure (rh_departures 2) /\
    lr_departure_id departure = 29%nat /\
    0 <= lr_departure_time departure /\ lr_departure_time departure <= 2 /\
    lr_service_clock (lr_round_after 1 rh_initial rh_request departure) <= Qmax 1 2 /\
    lr_service_step 1 1 (LRServiceRequest 1) rh_initial (lr_round_after 1 rh_initial rh_request departure) /\
    lr_round_history_matches 1 1 [rh_request] (lr_round_after 1 rh_initial rh_request departure).
Proof.
  apply (lr_round_pending_progress 1 1 rh_arrivals rh_departures [] rh_initial 29 1).
  - lra.
  - lra.
  - split; [cbv; easy|split; reflexivity].
  - exact rh_arrivals_coherent.
  - exact rh_arrivals_positive.
  - exact rh_arrivals_unique.
  - exact rh_departures_fifo.
  - exact rh_selected.
  - exact rh_departures_causal.
  - exact rh_departures_coherent.
  - exact rh_departures_unique.
  - exact rh_pending_contract.
Qed.

Print Assumptions rh_observed_actual_departure_resumes_unreduced_state.
Print Assumptions rh_progress_produces_an_actual_event.
