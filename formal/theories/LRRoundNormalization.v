(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Common-clock transport of the computed virtual-period partition and its
   machine-history interpretation. The initial empty-history sentinel carries
   an explicit origin; the legacy zero-origin relation is not shift invariant.
   Historical arrivals may be negative in translated coordinates. No request
   or departure is fabricated and no reachability hypothesis is required. *)
From Stdlib Require Import List Bool QArith Qminmax Lqa.
From WcetProof Require Import LRService LRSemantics LRPendingEvents
  LRPendingOwnership LRPendingStreams LRStreamRecurrence LRRoundHistory
  LRNormalization LRHistoryNormalization.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_pending_period_shift delta period :=
  LRPendingPeriod (lr_request_shift delta (lr_pending_first period))
    (map (lr_request_shift delta) (lr_pending_rest period)).
Definition lr_pending_partition_shift delta state :=
  LRPendingPartitionState (map (lr_pending_period_shift delta) (lr_pending_closed state))
    (option_map (lr_pending_period_shift delta) (lr_pending_current state)).

Lemma lr_pending_shift_work_exact delta requests :
  lr_event_work (map (lr_request_shift delta) requests) = lr_event_work requests.
Proof. induction requests; simpl; [reflexivity|rewrite IHrequests; reflexivity]. Qed.

Lemma lr_pending_period_shift_requests delta period :
  lr_pending_period_requests (lr_pending_period_shift delta period) =
  map (lr_request_shift delta) (lr_pending_period_requests period).
Proof. reflexivity. Qed.

Lemma lr_pending_period_shift_owner delta period :
  lr_pending_period_owner (lr_pending_period_shift delta period) = lr_pending_period_owner period.
Proof. reflexivity. Qed.

Lemma lr_pending_period_shift_block delta period :
  lr_pending_period_block (lr_pending_period_shift delta period) =
  lr_block_shift delta (lr_pending_period_block period).
Proof.
  unfold lr_pending_period_block,lr_block_shift.
  rewrite lr_pending_period_shift_requests,lr_pending_shift_work_exact. reflexivity.
Qed.

Lemma lr_pending_period_shift_start delta request :
  lr_pending_period_shift delta (lr_pending_period_start request) =
  lr_pending_period_start (lr_request_shift delta request).
Proof. reflexivity. Qed.

Lemma lr_pending_period_shift_add delta period request :
  lr_pending_period_shift delta (lr_pending_period_add period request) =
  lr_pending_period_add (lr_pending_period_shift delta period) (lr_request_shift delta request).
Proof. unfold lr_pending_period_shift,lr_pending_period_add; simpl; rewrite map_app; reflexivity. Qed.

Lemma lr_pending_period_shift_continues rho delta period request :
  lr_pending_period_continues rho (lr_pending_period_shift delta period) (lr_request_shift delta request) =
  lr_pending_period_continues rho period request.
Proof.
  unfold lr_pending_period_continues. rewrite lr_pending_period_shift_block.
  cbn [lr_request_shift lr_pending_arrival].
  destruct (Qle_bool (lr_pending_arrival request + delta)
    (lr_busy_end rho (lr_block_shift delta (lr_pending_period_block period)))) eqn:Hnew;
    destruct (Qle_bool (lr_pending_arrival request)
      (lr_busy_end rho (lr_pending_period_block period))) eqn:Hold; auto.
  - apply Qle_bool_iff in Hnew. rewrite lr_block_shift_end in Hnew.
    assert (Hle : lr_pending_arrival request <= lr_busy_end rho (lr_pending_period_block period)) by lra.
    apply Qle_bool_iff in Hle. rewrite Hle in Hold; discriminate.
  - apply Qle_bool_iff in Hold.
    assert (Hle : lr_pending_arrival request+delta <=
      lr_busy_end rho (lr_block_shift delta (lr_pending_period_block period)))
      by (rewrite lr_block_shift_end; lra).
    apply Qle_bool_iff in Hle. rewrite Hle in Hnew; discriminate.
Qed.

Theorem lr_pending_partition_step_shift rho delta state request :
  lr_pending_partition_step rho (lr_pending_partition_shift delta state) (lr_request_shift delta request) =
  lr_pending_partition_shift delta (lr_pending_partition_step rho state request).
Proof.
  destruct state as [closed [period|]];
    unfold lr_pending_partition_step,lr_pending_partition_shift; simpl.
  - rewrite lr_pending_period_shift_continues.
    destruct (lr_pending_period_continues rho period request);
      unfold lr_pending_partition_shift; simpl.
    + rewrite lr_pending_period_shift_add; reflexivity.
    + rewrite map_app,lr_pending_period_shift_start; reflexivity.
  - unfold lr_pending_partition_shift; simpl. reflexivity.
Qed.

Theorem lr_pending_partition_fold_shift rho delta requests state :
  lr_pending_partition_fold rho (map (lr_request_shift delta) requests) (lr_pending_partition_shift delta state) =
  lr_pending_partition_shift delta (lr_pending_partition_fold rho requests state).
Proof.
  revert state. induction requests; intro state; simpl; [reflexivity|].
  rewrite lr_pending_partition_step_shift. apply IHrequests.
Qed.

Theorem lr_stream_selected_state_shift rho delta history :
  lr_stream_selected_state rho (map (lr_request_shift delta) history) =
  lr_pending_partition_shift delta (lr_stream_selected_state rho history).
Proof.
  unfold lr_stream_selected_state.
  change (lr_pending_partition_fold rho (map (lr_request_shift delta) history)
    (lr_pending_partition_shift delta lr_pending_partition_empty) =
    lr_pending_partition_shift delta (lr_pending_partition_fold rho history lr_pending_partition_empty)).
  apply lr_pending_partition_fold_shift.
Qed.

Theorem lr_pending_partition_periods_shift delta state :
  lr_pending_periods (lr_pending_partition_shift delta state) =
  map (lr_pending_period_shift delta) (lr_pending_periods state).
Proof.
  destruct state as [closed [period|]];
    unfold lr_pending_periods,lr_pending_partition_shift; simpl; rewrite map_app; reflexivity.
Qed.

Theorem lr_pending_partition_shift_image rho delta requests :
  lr_pending_partition rho (map (lr_request_shift delta) requests) =
  map (lr_pending_period_shift delta) (lr_pending_partition rho requests).
Proof.
  unfold lr_pending_partition.
  change (lr_pending_periods (lr_stream_selected_state rho (map (lr_request_shift delta) requests)) =
    map (lr_pending_period_shift delta)
      (lr_pending_periods (lr_pending_partition_fold rho requests lr_pending_partition_empty))).
  rewrite lr_stream_selected_state_shift,lr_pending_partition_periods_shift. reflexivity.
Qed.

Theorem lr_pending_step_owner_shift rho delta state request :
  lr_pending_step_owner rho (lr_pending_partition_shift delta state) (lr_request_shift delta request) =
  lr_pending_step_owner rho state request.
Proof.
  unfold lr_pending_step_owner. rewrite lr_pending_partition_step_shift.
  unfold lr_pending_partition_shift; simpl.
  destruct (lr_pending_current (lr_pending_partition_step rho state request)); reflexivity.
Qed.

Theorem lr_pending_step_block_shift rho delta state request :
  lr_pending_step_block rho (lr_pending_partition_shift delta state) (lr_request_shift delta request) =
  lr_block_shift delta (lr_pending_step_block rho state request).
Proof.
  unfold lr_pending_step_block. rewrite lr_pending_partition_step_shift.
  unfold lr_pending_partition_shift; simpl.
  destruct (lr_pending_current (lr_pending_partition_step rho state request));
    [apply lr_pending_period_shift_block|reflexivity].
Qed.

Theorem lr_stream_selected_owner_shift rho delta history request :
  lr_stream_selected_owner rho (map (lr_request_shift delta) history) (lr_request_shift delta request) =
  lr_stream_selected_owner rho history request.
Proof. unfold lr_stream_selected_owner. rewrite lr_stream_selected_state_shift.
  apply lr_pending_step_owner_shift. Qed.

Definition lr_pending_active_block_at theta origin state :=
  match lr_pending_current state with
  | None => {| lr_busy_base := origin-theta; lr_busy_work := 0 |}
  | Some period => lr_pending_period_block period
  end.
Definition lr_round_history_matches_at theta rho origin history service :=
  origin <= lr_service_clock service /\
  lr_round_block_equiv (lr_service_block service)
    (lr_pending_active_block_at theta origin (lr_stream_selected_state rho history)).

Theorem lr_pending_active_block_at_zero theta state :
  lr_round_block_equiv (lr_pending_active_block_at theta 0 state) (lr_pending_active_block theta state).
Proof.
  destruct state as [closed [period|]]; unfold lr_pending_active_block_at,lr_pending_active_block;
    simpl; [apply lr_round_block_equiv_refl|].
  split; simpl; [ring|reflexivity].
Qed.

Theorem lr_round_history_matches_at_zero theta rho history service :
  lr_round_history_matches_at theta rho 0 history service <-> lr_round_history_matches theta rho history service.
Proof.
  unfold lr_round_history_matches_at,lr_round_history_matches.
  split; intros [Hclock Hblock]; split; [exact Hclock| |exact Hclock|].
  - eapply lr_round_block_equiv_trans; [exact Hblock|apply lr_pending_active_block_at_zero].
  - eapply lr_round_block_equiv_trans; [exact Hblock|].
    apply lr_round_block_equiv_sym,lr_pending_active_block_at_zero.
Qed.

Theorem lr_pending_active_block_at_shift theta origin delta state :
  lr_round_block_equiv
    (lr_pending_active_block_at theta (origin+delta) (lr_pending_partition_shift delta state))
    (lr_block_shift delta (lr_pending_active_block_at theta origin state)).
Proof.
  destruct state as [closed [period|]];
    unfold lr_pending_active_block_at,lr_pending_partition_shift; simpl.
  - rewrite lr_pending_period_shift_block. apply lr_round_block_equiv_refl.
  - split; simpl; [ring|reflexivity].
Qed.

Theorem lr_round_history_matches_at_shift theta rho origin delta history service :
  lr_round_history_matches_at theta rho origin history service ->
  lr_round_history_matches_at theta rho (origin+delta)
    (map (lr_request_shift delta) history) (lr_state_shift delta service).
Proof.
  intros [Hclock [Hbase Hwork]]. split; [simpl; lra|].
  rewrite lr_stream_selected_state_shift.
  destruct (lr_pending_active_block_at_shift theta origin delta
    (lr_stream_selected_state rho history)) as [HbaseShift HworkShift].
  split; simpl in *; lra.
Qed.

Theorem lr_round_history_initial_at theta rho origin :
  lr_round_history_matches_at theta rho origin [] (lr_service_at_origin theta origin).
Proof. unfold lr_round_history_matches_at,lr_service_at_origin; split.
  - change (origin <= 0+origin); lra.
  - change (-theta+origin == origin-theta /\ 0 == 0). split; ring.
Qed.

Theorem lr_round_history_idle_at theta rho origin history service :
  lr_round_history_matches_at theta rho origin history service ->
  lr_round_history_matches_at theta rho origin history
    {| lr_service_clock := lr_service_clock service+1; lr_service_block := lr_service_block service |}.
Proof. intros [Hclock Hblock]; split; simpl; [lra|exact Hblock]. Qed.

Lemma lr_pending_active_after_request_at theta rho origin history request :
  lr_pending_active_block_at theta origin (lr_stream_selected_state rho (history ++ [request])) =
  lr_pending_step_block rho (lr_stream_selected_state rho history) request.
Proof.
  unfold lr_stream_selected_state. rewrite lr_pending_partition_fold_app; simpl.
  destruct (lr_pending_step_current rho
    (lr_pending_partition_fold rho history lr_pending_partition_empty) request)
    as [period [before [Hcurrent _]]].
  unfold lr_pending_active_block_at,lr_pending_step_block. rewrite Hcurrent; reflexivity.
Qed.

Theorem lr_pending_extended_block_at theta rho origin state request :
  0 <= theta -> origin <= lr_pending_arrival request ->
  lr_round_block_equiv
    (lr_busy_extend rho (lr_pending_active_block_at theta origin state)
      (lr_pending_arrival request) (lr_pending_size request))
    (lr_pending_step_block rho state request).
Proof.
  intros Htheta Harrival. destruct state as [closed [period|]].
  - unfold lr_pending_active_block_at,lr_pending_step_block,lr_pending_partition_step; simpl.
    unfold lr_pending_period_continues,lr_busy_extend.
    destruct (Qle_bool (lr_pending_arrival request)
      (lr_busy_end rho (lr_pending_period_block period))) eqn:Hcontinues.
    + apply Qle_bool_iff in Hcontinues.
      destruct (Qlt_le_dec (lr_busy_end rho (lr_pending_period_block period))
        (lr_pending_arrival request)); [exfalso; lra|].
      split; simpl; [reflexivity|].
      unfold lr_pending_period_requests,lr_pending_period_add; simpl.
      rewrite lr_event_work_app. simpl; ring.
    + assert (Hlt : lr_busy_end rho (lr_pending_period_block period) < lr_pending_arrival request).
      { destruct (Qlt_le_dec (lr_busy_end rho (lr_pending_period_block period))
          (lr_pending_arrival request)); [assumption|].
        apply Qle_bool_iff in q. rewrite q in Hcontinues; discriminate. }
      destruct (Qlt_le_dec (lr_busy_end rho (lr_pending_period_block period))
        (lr_pending_arrival request)); [|exfalso; lra].
      split; simpl; [reflexivity|ring].
  - unfold lr_pending_active_block_at,lr_pending_step_block,lr_pending_partition_step; simpl.
    unfold lr_busy_extend.
    destruct (Qlt_le_dec (lr_busy_end rho {| lr_busy_base := origin-theta; lr_busy_work := 0 |})
      (lr_pending_arrival request)).
    + split; simpl; [reflexivity|ring].
    + assert (Hend : lr_busy_end rho {| lr_busy_base := origin-theta; lr_busy_work := 0 |} == origin-theta).
      { unfold lr_busy_end,Qdiv; simpl; ring. }
      split; simpl; [lra|ring].
Qed.

Theorem lr_round_history_after_at theta rho origin history service request departure :
  0 <= theta -> lr_round_history_matches_at theta rho origin history service ->
  lr_pending_arrival request == lr_service_clock service ->
  lr_round_history_matches_at theta rho origin (history ++ [request])
    (lr_round_after rho service request departure).
Proof.
  intros Htheta [Hclock Hblock] Harrival. split.
  - change (origin <= Qmax (lr_service_clock service+1) (lr_departure_time departure)).
    pose proof (Q.le_max_l (lr_service_clock service+1) (lr_departure_time departure)); lra.
  - change (lr_round_block_equiv
      (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request))
      (lr_pending_active_block_at theta origin (lr_stream_selected_state rho (history ++ [request])))).
    rewrite lr_pending_active_after_request_at.
    eapply lr_round_block_equiv_trans.
    + apply lr_round_busy_extend_equiv; exact Hblock.
    + assert (Hextend : lr_round_block_equiv
        (lr_busy_extend rho (lr_pending_active_block_at theta origin (lr_stream_selected_state rho history))
          (lr_pending_arrival request) (lr_pending_size request))
        (lr_pending_step_block rho (lr_stream_selected_state rho history) request)).
      { apply lr_pending_extended_block_at; [exact Htheta|lra]. }
      unfold lr_busy_extend in *.
      destruct (Qlt_le_dec
        (lr_busy_end rho (lr_pending_active_block_at theta origin (lr_stream_selected_state rho history)))
        (lr_service_clock service));
      destruct (Qlt_le_dec
        (lr_busy_end rho (lr_pending_active_block_at theta origin (lr_stream_selected_state rho history)))
        (lr_pending_arrival request)); try (exfalso; lra).
      * destruct Hextend as [Hbase Hwork]; split; simpl in *; lra.
      * exact Hextend.
Qed.

Print Assumptions lr_pending_partition_shift_image.
Print Assumptions lr_round_history_matches_at_zero.
Print Assumptions lr_round_history_matches_at_shift.

Print Assumptions lr_round_history_after_at.
