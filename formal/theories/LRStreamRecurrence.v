(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Streaming pending completion connected to the existing LR recurrence and
   service transition. Numerical partition lemmas reuse the finish-independent
   history image; assigning a dummy field there is NOT a completion witness.
   Actual departures are obtained only from the explicit pending-service
   contract and FIFO completed-owner service.

   The machine-event interpretation and the paper's maximal-period/service
   correspondence remain separate. No producer or certificate is a premise. *)
From Stdlib Require Import List QArith Qminmax Lqa Lia.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRHistory
  LRHistoryEmbedding LRSemantics LRAbstraction LRPendingEvents LRPendingOwnership
  LRPendingStreams LRPendingWork LRDepartureIdentity.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_pending_state_envelope theta rho state :=
  match lr_pending_current state with
  | None => 0
  | Some period => lr_busy_deadline theta rho (lr_pending_period_block period)
  end.
Definition lr_pending_active_block theta state :=
  match lr_pending_current state with
  | None => {| lr_busy_base := -theta; lr_busy_work := 0 |}
  | Some period => lr_pending_period_block period
  end.
Definition lr_pending_prefix_envelope theta rho before :=
  lr_pending_state_envelope theta rho (lr_stream_selected_state rho before).

Lemma lr_pending_state_envelope_image finish theta rho state :
  lr_state_envelope theta rho (lr_pending_state_image finish state) =
    lr_pending_state_envelope theta rho state.
Proof.
  destruct state as [closed [period|]]; [|reflexivity].
  change (lr_busy_deadline theta rho (lr_period_block (lr_pending_period_image finish period)) =
    lr_busy_deadline theta rho (lr_pending_period_block period)).
  rewrite lr_pending_period_block_image. reflexivity.
Qed.
Lemma lr_pending_active_block_image finish theta state :
  lr_history_active_block theta (lr_pending_state_image finish state) =
    lr_pending_active_block theta state.
Proof.
  destruct state as [closed [period|]]; [|reflexivity].
  change (lr_period_block (lr_pending_period_image finish period) = lr_pending_period_block period).
  apply lr_pending_period_block_image.
Qed.
Theorem lr_pending_active_envelope theta rho state :
  lr_busy_deadline theta rho (lr_pending_active_block theta state) ==
    lr_pending_state_envelope theta rho state.
Proof.
  rewrite <- (lr_pending_active_block_image (fun _ => 0)).
  rewrite <- (lr_pending_state_envelope_image (fun _ => 0)).
  apply lr_history_active_envelope.
Qed.

Theorem lr_pending_state_step_recurrence theta rho state request :
  0 <= theta -> 0 <= lr_pending_arrival request ->
  lr_pending_state_envelope theta rho (lr_pending_partition_step rho state request) ==
    lr_finish theta rho (lr_pending_arrival request)
      (lr_pending_state_envelope theta rho state) (lr_pending_size request).
Proof.
  intros Htheta Harrival.
  rewrite <- (lr_pending_state_envelope_image (fun _ => 0)).
  rewrite lr_pending_step_image.
  rewrite lr_history_step_envelope by assumption.
  rewrite lr_pending_state_envelope_image. reflexivity.
Qed.
Theorem lr_pending_prefix_recurrence theta rho before request :
  0 <= theta -> 0 <= lr_pending_arrival request ->
  lr_pending_prefix_envelope theta rho (before ++ [request]) ==
    lr_finish theta rho (lr_pending_arrival request)
      (lr_pending_prefix_envelope theta rho before) (lr_pending_size request).
Proof.
  intros Htheta Harrival. unfold lr_pending_prefix_envelope,lr_stream_selected_state.
  rewrite lr_pending_partition_fold_app. cbn [lr_pending_partition_fold].
  apply lr_pending_state_step_recurrence; assumption.
Qed.
Lemma lr_pending_step_block_envelope theta rho state request :
  lr_busy_deadline theta rho (lr_pending_step_block rho state request) =
    lr_pending_state_envelope theta rho (lr_pending_partition_step rho state request).
Proof.
  destruct (lr_pending_step_current rho state request) as [period [before [Hcurrent _]]].
  unfold lr_pending_step_block,lr_pending_state_envelope. rewrite Hcurrent. reflexivity.
Qed.

(* The existing state transition uses an empty sentinel; the nonempty
   partition has an actual first request instead. Their components agree in
   rational value, including arrival=latency=0 and inclusive endpoint ties. *)
Theorem lr_pending_extended_block theta rho state request :
  0 <= theta -> 0 <= lr_pending_arrival request ->
  lr_busy_base (lr_busy_extend rho (lr_pending_active_block theta state)
    (lr_pending_arrival request) (lr_pending_size request)) ==
    lr_busy_base (lr_pending_step_block rho state request) /\
  lr_busy_work (lr_busy_extend rho (lr_pending_active_block theta state)
    (lr_pending_arrival request) (lr_pending_size request)) ==
    lr_busy_work (lr_pending_step_block rho state request).
Proof.
  intros Htheta Harrival.
  destruct (lr_pending_step_current rho state request) as [period [before [Hcurrent _]]].
  assert (Himage : lr_period_current
    (lr_history_step rho (lr_pending_state_image (fun _ => 0) state)
      (lr_pending_history_image (fun _ => 0) request)) =
    Some (lr_pending_period_image (fun _ => 0) period)).
  { rewrite <- lr_pending_step_image. unfold lr_pending_state_image; simpl.
    rewrite Hcurrent. reflexivity. }
  pose proof (lr_history_extended_prefix theta rho
    (lr_pending_state_image (fun _ => 0) state)
    (lr_pending_history_image (fun _ => 0) request)
    (lr_pending_period_image (fun _ => 0) period) Htheta Harrival Himage) as Hextended.
  rewrite lr_pending_active_block_image in Hextended.
  unfold lr_pending_step_block. rewrite Hcurrent.
  cbn [lr_pending_history_image lr_request_arrival lr_request_size
    lr_pending_period_image lr_period_base lr_period_requests] in Hextended.
  rewrite lr_pending_history_work_image in Hextended. exact Hextended.
Qed.

Theorem lr_pending_active_work_nonnegative theta rho before :
  lr_event_positive before ->
  0 <= lr_busy_work (lr_pending_active_block theta (lr_stream_selected_state rho before)).
Proof.
  intros Hpositive.
  rewrite <- (lr_pending_active_block_image (fun _ => 0)).
  unfold lr_stream_selected_state. rewrite lr_pending_fold_image.
  apply lr_history_active_nonnegative.
  unfold lr_event_positive,lr_history_positive in *.
  induction Hpositive; simpl; constructor; auto.
Qed.

Lemma lr_stream_selected_prefix_positive arrivals before request :
  lr_stream_positive arrivals -> lr_stream_selection arrivals before request ->
  lr_event_positive before /\ 0 < lr_pending_size request.
Proof.
  intros Hpositive [after Hselection].
  specialize (Hpositive (lr_pending_arrival request)).
  unfold lr_event_positive in *. rewrite Hselection,Forall_app in Hpositive.
  destruct Hpositive as [Hbefore Hrest]. inversion Hrest; subst. auto.
Qed.

Lemma lr_pending_service_block_equiv theta rho first second served :
  lr_busy_base first == lr_busy_base second -> lr_busy_work first == lr_busy_work second ->
  lr_pending_service theta rho first served -> lr_pending_service theta rho second served.
Proof.
  intros Hbase Hwork Hservice time Htime Hpending.
  unfold lr_pending_service in Hservice. setoid_rewrite <- Hbase.
  apply Hservice; [lra|lra].
Qed.
Lemma lr_pending_block_deadline_equiv theta rho first second :
  lr_busy_base first == lr_busy_base second -> lr_busy_work first == lr_busy_work second ->
  lr_busy_deadline theta rho first == lr_busy_deadline theta rho second.
Proof. intros Hbase Hwork. unfold lr_busy_deadline,lr_busy_end. now rewrite Hbase,Hwork. Qed.

(* A departure witness is already derived before this adapter is used.
   The bounded local horizon need not be the end of the entire busy period.
   Pending service covers times with insufficient work. At other times,
   sufficient work dominates the curve up to this derived deadline. *)
Theorem lr_pending_service_completed_horizon theta rho block served finish :
  0 < rho -> 0 <= lr_busy_work block -> finish <= lr_busy_deadline theta rho block ->
  lr_pending_service theta rho block served ->
  lr_server_service theta rho (lr_busy_base block) finish served.
Proof.
  intros Hrate Hwork Hfinish Hpending time Hbase Htime.
  destruct (Qlt_le_dec (served time) (lr_busy_work block)) as [Hinsufficient|Hsufficient].
  - apply Hpending; assumption.
  - assert (Hidentity : rho * (lr_busy_deadline theta rho block - lr_busy_base block - theta) ==
        lr_busy_work block).
    { unfold lr_busy_deadline,lr_busy_end. field. lra. }
    apply lr_qmax_upper; [lra|].
    assert (Hcurve : rho * (time-lr_busy_base block-theta) <=
      rho * (lr_busy_deadline theta rho block-lr_busy_base block-theta)) by nra.
    lra.
Qed.

Definition lr_stream_request_before theta rho before request : lr_service_state :=
  {| lr_service_clock := lr_pending_arrival request;
     lr_service_block := lr_pending_active_block theta (lr_stream_selected_state rho before) |}.
Definition lr_stream_request_after theta rho before request departure : lr_service_state :=
  let incoming := lr_stream_request_before theta rho before request in
  {| lr_service_clock := Qmax (lr_service_clock incoming + 1) (lr_departure_time departure);
     lr_service_block := lr_busy_extend rho (lr_service_block incoming)
       (lr_service_clock incoming) (lr_pending_size request) |}.

Theorem lr_stream_request_after_envelope theta rho before request departure :
  0 <= theta -> 0 <= lr_pending_arrival request ->
  lr_service_envelope theta rho (lr_stream_request_after theta rho before request departure) ==
    lr_pending_prefix_envelope theta rho (before ++ [request]).
Proof.
  intros Htheta Harrival.
  unfold lr_service_envelope,lr_stream_request_after,lr_stream_request_before; simpl.
  rewrite lr_busy_extend_deadline,lr_pending_prefix_recurrence by assumption.
  unfold lr_finish. setoid_rewrite lr_pending_active_envelope. reflexivity.
Qed.

Theorem lr_stream_selected_deadline_recurrence theta rho before request :
  0 <= theta -> 0 <= lr_pending_arrival request ->
  lr_event_stable_ids (before ++ [request]) ->
  lr_busy_deadline theta rho (lr_stream_selected_block rho before request) ==
    lr_finish theta rho (lr_pending_arrival request)
      (lr_pending_prefix_envelope theta rho before) (lr_pending_size request).
Proof.
  intros Htheta Harrival Hids. rewrite lr_stream_selected_block_is_step by assumption.
  rewrite lr_pending_step_block_envelope. apply lr_pending_state_step_recurrence; assumption.
Qed.

(* The service premise uses the independently computed partition block.
   No finishing time occurs in an input request. Coherent departure prefixes
   transport the actual event to the rationally equal recurrence deadline. *)
Theorem lr_stream_pending_recurrence_departure theta rho arrivals departures before request :
  0 <= theta -> 0 < rho -> 0 <= lr_pending_arrival request ->
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_stable_ids arrivals -> lr_stream_fifo rho arrivals departures ->
  lr_stream_selection arrivals before request ->
  lr_stream_departures_causal arrivals departures -> lr_departure_prefix_coherent departures ->
  lr_pending_service theta rho (lr_pending_step_block rho (lr_stream_selected_state rho before) request)
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request)) ->
  exists departure,
    In departure (departures (lr_finish theta rho (lr_pending_arrival request)
      (lr_pending_prefix_envelope theta rho before) (lr_pending_size request))) /\
    lr_departure_id departure = lr_pending_id request /\
    lr_pending_arrival request <= lr_departure_time departure /\
    lr_departure_time departure <= lr_finish theta rho (lr_pending_arrival request)
      (lr_pending_prefix_envelope theta rho before) (lr_pending_size request).
Proof.
  intros Htheta Hrate Harrival Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hservice.
  pose proof (lr_stream_selection_stable_prefix _ _ _ Hids Hselection) as HprefixIds.
  pose proof (lr_stream_selected_block_is_step rho before request HprefixIds) as Hblock.
  rewrite <- Hblock in Hservice.
  destruct (lr_stream_pending_departure_witness theta rho arrivals departures before request
    Htheta Hrate Hcoherent Hpositive Hfifo Hselection Hcausal Hservice)
    as [departure [Hin [Hid [Harrive Hfinish]]]].
  pose proof (lr_stream_selected_deadline_recurrence theta rho before request Htheta Harrival HprefixIds)
    as Hdeadline.
  exists departure. split.
  - rewrite <- (lr_departure_coherent_extensional departures Hdepart _ _ Hdeadline). exact Hin.
  - split; [exact Hid|]. split; [exact Harrive|lra].
Qed.

Theorem lr_stream_owner_completion_semantics rho arrivals departures before request observation departure :
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_fifo rho arrivals departures -> lr_stream_selection arrivals before request ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  In departure (departures observation) -> lr_departure_id departure = lr_pending_id request ->
  lr_completion_semantics (lr_busy_work (lr_stream_selected_block rho before request))
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request))
    (lr_departure_time departure).
Proof.
  intros Hcoherent Hpositive Hfifo Hselection Hdepart Hunique Hin Hid.
  eapply lr_departure_chosen_completion_semantics; [exact Hdepart|exact Hunique|exact Hin|exact Hid|].
  intros time Hwork. eapply lr_stream_prefix_work_completion; eauto.
Qed.

Theorem lr_stream_pending_request_step theta rho arrivals departures before request :
  0 <= theta -> 0 < rho -> 0 <= lr_pending_arrival request ->
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_stable_ids arrivals -> lr_stream_fifo rho arrivals departures ->
  lr_stream_selection arrivals before request ->
  lr_stream_departures_causal arrivals departures ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  lr_pending_service theta rho (lr_pending_step_block rho (lr_stream_selected_state rho before) request)
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request)) ->
  exists departure,
    In departure (departures (lr_finish theta rho (lr_pending_arrival request)
      (lr_pending_prefix_envelope theta rho before) (lr_pending_size request))) /\
    lr_departure_id departure = lr_pending_id request /\
    lr_pending_arrival request <= lr_departure_time departure /\
    lr_departure_time departure <= lr_finish theta rho (lr_pending_arrival request)
      (lr_pending_prefix_envelope theta rho before) (lr_pending_size request) /\
    lr_service_step theta rho (LRServiceRequest (lr_pending_size request))
      (lr_stream_request_before theta rho before request)
      (lr_stream_request_after theta rho before request departure).
Proof.
  intros Htheta Hrate Harrival Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hunique Hservice.
  destruct (lr_stream_pending_recurrence_departure theta rho arrivals departures before request
    Htheta Hrate Harrival Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hservice)
    as [departure [Hin [Hid [HarrivalBound Hfinish]]]].
  exists departure. split; [exact Hin|]. split; [exact Hid|]. split; [exact HarrivalBound|].
  split; [exact Hfinish|].
  pose proof (lr_stream_selection_stable_prefix _ _ _ Hids Hselection) as HprefixIds.
  pose proof (lr_stream_selected_block_is_step rho before request HprefixIds) as Hblock.
  destruct (lr_stream_selected_prefix_positive _ _ _ Hpositive Hselection) as [Hbefore Hsize].
  pose proof (lr_pending_active_work_nonnegative theta rho before Hbefore) as Hactive.
  destruct (lr_pending_extended_block theta rho (lr_stream_selected_state rho before) request Htheta Harrival)
    as [Hbase Hwork].
  assert (Hnonnegative : 0 <= lr_busy_work
    (lr_busy_extend rho (lr_pending_active_block theta (lr_stream_selected_state rho before))
      (lr_pending_arrival request) (lr_pending_size request))).
  { apply lr_busy_extend_nonnegative; [exact Hactive|lra]. }
  assert (HextendedService : lr_pending_service theta rho
    (lr_busy_extend rho (lr_pending_active_block theta (lr_stream_selected_state rho before))
      (lr_pending_arrival request) (lr_pending_size request))
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request))).
  { eapply lr_pending_service_block_equiv; [symmetry; exact Hbase|symmetry; exact Hwork|exact Hservice]. }
  assert (HextendedFinish : lr_departure_time departure <= lr_busy_deadline theta rho
    (lr_busy_extend rho (lr_pending_active_block theta (lr_stream_selected_state rho before))
      (lr_pending_arrival request) (lr_pending_size request))).
  { rewrite lr_busy_extend_deadline. unfold lr_finish. setoid_rewrite lr_pending_active_envelope.
    exact Hfinish. }
  unfold lr_stream_request_after.
  eapply lr_service_request_step with (lastFinish := lr_departure_time departure)
    (served := lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request)).
  - lra.
  - exact Hactive.
  - apply Qle_refl.
  - apply lr_pending_service_completed_horizon; assumption.
  - pose proof (lr_stream_owner_completion_semantics rho arrivals departures before request _ departure
      Hcoherent Hpositive Hfifo Hselection Hdepart Hunique Hin Hid) as Hcomplete.
    unfold lr_completion_semantics in *. intros time Hsufficient.
    apply Hcomplete. rewrite Hblock. rewrite <- Hwork. exact Hsufficient.
Qed.

(* Every matching observed departure is the one whose existence was just
   derived. Thus the adapter covers an actual selected departure, rather than
   merely choosing one convenient successful transition. *)
Theorem lr_stream_observed_departure_step theta rho arrivals departures before request observation departure :
  0 <= theta -> 0 < rho -> 0 <= lr_pending_arrival request ->
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_stable_ids arrivals -> lr_stream_fifo rho arrivals departures ->
  lr_stream_selection arrivals before request -> lr_stream_departures_causal arrivals departures ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  lr_pending_service theta rho (lr_pending_step_block rho (lr_stream_selected_state rho before) request)
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request)) ->
  In departure (departures observation) -> lr_departure_id departure = lr_pending_id request ->
  lr_service_step theta rho (LRServiceRequest (lr_pending_size request))
    (lr_stream_request_before theta rho before request)
    (lr_stream_request_after theta rho before request departure).
Proof.
  intros Htheta Hrate Harrival Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hunique
    Hservice Hin Hid.
  destruct (lr_stream_pending_request_step theta rho arrivals departures before request
    Htheta Hrate Harrival Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hunique Hservice)
    as [actual [Hactual [HactualId [_ [_ Hstep]]]]].
  assert (departure = actual) by (eapply lr_departure_identity; eauto; congruence).
  subst departure. exact Hstep.
Qed.

Theorem lr_stream_observed_embedding theta rho arrivals departures before request observation departure abstract :
  0 <= theta -> 0 < rho -> 0 <= lr_pending_arrival request ->
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_stable_ids arrivals -> lr_stream_fifo rho arrivals departures ->
  lr_stream_selection arrivals before request -> lr_stream_departures_causal arrivals departures ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  lr_pending_service theta rho (lr_pending_step_block rho (lr_stream_selected_state rho before) request)
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho before request)) ->
  In departure (departures observation) -> lr_departure_id departure = lr_pending_id request ->
  lr_embedding_gamma theta rho abstract (lr_stream_request_before theta rho before request) ->
  lr_embedding_gamma theta rho (lr_abstract_event theta rho (LRServiceRequest (lr_pending_size request)) abstract)
    (lr_stream_request_after theta rho before request departure).
Proof.
  intros Htheta Hrate Harrival Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hunique
    Hservice Hin Hid Hgamma.
  eapply lr_embedding_step_sound; [exact Htheta|exact Hrate|exact Hgamma|].
  eapply lr_stream_observed_departure_step; eauto.
Qed.

Print Assumptions lr_pending_prefix_recurrence.
Print Assumptions lr_pending_extended_block.
Print Assumptions lr_pending_service_completed_horizon.
Print Assumptions lr_stream_pending_recurrence_departure.
Print Assumptions lr_stream_pending_request_step.
Print Assumptions lr_stream_observed_embedding.
