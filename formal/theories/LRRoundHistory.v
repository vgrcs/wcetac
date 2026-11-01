(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Request-history adapter consumed by the executable blocking round.  A
   request's arrival is constructed from that round's current actual clock.
   The incoming service block represents the completed request prefix up to
   rational equivalence; a pending request has no finishing-time field.
   Resume uses an actual observed departure and appends the request exactly
   once.  The stream assumptions remain explicit for the machine's generated
   observation adapter to discharge.  No aligned schedule is supplied. *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRSemantics
  LRPendingEvents LRPendingOwnership LRPendingStreams LRDepartureIdentity LRStreamRecurrence.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_round_block_equiv first second :=
  lr_busy_base first == lr_busy_base second /\
  lr_busy_work first == lr_busy_work second.

Definition lr_round_history_matches theta rho history service :=
  0 <= lr_service_clock service /\
  lr_round_block_equiv (lr_service_block service)
    (lr_pending_active_block theta (lr_stream_selected_state rho history)).

Definition lr_round_request nextId size service :=
  LRPendingRequest nextId 0 (lr_service_clock service) size.

Definition lr_round_after rho service request departure : lr_service_state :=
  {| lr_service_clock := Qmax (lr_service_clock service + 1) (lr_departure_time departure);
     lr_service_block := lr_busy_extend rho (lr_service_block service)
       (lr_service_clock service) (lr_pending_size request) |}.

Lemma lr_round_block_equiv_refl block : lr_round_block_equiv block block.
Proof. split; reflexivity. Qed.

Lemma lr_round_block_equiv_sym first second :
  lr_round_block_equiv first second -> lr_round_block_equiv second first.
Proof. intros [Hb Hw]; split; symmetry; assumption. Qed.

Lemma lr_round_block_equiv_trans first middle last :
  lr_round_block_equiv first middle -> lr_round_block_equiv middle last ->
  lr_round_block_equiv first last.
Proof. intros [Hb Hw] [Hb' Hw']; split; etransitivity; eauto. Qed.

Theorem lr_round_busy_extend_equiv rho first second arrival size :
  lr_round_block_equiv first second ->
  lr_round_block_equiv (lr_busy_extend rho first arrival size)
    (lr_busy_extend rho second arrival size).
Proof.
  intros [Hb Hw].
  assert (Hend : lr_busy_end rho first == lr_busy_end rho second).
  { unfold lr_busy_end; now rewrite Hb,Hw. }
  unfold lr_busy_extend.
  destruct (Qlt_le_dec (lr_busy_end rho first) arrival),
    (Qlt_le_dec (lr_busy_end rho second) arrival); try lra.
  - apply lr_round_block_equiv_refl.
  - split; simpl; [exact Hb|now rewrite Hw].
Qed.

Theorem lr_round_history_initial theta rho :
  lr_round_history_matches theta rho [] (lr_service_initial theta).
Proof. split; [apply Qle_refl|apply lr_round_block_equiv_refl]. Qed.

Theorem lr_round_history_idle theta rho history service :
  lr_round_history_matches theta rho history service ->
  lr_round_history_matches theta rho history
    {| lr_service_clock := lr_service_clock service + 1;
       lr_service_block := lr_service_block service |}.
Proof. intros [Hclock Hblock]; split; simpl; [lra|exact Hblock]. Qed.

Theorem lr_round_history_sync theta rho history before after :
  lr_service_clock after = lr_service_clock before ->
  lr_round_block_equiv (lr_service_block after) (lr_service_block before) ->
  lr_round_history_matches theta rho history before ->
  lr_round_history_matches theta rho history after.
Proof.
  intros Hclock Hblocks [Hnonnegative Hhistory]. split; [rewrite Hclock; exact Hnonnegative|].
  eapply lr_round_block_equiv_trans; eauto.
Qed.

Lemma lr_round_active_after_request theta rho history request :
  lr_pending_active_block theta (lr_stream_selected_state rho (history ++ [request])) =
  lr_pending_step_block rho (lr_stream_selected_state rho history) request.
Proof.
  unfold lr_stream_selected_state. rewrite lr_pending_partition_fold_app; simpl.
  destruct (lr_pending_step_current rho
    (lr_pending_partition_fold rho history lr_pending_partition_empty) request)
    as [period [before [Hcurrent _]]].
  unfold lr_pending_active_block,lr_pending_step_block. rewrite Hcurrent; reflexivity.
Qed.

Theorem lr_round_history_after theta rho history service request departure :
  0 <= theta -> lr_round_history_matches theta rho history service ->
  lr_pending_arrival request = lr_service_clock service ->
  lr_round_history_matches theta rho (history ++ [request])
    (lr_round_after rho service request departure).
Proof.
  intros Htheta [Hclock Hblock] Harrival. split.
  - change (0 <= Qmax (lr_service_clock service + 1) (lr_departure_time departure)).
    pose proof (Q.le_max_l (lr_service_clock service + 1) (lr_departure_time departure)); lra.
  - change (lr_round_block_equiv
      (lr_busy_extend rho (lr_service_block service) (lr_service_clock service) (lr_pending_size request))
      (lr_pending_active_block theta (lr_stream_selected_state rho (history ++ [request])))).
    rewrite lr_round_active_after_request.
    eapply lr_round_block_equiv_trans.
    + apply lr_round_busy_extend_equiv; exact Hblock.
    + rewrite <- Harrival. apply lr_pending_extended_block; [exact Htheta|rewrite Harrival; exact Hclock].
Qed.

(* Transport the already proved concrete request transition to a service
   block with the same mathematical components. Its output clock is retained
   exactly; only the numerical representation of the block may differ. *)
Theorem lr_round_service_request_transport theta rho size first second after :
  lr_service_clock first = lr_service_clock second ->
  lr_round_block_equiv (lr_service_block first) (lr_service_block second) ->
  lr_service_step theta rho (LRServiceRequest size) first after ->
  lr_service_step theta rho (LRServiceRequest size) second
    {| lr_service_clock := lr_service_clock after;
       lr_service_block := lr_busy_extend rho (lr_service_block second)
         (lr_service_clock second) size |}.
Proof.
  intros Hclock Hblocks Hstep.
  inversion Hstep as [|before requestSize finish lastFinish served Hsize Hnonnegative Hlast Hserver Hcompletion]; subst.
  pose proof (lr_round_busy_extend_equiv rho (lr_service_block first) (lr_service_block second)
    (lr_service_clock second) size Hblocks) as [Hbase Hwork].
  rewrite <- Hclock in Hbase,Hwork.
  change (lr_service_step theta rho (LRServiceRequest size) second
    {| lr_service_clock := Qmax (lr_service_clock first + 1) finish;
       lr_service_block := lr_busy_extend rho (lr_service_block second) (lr_service_clock second) size |}).
  rewrite Hclock. eapply lr_service_request_step with (lastFinish := lastFinish) (served := served).
  - exact Hsize.
  - unfold lr_service_work_nonnegative in *. destruct Hblocks as [_ Hw]; lra.
  - exact Hlast.
  - unfold lr_server_service in *. intros time Hstart Hfinish.
    rewrite <- Hclock in Hstart |- *.
    setoid_rewrite <- Hbase. apply Hserver; [lra|exact Hfinish].
  - unfold lr_completion_semantics in *. intros time Hsufficient.
    rewrite <- Hclock in Hsufficient. apply Hcompletion. lra.
Qed.

Theorem lr_round_observed_departure_resume theta rho arrivals departures history service nextId size
    observation departure :
  let request := lr_round_request nextId size service in
  0 <= theta -> 0 < rho -> lr_round_history_matches theta rho history service ->
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_stable_ids arrivals -> lr_stream_fifo rho arrivals departures ->
  lr_stream_selection arrivals history request -> lr_stream_departures_causal arrivals departures ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  lr_pending_service theta rho (lr_pending_step_block rho (lr_stream_selected_state rho history) request)
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho history request)) ->
  In departure (departures observation) -> lr_departure_id departure = lr_pending_id request ->
  lr_service_step theta rho (LRServiceRequest size) service (lr_round_after rho service request departure) /\
  lr_round_history_matches theta rho (history ++ [request]) (lr_round_after rho service request departure).
Proof.
  cbv zeta. intros Htheta Hrate Hhistory Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hunique
    Hservice Hin Hid. split.
  - pose proof (lr_stream_observed_departure_step theta rho arrivals departures history
      (lr_round_request nextId size service) observation departure Htheta Hrate
      (proj1 Hhistory) Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hunique Hservice Hin Hid)
      as Hstep.
    pose proof (lr_round_service_request_transport theta rho size
      (lr_stream_request_before theta rho history (lr_round_request nextId size service)) service
      (lr_stream_request_after theta rho history (lr_round_request nextId size service) departure)
      eq_refl (lr_round_block_equiv_sym _ _ (proj2 Hhistory)) Hstep) as Hactual.
    exact Hactual.
  - apply lr_round_history_after; [exact Htheta|exact Hhistory|reflexivity].
Qed.

Theorem lr_round_pending_progress theta rho arrivals departures history service nextId size :
  let request := lr_round_request nextId size service in
  let deadline := lr_finish theta rho (lr_service_clock service)
    (lr_pending_prefix_envelope theta rho history) size in
  0 <= theta -> 0 < rho -> lr_round_history_matches theta rho history service ->
  lr_arrival_prefix_coherent arrivals -> lr_stream_positive arrivals ->
  lr_stream_stable_ids arrivals -> lr_stream_fifo rho arrivals departures ->
  lr_stream_selection arrivals history request -> lr_stream_departures_causal arrivals departures ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  lr_pending_service theta rho (lr_pending_step_block rho (lr_stream_selected_state rho history) request)
    (lr_stream_service rho arrivals departures (lr_stream_selected_owner rho history request)) ->
  exists departure,
    In departure (departures deadline) /\ lr_departure_id departure = nextId /\
    lr_service_clock service <= lr_departure_time departure /\
    lr_departure_time departure <= deadline /\
    lr_service_clock (lr_round_after rho service request departure) <=
      Qmax (lr_service_clock service + 1) deadline /\
    lr_service_step theta rho (LRServiceRequest size) service (lr_round_after rho service request departure) /\
    lr_round_history_matches theta rho (history ++ [request]) (lr_round_after rho service request departure).
Proof.
  cbv zeta. intros Htheta Hrate Hhistory Hcoherent Hpositive Hids Hfifo Hselection Hcausal Hdepart Hunique Hservice.
  destruct (lr_stream_pending_recurrence_departure theta rho arrivals departures history
    (lr_round_request nextId size service) Htheta Hrate (proj1 Hhistory) Hcoherent Hpositive Hids Hfifo
    Hselection Hcausal Hdepart Hservice) as [departure [Hin [Hid [Harrival Hfinish]]]].
  exists departure. split; [exact Hin|]. split; [exact Hid|]. split; [exact Harrival|].
  split; [exact Hfinish|]. split.
  - change (Qmax (lr_service_clock service + 1) (lr_departure_time departure) <=
      Qmax (lr_service_clock service + 1)
        (lr_finish theta rho (lr_service_clock service) (lr_pending_prefix_envelope theta rho history) size)).
    apply Q.max_le_compat; [apply Qle_refl|exact Hfinish].
  - eapply lr_round_observed_departure_resume; eauto.
Qed.

Print Assumptions lr_round_history_initial.
Print Assumptions lr_round_busy_extend_equiv.
Print Assumptions lr_round_history_after.
Print Assumptions lr_round_service_request_transport.
Print Assumptions lr_round_observed_departure_resume.
Print Assumptions lr_round_pending_progress.
