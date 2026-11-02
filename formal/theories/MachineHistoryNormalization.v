(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Origin-aware proof history for the numeric core. The origin accompanies
   the interpretation, not the concrete cursor. This transports every field
   of machine_history_wf and does not assert a complete round bisimulation. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import LRSemantics LRPendingEvents LRNormalization
  LRHistoryNormalization LRRoundHistory LRRoundNormalization
  MachineRoundCore MachineBlockingSoundness MachineClockNormalization.
Local Open Scope Q_scope.

Record machine_history_wf_at model origin departures history core : Prop := {
  machine_history_at_service : lr_round_history_matches_at
    (round_core_model_theta model) (round_core_model_rho model) origin history (round_core_service core);
  machine_history_at_positive : lr_event_positive history;
  machine_history_at_ids : lr_event_stable_ids history;
  machine_history_at_fresh : Forall (fun request =>
    (lr_pending_id request < round_core_next_request core)%nat) history;
  machine_history_at_past : Forall (fun request =>
    lr_pending_arrival request < lr_service_clock (round_core_service core)) history;
  machine_history_at_fifo : lr_event_fifo history departures;
  machine_history_at_completed : forall request, In request history ->
    lr_event_completed_by departures request (lr_service_clock (round_core_service core));
  machine_history_at_causal : lr_event_departures_causal history departures
}.

Theorem machine_history_wf_at_zero model departures history core :
  machine_history_wf_at model 0 departures history core <->
  machine_history_wf model departures history core.
Proof.
  split; intros [Hservice Hpositive Hids Hfresh Hpast Hfifo Hcompleted Hcausal];
    constructor; try assumption; now apply lr_round_history_matches_at_zero.
Qed.

Theorem machine_history_wf_at_shift model origin delta departures history core :
  lr_departure_prefix_coherent departures ->
  machine_history_wf_at model origin departures history core ->
  machine_history_wf_at model (origin+delta) (lr_trace_shift delta departures)
    (map (lr_request_shift delta) history)
    (machine_round_set_service core (lr_state_shift delta (round_core_service core))).
Proof.
  intros Hcoherent [Hservice Hpositive Hids Hfresh Hpast Hfifo Hcompleted Hcausal].
  constructor.
  - apply lr_round_history_matches_at_shift; exact Hservice.
  - apply lr_shift_positive; exact Hpositive.
  - apply lr_shift_stable_ids; exact Hids.
  - rewrite Forall_map. exact Hfresh.
  - rewrite Forall_map. eapply Forall_impl; [|exact Hpast].
    intros request H. cbv beta in H. change (lr_pending_arrival request+delta <
      lr_service_clock (round_core_service core)+delta). lra.
  - apply lr_shift_fifo; exact Hfifo.
  - intros request Hin. apply in_map_iff in Hin as [old [<- Hin]].
    change (lr_event_completed_by (lr_trace_shift delta departures) (lr_request_shift delta old)
      (lr_service_clock (round_core_service core)+delta)).
    apply lr_completion_shift_at_origin.
    + apply lr_departure_coherent_extensional; exact Hcoherent.
    + apply Hcompleted; exact Hin.
  - apply lr_shift_causal; exact Hcausal.
Qed.

Theorem machine_normalize_history model origin boundary departures history core :
  lr_departure_prefix_coherent departures ->
  machine_history_wf_at model origin departures history core ->
  machine_history_wf_at model (origin+ -boundary) (lr_trace_shift (-boundary) departures)
    (map (lr_request_shift (-boundary)) history) (machine_clock_normalize boundary core).
Proof. apply machine_history_wf_at_shift. Qed.

Theorem machine_normalize_legacy_history model boundary departures history core :
  lr_departure_prefix_coherent departures ->
  machine_history_wf model departures history core ->
  machine_history_wf_at model (0+ -boundary) (lr_trace_shift (-boundary) departures)
    (map (lr_request_shift (-boundary)) history) (machine_clock_normalize boundary core).
Proof.
  intros Hcoherent Hhistory; apply machine_normalize_history; [exact Hcoherent|].
  apply machine_history_wf_at_zero; exact Hhistory.
Qed.

Print Assumptions machine_history_wf_at_shift.
Print Assumptions machine_normalize_legacy_history.
