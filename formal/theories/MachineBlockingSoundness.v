(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Proof instrumentation for the one executable blocking interface. Histories
   occur only in Prop. Request arrival, size, identity and successor are taken
   from successful machine preparation, not a supplied schedule or successor.
   The independent service trace has explicit coherence, identity, causality
   and completion-observation premises. Pending service supplies termination
   of a pending request; the finite machine run itself supplies FIFO history.
   This is the ordinary numeric fragment, not full ISA/CFG/checker soundness. *)
From Stdlib Require Import List Bool Arith QArith Qminmax Lqa Lia.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRSemantics LRPendingEvents
  LRPendingOwnership LRPendingStreams LRDepartureIdentity LRStreamRecurrence
  LRRoundHistory MachineRequestTrace MachineRoundCore MachineBlocking
  LRAbstraction LRStateDomain.
Import ListNotations.
Local Open Scope Q_scope.

Definition machine_core_request model core :=
  lr_round_request (round_core_next_request core) (round_core_model_request_size model)
    (round_core_service core).
Definition machine_core_arrivals model history core :=
  machine_request_observation (history ++ [machine_core_request model core]).

Record machine_history_wf model departures history core : Prop := {
  machine_history_service : lr_round_history_matches
    (round_core_model_theta model) (round_core_model_rho model) history (round_core_service core);
  machine_history_positive : lr_event_positive history;
  machine_history_ids : lr_event_stable_ids history;
  machine_history_fresh : Forall (fun request =>
    (lr_pending_id request < round_core_next_request core)%nat) history;
  machine_history_past : Forall (fun request =>
    lr_pending_arrival request < lr_service_clock (round_core_service core)) history;
  machine_history_fifo : lr_event_fifo history departures;
  machine_history_completed : forall request, In request history ->
    lr_event_completed_by departures request (lr_service_clock (round_core_service core));
  machine_history_causal : lr_event_departures_causal history departures
}.

Lemma machine_event_causal_snoc history request departures :
  lr_event_departures_causal history departures ->
  lr_event_departures_causal [request] departures ->
  lr_event_departures_causal (history ++ [request]) departures.
Proof.
  intros Hold Hnew selected Hin time departure Hdeparture Hid.
  apply in_app_iff in Hin as [Hin|Hin]; [eapply Hold|eapply Hnew]; eauto.
Qed.

Theorem machine_history_initial model departures registers entry :
  machine_history_wf model departures [] (machine_round_initial model registers entry).
Proof.
  constructor.
  - apply lr_round_history_initial.
  - constructor.
  - constructor.
  - constructor.
  - constructor.
  - apply machine_request_fifo_nil.
  - intros request Hin; contradiction.
  - intros request Hin; contradiction.
Qed.

Theorem machine_history_tick model departures history before after :
  lr_departure_prefix_coherent departures ->
  machine_history_wf model departures history before ->
  round_core_service after = machine_round_tick (round_core_service before) ->
  round_core_next_request after = round_core_next_request before ->
  machine_history_wf model departures history after.
Proof.
  intros Hcoherent Hhistory Hservice Hnext.
  destruct Hhistory as [Hmatches Hpositive Hids Hfresh Hpast Hfifo Hcompleted Hcausal].
  constructor; try assumption.
  - rewrite Hservice. apply lr_round_history_idle; exact Hmatches.
  - rewrite Hnext; exact Hfresh.
  - rewrite Hservice. apply Forall_impl with
      (P := fun request => lr_pending_arrival request < lr_service_clock (round_core_service before));
      [intros request H; simpl; lra|exact Hpast].
  - intros request Hin. rewrite Hservice.
    eapply lr_event_completion_persistent with (earlier := lr_service_clock (round_core_service before));
      [exact Hcoherent|simpl; lra|apply Hcompleted; exact Hin].
Qed.

Theorem machine_history_resume model departures history before after departure :
  0 <= round_core_model_theta model -> 0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures ->
  machine_history_wf model departures history before ->
  lr_event_departures_causal [machine_core_request model before] departures ->
  In departure (departures (lr_departure_time departure)) ->
  lr_departure_id departure = round_core_next_request before ->
  round_core_service after = lr_round_after (round_core_model_rho model)
    (round_core_service before) (machine_core_request model before) departure ->
  round_core_next_request after = S (round_core_next_request before) ->
  machine_history_wf model departures (history ++ [machine_core_request model before]) after.
Proof.
  intros Htheta Hsize Hcoherent Hhistory HcausalNew Hin Hid Hservice Hnext.
  destruct Hhistory as [Hmatches Hpositive Hids Hfresh Hpast Hfifo Hcompleted Hcausal].
  assert (Hclock : lr_service_clock (round_core_service before) < lr_service_clock (round_core_service after)).
  { rewrite Hservice. pose proof (Q.le_max_l
      (lr_service_clock (round_core_service before) + 1) (lr_departure_time departure)); simpl; lra. }
  assert (Hfinish : lr_departure_time departure <= lr_service_clock (round_core_service after)).
  { rewrite Hservice; apply Q.le_max_r. }
  constructor.
  - rewrite Hservice. apply lr_round_history_after; [exact Htheta|exact Hmatches|reflexivity].
  - apply Forall_app; split; [exact Hpositive|constructor; [exact Hsize|constructor]].
  - apply machine_request_fresh; assumption.
  - apply Forall_app; split.
    + rewrite Hnext. eapply Forall_impl; [|exact Hfresh]. intros request H; cbn in H; lia.
    + constructor; [rewrite Hnext; simpl; lia|constructor].
  - apply Forall_app; split.
    + eapply Forall_impl; [|exact Hpast]. intros request H; cbn in H; lra.
    + constructor; [exact Hclock|constructor].
  - eapply machine_request_fifo_snoc; eauto.
  - intros request Hrequest. apply in_app_iff in Hrequest as [Hrequest|[<-|[]]].
    + eapply lr_event_completion_persistent with (earlier := lr_service_clock (round_core_service before));
        [exact Hcoherent|lra|apply Hcompleted; exact Hrequest].
    + eapply lr_event_completion_persistent; [exact Hcoherent|exact Hfinish|].
      exists departure. split; [exact Hin|]. split; [exact Hid|apply Qle_refl].
  - apply machine_event_causal_snoc; assumption.
Qed.

(* The stream premises used by LRRoundHistory are derived from the generated
   chronological prefix. Only external service/departure properties remain. *)
Theorem machine_generated_stream model departures history core :
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures ->
  machine_history_wf model departures history core ->
  lr_event_departures_causal [machine_core_request model core] departures ->
  lr_arrival_prefix_coherent (machine_core_arrivals model history core) /\
  lr_stream_positive (machine_core_arrivals model history core) /\
  lr_stream_stable_ids (machine_core_arrivals model history core) /\
  lr_stream_fifo (round_core_model_rho model) (machine_core_arrivals model history core) departures /\
  lr_stream_selection (machine_core_arrivals model history core) history (machine_core_request model core) /\
  lr_stream_departures_causal (machine_core_arrivals model history core) departures.
Proof.
  intros Hsize Hdepart Hhistory HcausalNew.
  destruct Hhistory as [Hmatches Hpositive Hids Hfresh Hpast Hfifo Hcompleted Hcausal].
  split; [apply machine_request_observation_coherent|].
  split.
  - apply machine_request_observation_positive. apply Forall_app. split; [exact Hpositive|].
    constructor; [exact Hsize|constructor].
  - split.
    + apply machine_request_observation_stable_ids, machine_request_fresh; assumption.
    + split.
      * apply machine_request_blocking_fifo; assumption.
      * split.
        -- apply machine_request_selection. eapply Forall_impl; [|exact Hpast]. intros request H; cbn in H; lra.
        -- apply machine_request_observation_causal, machine_event_causal_snoc; assumption.
Qed.

Definition machine_pending_contract model departures history core :=
  lr_event_departures_causal [machine_core_request model core] departures /\
  lr_pending_service (round_core_model_theta model) (round_core_model_rho model)
    (lr_pending_step_block (round_core_model_rho model)
      (lr_stream_selected_state (round_core_model_rho model) history) (machine_core_request model core))
    (lr_stream_service (round_core_model_rho model) (machine_core_arrivals model history core) departures
      (lr_stream_selected_owner (round_core_model_rho model) history (machine_core_request model core))).

Theorem machine_generated_resume_sound model departures history core prepared departure after :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_history_wf model departures history core ->
  machine_pending_contract model departures history core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In departure (departures (lr_departure_time departure)) ->
  machine_resume_round model core departure = Some after ->
  lr_service_step (round_core_model_theta model) (round_core_model_rho model)
    (LRServiceRequest (round_core_model_request_size model)) (round_core_service core) (round_core_service after) /\
  machine_history_wf model departures (history ++ [machine_core_request model core]) after.
Proof.
  intros Htheta Hrate Hsize Hdepart Hunique Hhistory [Hcausal Hcontract] Hprepare Hin Hresume.
  destruct (machine_resume_derived _ _ _ _ Hresume)
    as [computed [request [Hcomputed [Hrequest [Hid [Htime Hafter]]]]]].
  rewrite Hprepare in Hcomputed; inversion Hcomputed; subst computed.
  destruct (machine_prepare_round_request _ _ _ _ Hprepare Hrequest) as [Hidentity Hnext].
  change (request = machine_core_request model core) in Hidentity. subst request.
  rewrite (machine_prepare_round_before _ _ _ Hprepare) in Hafter. subst after.
  destruct (machine_generated_stream _ _ _ _ Hsize Hdepart Hhistory Hcausal)
    as [Hcoherent [Hpositive [Hids [Hfifo [Hselection HcausalStream]]]]].
  split.
  - eapply (proj1 (lr_round_observed_departure_resume
      (round_core_model_theta model) (round_core_model_rho model)
      (machine_core_arrivals model history core) departures history (round_core_service core)
      (round_core_next_request core) (round_core_model_request_size model)
      (lr_departure_time departure) departure Htheta Hrate
      (machine_history_service _ _ _ _ Hhistory) Hcoherent Hpositive Hids Hfifo Hselection
      HcausalStream Hdepart Hunique Hcontract Hin Hid)).
  - eapply machine_history_resume; eauto; reflexivity.
Qed.

Print Assumptions machine_history_initial.
Print Assumptions machine_history_resume.
Print Assumptions machine_generated_stream.
Print Assumptions machine_generated_resume_sound.

Definition machine_pending_deadline model history core :=
  lr_finish (round_core_model_theta model) (round_core_model_rho model)
    (lr_service_clock (round_core_service core))
    (lr_pending_prefix_envelope (round_core_model_theta model) (round_core_model_rho model) history)
    (round_core_model_request_size model).

(* A miss does not carry a promised finish in its state. Pending service
   yields an actual event; visibility makes it observable at that finish.
   Preparation is rerun, so no supplied prepared successor is authoritative. *)
Theorem machine_generated_pending_progress model departures history core prepared request :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_departures_visible departures ->
  machine_history_wf model departures history core ->
  machine_pending_contract model departures history core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_request prepared = Some request ->
  exists departure after,
    In departure (departures (lr_departure_time departure)) /\
    lr_departure_id departure = round_core_next_request core /\
    lr_departure_time departure <= machine_pending_deadline model history core /\
    machine_begin_round model core = RoundCoreSuccess (MachineAwait core) /\
    machine_resume_round model core departure = Some after /\
    lr_service_clock (round_core_service after) <=
      Qmax (lr_service_clock (round_core_service core) + 1) (machine_pending_deadline model history core) /\
    lr_service_step (round_core_model_theta model) (round_core_model_rho model)
      (LRServiceRequest (round_core_model_request_size model))
      (round_core_service core) (round_core_service after) /\
    machine_history_wf model departures (history ++ [machine_core_request model core]) after.
Proof.
  intros Htheta Hrate Hsize Hdepart Hunique Hvisible Hhistory Hcontract Hprepare Hrequest.
  destruct Hcontract as [Hcausal Hpending].
  destruct (machine_generated_stream _ _ _ _ Hsize Hdepart Hhistory Hcausal)
    as [Hcoherent [Hpositive [Hids [Hfifo [Hselection HcausalStream]]]]].
  destruct (lr_round_pending_progress
      (round_core_model_theta model) (round_core_model_rho model)
      (machine_core_arrivals model history core) departures history (round_core_service core)
      (round_core_next_request core) (round_core_model_request_size model)
      Htheta Hrate (machine_history_service _ _ _ _ Hhistory)
      Hcoherent Hpositive Hids Hfifo Hselection HcausalStream Hdepart Hunique Hpending)
    as [departure [Hin [Hid [Harrival [Hfinish [Hclock [Hstep Hmatches]]]]]]].
  pose proof (Hvisible _ _ Hin) as Hobserved.
  destruct (machine_prepare_round_request _ _ _ _ Hprepare Hrequest) as [Hidentity Hnext].
  change (request = machine_core_request model core) in Hidentity. subst request.
  pose proof (machine_resume_generated _ _ _ _ departure Hprepare Hrequest Hid Harrival) as Hresume.
  rewrite (machine_prepare_round_before _ _ _ Hprepare) in Hresume.
  eexists departure, _. split; [exact Hobserved|]. split; [exact Hid|].
  split; [exact Hfinish|]. split; [eapply machine_begin_miss; eauto|].
  split; [exact Hresume|]. split; [exact Hclock|].
  eapply machine_generated_resume_sound; eauto. split; assumption.
Qed.

(* These proof-only executions package successful calls of the executable
   interface and the independent server contract. They do not assume LR
   transition soundness, clock bounds, cache labels or compatible schedules.
   At a miss the only supplied event is an actually observed departure. *)
Inductive machine_admitted_round model departures :
    list lr_pending_request -> machine_round_core -> lr_service_event ->
    list lr_pending_request -> machine_round_core -> Prop :=
| machine_admitted_tick history core prepared :
    machine_prepare_round model core = RoundCoreSuccess prepared ->
    machine_round_prepared_request prepared = None ->
    machine_admitted_round model departures history core LRServiceIdle history
      (machine_round_set_service (machine_round_prepared_after prepared)
        (machine_round_tick (round_core_service core)))
| machine_admitted_resume history core prepared request departure after :
    machine_prepare_round model core = RoundCoreSuccess prepared ->
    machine_round_prepared_request prepared = Some request ->
    machine_pending_contract model departures history core ->
    In departure (departures (lr_departure_time departure)) ->
    machine_resume_round model core departure = Some after ->
    machine_admitted_round model departures history core
      (LRServiceRequest (round_core_model_request_size model))
      (history ++ [machine_core_request model core]) after.

Theorem machine_admitted_round_sound model departures history core event history' after :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_history_wf model departures history core ->
  machine_admitted_round model departures history core event history' after ->
  lr_service_step (round_core_model_theta model) (round_core_model_rho model)
    event (round_core_service core) (round_core_service after) /\
  machine_history_wf model departures history' after.
Proof.
  intros Htheta Hrate Hsize Hdepart Hunique Hhistory Hround.
  destruct Hround as [history core prepared Hprepare Hrequest|
    history core prepared request departure after Hprepare Hrequest Hcontract Hin Hresume].
  - split; [apply lr_service_idle_step|].
    eapply machine_history_tick; [exact Hdepart|exact Hhistory|reflexivity|].
    simpl. eapply machine_prepare_round_no_request_counter; eauto.
  - eapply machine_generated_resume_sound; eauto.
Qed.

Theorem machine_admitted_round_executable model departures history core event history' after :
  machine_admitted_round model departures history core event history' after ->
  machine_begin_round model core = RoundCoreSuccess (MachineBoundary after) \/
  (machine_begin_round model core = RoundCoreSuccess (MachineAwait core) /\
    exists departure, In departure (departures (lr_departure_time departure)) /\
      machine_resume_round model core departure = Some after).
Proof.
  intros Hround. destruct Hround as [history core prepared Hprepare Hrequest|
    history core prepared request departure after Hprepare Hrequest Hcontract Hin Hresume].
  - left. pose proof (machine_begin_tick _ _ _ Hprepare Hrequest) as Hbegin.
    rewrite (machine_prepare_round_before _ _ _ Hprepare) in Hbegin; exact Hbegin.
  - right; split; [eapply machine_begin_miss; eauto|]. exists departure; auto.
Qed.

Inductive machine_admitted_run model departures :
    list lr_pending_request -> machine_round_core -> list lr_service_event ->
    list lr_pending_request -> machine_round_core -> Prop :=
| machine_admitted_run_nil history core :
    machine_admitted_run model departures history core [] history core
| machine_admitted_run_cons history core event middle_history middle rest final_history final :
    machine_admitted_round model departures history core event middle_history middle ->
    machine_admitted_run model departures middle_history middle rest final_history final ->
    machine_admitted_run model departures history core (event :: rest) final_history final.

Theorem machine_generated_run_sound model departures history core events final_history final :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_history_wf model departures history core ->
  machine_admitted_run model departures history core events final_history final ->
  lr_service_run (round_core_model_theta model) (round_core_model_rho model)
    events (round_core_service core) (round_core_service final) /\
  machine_history_wf model departures final_history final.
Proof.
  intros Htheta Hrate Hsize Hdepart Hunique Hhistory Hrun. revert Hhistory.
  induction Hrun; intros Hhistory.
  - split; [constructor|exact Hhistory].
  - destruct (machine_admitted_round_sound _ _ _ _ _ _ _
      Htheta Hrate Hsize Hdepart Hunique Hhistory H) as [Hstep Hmiddle].
    destruct (IHHrun Hmiddle) as [Hrest Hfinal]. split; [econstructor; eauto|exact Hfinal].
Qed.

Theorem machine_generated_run_embedding model departures history core events final_history final abstraction :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_history_wf model departures history core ->
  machine_admitted_run model departures history core events final_history final ->
  lr_embedding_gamma (round_core_model_theta model) (round_core_model_rho model)
    abstraction (round_core_service core) ->
  lr_embedding_gamma (round_core_model_theta model) (round_core_model_rho model)
    (lr_abstract_run (round_core_model_theta model) (round_core_model_rho model) events abstraction)
    (round_core_service final).
Proof.
  intros Htheta Hrate Hsize Hdepart Hunique Hhistory Hrun Hentry.
  destruct (machine_generated_run_sound _ _ _ _ _ _ _
    Htheta Hrate Hsize Hdepart Hunique Hhistory Hrun) as [Hservice _].
  eapply lr_embedding_run_sound; eauto.
Qed.

Theorem machine_generated_initial_embedding model departures registers entry events final_history final :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_admitted_run model departures [] (machine_round_initial model registers entry)
    events final_history final ->
  lr_embedding_gamma (round_core_model_theta model) (round_core_model_rho model)
    (lr_abstract_run (round_core_model_theta model) (round_core_model_rho model)
      events (lr_pair_principal (0, 0))) (round_core_service final).
Proof.
  intros Htheta Hrate Hsize Hdepart Hunique Hrun.
  eapply machine_generated_run_embedding; eauto using machine_history_initial.
  apply lr_embedding_initial.
Qed.

Print Assumptions machine_generated_pending_progress.
Print Assumptions machine_admitted_round_executable.
Print Assumptions machine_generated_run_sound.
Print Assumptions machine_generated_run_embedding.
Print Assumptions machine_generated_initial_embedding.

(* Converse adapters cover all successful public calls under the stated
   server admission. The proof relation does not select a favorable subset
   of executable successors. *)
Theorem machine_completed_tick_admitted model departures history core after :
  machine_begin_round model core = RoundCoreSuccess (MachineBoundary after) ->
  machine_admitted_round model departures history core LRServiceIdle history after.
Proof.
  unfold machine_begin_round.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest; [discriminate|].
  intros Hafter; inversion Hafter; subst after.
  rewrite (machine_prepare_round_before _ _ _ Hprepare).
  eapply machine_admitted_tick; eauto.
Qed.

Theorem machine_completed_resume_admitted model departures history core departure after :
  machine_pending_contract model departures history core ->
  In departure (departures (lr_departure_time departure)) ->
  machine_resume_round model core departure = Some after ->
  machine_admitted_round model departures history core
    (LRServiceRequest (round_core_model_request_size model))
    (history ++ [machine_core_request model core]) after.
Proof.
  intros Hcontract Hin Hresume.
  destruct (machine_resume_derived _ _ _ _ Hresume) as [prepared [request [Hprepare [Hrequest _]]]].
  eapply machine_admitted_resume; eauto.
Qed.

Print Assumptions machine_completed_tick_admitted.
Print Assumptions machine_completed_resume_admitted.
