(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Preservation for the public blocking interface. Successful preparation
   computes every successor field; the only extra publication is a service
   clock/block update. These results retain the current core admission and
   cache age/value representation invariants through that update and through
   finite admitted runs. They do not identify arbitrary admitted cores with
   reachable architectural states, prove source exhaustion terminates, or
   turn the independent LR service contract into an executable check. *)
From Stdlib Require Import List Bool Arith QArith Qminmax Lqa Lia.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRPendingStreams
  LRDepartureIdentity LRRoundHistory
  MachineRoundCore MachineBlocking MachineBlockingSoundness
  MachineRoundFacts MachineRoundCache MachineRoundPreservation.
Import ListNotations.
Local Open Scope Q_scope.

Definition machine_blocking_core state := match state with
| MachineBoundary core | MachineAwait core => core end.

Lemma machine_blocking_admitted_service_nonnegative model core :
  machine_round_core_admitted model core = true ->
  0 <= lr_service_clock (round_core_service core) /\
  0 <= lr_busy_work (lr_service_block (round_core_service core)).
Proof.
  unfold machine_round_core_admitted.
  rewrite !andb_true_iff. intros H.
  split; apply Qle_bool_iff; tauto.
Qed.

Lemma machine_blocking_set_service_admitted model core service :
  machine_round_core_admitted model core = true ->
  0 <= lr_service_clock service -> 0 <= lr_busy_work (lr_service_block service) ->
  machine_round_core_admitted model (machine_round_set_service core service) = true.
Proof.
  intros Hcore Hclock Hwork.
  apply Qle_bool_iff in Hclock,Hwork.
  unfold machine_round_core_admitted in *.
  cbn [machine_round_set_service round_core_registers round_core_service round_core_slots] in *.
  rewrite !andb_true_iff in *.
  repeat split; tauto.
Qed.

Lemma machine_blocking_tick_nonnegative service :
  0 <= lr_service_clock service -> 0 <= lr_busy_work (lr_service_block service) ->
  0 <= lr_service_clock (machine_round_tick service) /\
  0 <= lr_busy_work (lr_service_block (machine_round_tick service)).
Proof.
  intros Hclock Hwork; split;
    cbn [machine_round_tick lr_service_clock lr_service_block]; lra.
Qed.

Lemma machine_blocking_resume_nonnegative rho service request departure :
  0 <= lr_service_clock service -> 0 <= lr_busy_work (lr_service_block service) ->
  0 <= lr_pending_size request ->
  0 <= lr_service_clock (lr_round_after rho service request departure) /\
  0 <= lr_busy_work (lr_service_block (lr_round_after rho service request departure)).
Proof.
  intros Hclock Hwork Hsize. split;
    cbn [lr_round_after lr_service_clock lr_service_block].
  - pose proof (Q.le_max_l (lr_service_clock service + 1) (lr_departure_time departure)); lra.
  - apply lr_busy_extend_nonnegative; assumption.
Qed.

Theorem machine_begin_preserves_admitted model core state :
  machine_begin_round model core = RoundCoreSuccess state ->
  machine_round_core_admitted model (machine_blocking_core state) = true.
Proof.
  unfold machine_begin_round.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hcore _]].
  destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest.
  - intros H; inversion H; subst state; exact Hcore.
  - intros H; inversion H; subst state. cbn [machine_blocking_core].
    rewrite (machine_prepare_round_before _ _ _ Hprepare).
    destruct (machine_blocking_admitted_service_nonnegative _ _ Hcore) as [Hclock Hwork].
    destruct (machine_blocking_tick_nonnegative _ Hclock Hwork) as [Hclock' Hwork'].
    apply machine_blocking_set_service_admitted; auto.
    eapply machine_prepare_round_admitted; eauto.
Qed.

Theorem machine_resume_preserves_admitted model core departure after :
  machine_resume_round model core departure = Some after ->
  machine_round_core_admitted model after = true.
Proof.
  intros Hresume.
  destruct (machine_resume_derived _ _ _ _ Hresume)
    as [prepared [request [Hprepare [Hrequest [Hid [Htime ->]]]]]].
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [Hmodel [Hcore _]].
  apply machine_round_model_admitted_spec in Hmodel as [_ [_ Hsize]].
  destruct (machine_prepare_round_request _ _ _ _ Hprepare Hrequest) as [-> _].
  rewrite (machine_prepare_round_before _ _ _ Hprepare).
  destruct (machine_blocking_admitted_service_nonnegative _ _ Hcore) as [Hclock Hwork].
  assert (Hsize' : 0 <= round_core_model_request_size model) by lra.
  destruct (machine_blocking_resume_nonnegative (round_core_model_rho model)
    (round_core_service core) (machine_core_request model core) departure Hclock Hwork Hsize')
    as [Hclock' Hwork'].
  apply machine_blocking_set_service_admitted; auto.
  eapply machine_prepare_round_admitted; eauto.
Qed.

Lemma machine_blocking_set_service_representation_wf model core service :
  machine_round_representation_wf model core ->
  0 <= lr_service_clock service -> 0 <= lr_busy_work (lr_service_block service) ->
  machine_round_representation_wf model (machine_round_set_service core service).
Proof.
  intros [Hcore Hcache] Hclock Hwork. split.
  - apply machine_blocking_set_service_admitted; assumption.
  - apply machine_round_caches_set_service; exact Hcache.
Qed.

Theorem machine_begin_preserves_representation_wf model core state :
  machine_round_representation_wf model core ->
  machine_begin_round model core = RoundCoreSuccess state ->
  machine_round_representation_wf model (machine_blocking_core state).
Proof.
  intros Hwf. unfold machine_begin_round.
  destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
  destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest.
  - intros H; inversion H; subst state; exact Hwf.
  - intros H; inversion H; subst state. cbn [machine_blocking_core].
    rewrite (machine_prepare_round_before _ _ _ Hprepare).
    destruct (machine_blocking_admitted_service_nonnegative _ _ (proj1 Hwf)) as [Hclock Hwork].
    destruct (machine_blocking_tick_nonnegative _ Hclock Hwork) as [Hclock' Hwork'].
    apply machine_blocking_set_service_representation_wf; auto.
    eapply machine_prepare_round_representation_wf; eauto.
Qed.

Theorem machine_resume_preserves_representation_wf model core departure after :
  machine_round_representation_wf model core ->
  machine_resume_round model core departure = Some after ->
  machine_round_representation_wf model after.
Proof.
  intros Hwf Hresume.
  destruct (machine_resume_derived _ _ _ _ Hresume)
    as [prepared [request [Hprepare [Hrequest [Hid [Htime ->]]]]]].
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [Hmodel [Hcore _]].
  apply machine_round_model_admitted_spec in Hmodel as [_ [_ Hsize]].
  destruct (machine_prepare_round_request _ _ _ _ Hprepare Hrequest) as [-> _].
  rewrite (machine_prepare_round_before _ _ _ Hprepare).
  destruct (machine_blocking_admitted_service_nonnegative _ _ Hcore) as [Hclock Hwork].
  assert (Hsize' : 0 <= round_core_model_request_size model) by lra.
  destruct (machine_blocking_resume_nonnegative (round_core_model_rho model)
    (round_core_service core) (machine_core_request model core) departure Hclock Hwork Hsize')
    as [Hclock' Hwork'].
  apply machine_blocking_set_service_representation_wf; auto.
  eapply machine_prepare_round_representation_wf; eauto.
Qed.

Theorem machine_transition_preserves_admitted model input before after :
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_round_core_admitted model (machine_blocking_core after) = true.
Proof.
  destruct input as [departure|], before as [core|core]; cbn [machine_transition];
    try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intros H; inversion H; subst after. eapply machine_resume_preserves_admitted; eauto.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intros H; inversion H; subst after. eapply machine_begin_preserves_admitted; eauto.
Qed.

Theorem machine_transition_preserves_representation_wf model input before after :
  machine_round_representation_wf model (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_round_representation_wf model (machine_blocking_core after).
Proof.
  destruct input as [departure|], before as [core|core]; cbn [machine_transition machine_blocking_core];
    intros Hwf; try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intros H; inversion H; subst after. eapply machine_resume_preserves_representation_wf; eauto.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intros H; inversion H; subst after. eapply machine_begin_preserves_representation_wf; eauto.
Qed.

Theorem machine_admitted_round_preserves_representation_wf
    model departures history core event final_history after :
  machine_round_representation_wf model core ->
  machine_admitted_round model departures history core event final_history after ->
  machine_round_representation_wf model after.
Proof.
  intros Hwf Hround.
  destruct (machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
    as [Hbegin|[_ [departure [_ Hresume]]]].
  - exact (machine_begin_preserves_representation_wf _ _ _ Hwf Hbegin).
  - eapply machine_resume_preserves_representation_wf; eauto.
Qed.

Theorem machine_admitted_run_preserves_representation_wf
    model departures history core events final_history after :
  machine_round_representation_wf model core ->
  machine_admitted_run model departures history core events final_history after ->
  machine_round_representation_wf model after.
Proof.
  intros Hwf Hrun. revert Hwf. induction Hrun; intros Hwf; [exact Hwf|].
  apply IHHrun. eapply machine_admitted_round_preserves_representation_wf; eauto.
Qed.

(* Structural preservation needs no timing bound or assumed compatible
   schedule. Composing it with generated history/service soundness gives all
   three invariants of the same finite executable run. *)
Theorem machine_generated_run_preserves_representation_and_history
    model departures history core events final_history after :
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_round_representation_wf model core ->
  machine_history_wf model departures history core ->
  machine_admitted_run model departures history core events final_history after ->
  machine_round_representation_wf model after /\
  machine_history_wf model departures final_history after /\
  lr_service_run (round_core_model_theta model) (round_core_model_rho model)
    events (round_core_service core) (round_core_service after).
Proof.
  intros Htheta Hrate Hsize Hdepart Hunique Hwf Hhistory Hrun.
  destruct (machine_generated_run_sound _ _ _ _ _ _ _
    Htheta Hrate Hsize Hdepart Hunique Hhistory Hrun) as [Hservice HfinalHistory].
  split; [eapply machine_admitted_run_preserves_representation_wf; eauto|].
  auto.
Qed.

Theorem machine_generated_initial_preserves_representation_and_history
    model departures registers entry events final_history after :
  machine_round_file_admitted registers = true ->
  0 <= round_core_model_theta model -> 0 < round_core_model_rho model ->
  0 < round_core_model_request_size model ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_admitted_run model departures [] (machine_round_initial model registers entry)
    events final_history after ->
  machine_round_representation_wf model after /\
  machine_history_wf model departures final_history after /\
  lr_service_run (round_core_model_theta model) (round_core_model_rho model)
    events (lr_service_initial (round_core_model_theta model)) (round_core_service after).
Proof.
  intros Hfile Htheta Hrate Hsize Hdepart Hunique Hrun.
  eapply (machine_generated_run_preserves_representation_and_history model departures []
    (machine_round_initial model registers entry) events final_history after);
    eauto using machine_history_initial.
  now apply machine_round_initial_representation_wf.
Qed.

Print Assumptions machine_begin_preserves_admitted.
Print Assumptions machine_resume_preserves_representation_wf.
Print Assumptions machine_transition_preserves_representation_wf.
Print Assumptions machine_admitted_run_preserves_representation_wf.
Print Assumptions machine_generated_initial_preserves_representation_and_history.
