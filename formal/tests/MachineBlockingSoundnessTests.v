(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   These fixtures connect generated transitions to the independent service
   contract.  A departure is an observed event, not a promised finish stored
   in a pending task.  Successful operational resume alone does not establish
   LR admission; the deliberately late trace below separates those claims. *)
From Stdlib Require Import List ZArith QArith Qminmax Lqa.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRetirement
  LRService LRCompletion LRSemantics LRPendingEvents LRPendingOwnership
  LRPendingStreams LRDepartureIdentity LRRoundHistory LRAbstraction LRStateDomain
  MachineRequestTrace MachineRoundCore MachineBlocking MachineBlockingSoundness.
Import ListNotations.
Local Open Scope Q_scope.

Definition mbs_image (address : Z) :=
  if Z.eqb address 0 then Some (RetirementNumeric (MachineMove R0 (MachineConstant 7)))
  else None.
Definition mbs_model := MachineRoundModel mbs_image 4 1 1 1.
Definition mbs_registers : register_file Z := fun _ => 0%Z.
Definition mbs_initial := machine_round_initial mbs_model mbs_registers 0%Z.
Definition mbs_request := machine_core_request mbs_model mbs_initial.
Definition mbs_departure := LRDepartureEvent 0 0.
Definition mbs_trace := machine_departure_observation [mbs_departure].
Definition mbs_prepared :=
  match machine_prepare_round mbs_model mbs_initial with
  | RoundCoreSuccess prepared => prepared
  | RoundCoreUnknown _ => MachineRoundPrepared mbs_initial mbs_initial None []
  end.
Definition mbs_resumed :=
  match machine_resume_round mbs_model mbs_initial mbs_departure with
  | Some core => core | None => mbs_initial end.
Definition mbs_idle :=
  match machine_begin_round mbs_model mbs_resumed with
  | RoundCoreSuccess (MachineBoundary core) => core | _ => mbs_resumed end.

Lemma mbs_singleton_coherent departure :
  lr_departure_prefix_coherent (machine_departure_observation [departure]).
Proof.
  intros earlier later Htime. unfold machine_departure_observation; simpl.
  destruct (Qle_bool (lr_departure_time departure) earlier) eqn:Hearly;
    destruct (Qle_bool (lr_departure_time departure) later) eqn:Hlate.
  - exists []; reflexivity.
  - apply Qle_bool_iff in Hearly.
    assert (Htrue : Qle_bool (lr_departure_time departure) later = true)
      by (apply Qle_bool_iff; lra). congruence.
  - exists [departure]; reflexivity.
  - exists []; reflexivity.
Qed.

Lemma mbs_singleton_unique departure :
  lr_departure_ids_unique (machine_departure_observation [departure]).
Proof.
  intros time. unfold machine_departure_observation; simpl.
  destruct (Qle_bool (lr_departure_time departure) time); simpl;
    repeat constructor; simpl; tauto.
Qed.

Example mbs_initial_generated_prepare :
  machine_prepare_round mbs_model mbs_initial = RoundCoreSuccess mbs_prepared.
Proof. vm_compute; reflexivity. Qed.

Example mbs_initial_generated_request :
  machine_round_prepared_request mbs_prepared = Some mbs_request.
Proof. vm_compute; reflexivity. Qed.

Example mbs_departure_is_actual : In mbs_departure (mbs_trace (lr_departure_time mbs_departure)).
Proof. vm_compute; auto. Qed.

Lemma mbs_trace_causal : lr_event_departures_causal [mbs_request] mbs_trace.
Proof.
  intros request [<-|[]] time departure Hin Hid.
  unfold mbs_trace,machine_departure_observation in Hin.
  apply filter_In in Hin as [[<-|[]] _]. vm_compute; discriminate.
Qed.

Lemma mbs_generated_service_complete time :
  0 <= time ->
  lr_stream_service 1 (machine_core_arrivals mbs_model [] mbs_initial) mbs_trace
    (lr_stream_selected_owner 1 [] mbs_request) time == 1.
Proof.
  intros Htime. assert (Hseen : Qle_bool 0 time = true) by (apply Qle_bool_iff; exact Htime).
  unfold lr_stream_service,lr_stream_catalogue,machine_core_arrivals,machine_core_request,
    machine_request_observation,mbs_model,mbs_initial,machine_round_initial,
    lr_round_request,mbs_trace,machine_departure_observation.
  cbn. rewrite Hseen. cbn. rewrite Hseen.
  unfold existsb,mbs_departure; cbn. rewrite Hseen; reflexivity.
Qed.

Example mbs_pending_contract_holds : machine_pending_contract mbs_model mbs_trace [] mbs_initial.
Proof.
  split; [exact mbs_trace_causal|].
  intros time Hbase Hpending.
  change (0 <= time) in Hbase.
  change (lr_stream_service 1 (machine_core_arrivals mbs_model [] mbs_initial)
    mbs_trace (lr_stream_selected_owner 1 [] mbs_request) time < 1) in Hpending.
  rewrite (mbs_generated_service_complete time Hbase) in Hpending; lra.
Qed.

Example mbs_generated_pending_has_existing_bounded_resume :
  exists departure after,
    In departure (mbs_trace (lr_departure_time departure)) /\
    lr_departure_id departure = 0%nat /\
    lr_departure_time departure <= 2 /\
    machine_begin_round mbs_model mbs_initial = RoundCoreSuccess (MachineAwait mbs_initial) /\
    machine_resume_round mbs_model mbs_initial departure = Some after /\
    lr_service_clock (round_core_service after) <= 2 /\
    lr_service_step 1 1 (LRServiceRequest 1) (round_core_service mbs_initial)
      (round_core_service after) /\
    machine_history_wf mbs_model mbs_trace [mbs_request] after.
Proof.
  exact (machine_generated_pending_progress mbs_model mbs_trace [] mbs_initial
    mbs_prepared mbs_request ltac:(vm_compute; discriminate) ltac:(vm_compute; reflexivity)
    ltac:(vm_compute; reflexivity) (mbs_singleton_coherent _) (mbs_singleton_unique _)
    (machine_departure_observation_visible _) (machine_history_initial _ _ _ _)
    mbs_pending_contract_holds mbs_initial_generated_prepare mbs_initial_generated_request).
Qed.

Example mbs_generated_resume_executes :
  machine_resume_round mbs_model mbs_initial mbs_departure = Some mbs_resumed.
Proof. vm_compute; reflexivity. Qed.

Example mbs_generated_resume_is_admitted :
  machine_admitted_round mbs_model mbs_trace [] mbs_initial (LRServiceRequest 1)
    [mbs_request] mbs_resumed.
Proof.
  eapply machine_completed_resume_admitted;
    eauto using mbs_pending_contract_holds,mbs_departure_is_actual,mbs_generated_resume_executes.
Qed.

Example mbs_generated_idle_executes :
  machine_begin_round mbs_model mbs_resumed = RoundCoreSuccess (MachineBoundary mbs_idle).
Proof. vm_compute; reflexivity. Qed.

Example mbs_generated_idle_keeps_history :
  machine_admitted_round mbs_model mbs_trace [mbs_request] mbs_resumed LRServiceIdle
    [mbs_request] mbs_idle.
Proof. apply machine_completed_tick_admitted; exact mbs_generated_idle_executes. Qed.

Example mbs_two_round_run :
  machine_admitted_run mbs_model mbs_trace [] mbs_initial [LRServiceRequest 1;LRServiceIdle]
    [mbs_request] mbs_idle.
Proof.
  econstructor; [exact mbs_generated_resume_is_admitted|].
  econstructor; [exact mbs_generated_idle_keeps_history|constructor].
Qed.

Example mbs_run_preserves_service_and_history :
  lr_service_run 1 1 [LRServiceRequest 1;LRServiceIdle]
    (round_core_service mbs_initial) (round_core_service mbs_idle) /\
  machine_history_wf mbs_model mbs_trace [mbs_request] mbs_idle.
Proof.
  apply (machine_generated_run_sound mbs_model mbs_trace [] mbs_initial
    [LRServiceRequest 1;LRServiceIdle] [mbs_request] mbs_idle);
    try (vm_compute; reflexivity || discriminate).
  - apply mbs_singleton_coherent.
  - apply mbs_singleton_unique.
  - apply machine_history_initial.
  - exact mbs_two_round_run.
Qed.

Example mbs_run_has_calculated_abstract_bound :
  lr_embedding_gamma 1 1
    (lr_abstract_run 1 1 [LRServiceRequest 1;LRServiceIdle] (lr_pair_principal (0,0)))
    (round_core_service mbs_idle).
Proof.
  apply (machine_generated_initial_embedding mbs_model mbs_trace mbs_registers 0%Z
    [LRServiceRequest 1;LRServiceIdle] [mbs_request] mbs_idle);
    try (vm_compute; reflexivity || discriminate).
  - apply mbs_singleton_coherent.
  - apply mbs_singleton_unique.
  - exact mbs_two_round_run.
Qed.

Example mbs_service_clock_does_not_wait_for_envelope :
  lr_service_clock (round_core_service mbs_resumed) == 1 /\
  lr_service_envelope 1 1 (round_core_service mbs_resumed) == 2 /\
  lr_service_clock (round_core_service mbs_resumed) <
    lr_service_envelope 1 1 (round_core_service mbs_resumed).
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mbs_idle_preserves_busy_history_not_just_clock :
  lr_service_clock (round_core_service mbs_idle) == 2 /\
  lr_service_block (round_core_service mbs_idle) = lr_service_block (round_core_service mbs_resumed) /\
  round_core_next_request mbs_idle = 1%nat.
Proof. vm_compute; repeat split; reflexivity. Qed.

Definition mbs_late_departure := LRDepartureEvent 0 4.
Definition mbs_late_trace := machine_departure_observation [mbs_late_departure].

Example mbs_late_trace_has_coherent_unique_visible_events :
  lr_departure_prefix_coherent mbs_late_trace /\
  lr_departure_ids_unique mbs_late_trace /\
  machine_departures_visible mbs_late_trace.
Proof.
  repeat split; try apply mbs_singleton_coherent; try apply mbs_singleton_unique;
    apply machine_departure_observation_visible.
Qed.

Example mbs_late_departure_can_resume_operationally :
  exists after, machine_resume_round mbs_model mbs_initial mbs_late_departure = Some after.
Proof. eexists; vm_compute; reflexivity. Qed.

Example mbs_late_departure_has_no_pending_service_contract :
  ~ machine_pending_contract mbs_model mbs_late_trace [] mbs_initial.
Proof.
  intros [_ Hservice]. specialize (Hservice 2).
  vm_compute in Hservice. specialize (Hservice ltac:(discriminate) ltac:(reflexivity)).
  exact (Hservice eq_refl).
Qed.

Example mbs_late_departure_cannot_be_an_admitted_request after :
  ~ machine_admitted_round mbs_model mbs_late_trace [] mbs_initial (LRServiceRequest 1)
      [mbs_request] after.
Proof.
  intros Hround. inversion Hround; subst.
  apply mbs_late_departure_has_no_pending_service_contract; assumption.
Qed.

Print Assumptions mbs_generated_pending_has_existing_bounded_resume.
Print Assumptions mbs_run_preserves_service_and_history.
Print Assumptions mbs_run_has_calculated_abstract_bound.
Print Assumptions mbs_late_departure_cannot_be_an_admitted_request.
