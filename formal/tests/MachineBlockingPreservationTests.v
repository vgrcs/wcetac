(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Preserve the computed blocking successor and distinguish representation
   admission from source progress, snapshot provenance and LR admission. *)
From Stdlib Require Import List Bool ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineRetirement LRService LRSemantics LRPendingEvents LRRoundHistory
  MachineRequestTrace MachineRoundCore MachineBlocking MachineBlockingSoundness
  MachineRoundCache MachineRoundPreservation MachineBlockingPreservation
  MachineBlockingSoundnessTests.
Import ListNotations.
Local Open Scope Z_scope.

Example mbp_initial_representation : machine_round_representation_wf mbs_model mbs_initial.
Proof. apply machine_round_initial_representation_wf; vm_compute; reflexivity. Qed.

Example mbp_cold_begin_retains_incoming_representation :
  machine_round_representation_wf mbs_model
    (machine_blocking_core (MachineAwait mbs_initial)).
Proof.
  eapply machine_begin_preserves_representation_wf; [exact mbp_initial_representation|].
  vm_compute; reflexivity.
Qed.

Example mbp_observed_resume_retains_representation :
  machine_round_representation_wf mbs_model mbs_resumed.
Proof.
  eapply machine_resume_preserves_representation_wf;
    eauto using mbp_initial_representation, mbs_generated_resume_executes.
Qed.

Example mbp_following_idle_retains_representation :
  machine_round_representation_wf mbs_model mbs_idle.
Proof.
  exact (machine_begin_preserves_representation_wf _ _ _
    mbp_observed_resume_retains_representation mbs_generated_idle_executes).
Qed.

Example mbp_public_transition_retains_representation :
  machine_round_representation_wf mbs_model (machine_blocking_core (MachineBoundary mbs_resumed)).
Proof.
  eapply machine_transition_preserves_representation_wf with
    (before := MachineAwait mbs_initial) (input := Some mbs_departure).
  - exact mbp_initial_representation.
  - cbn [machine_transition]. now rewrite mbs_generated_resume_executes.
Qed.

Example mbp_generated_run_retains_representation :
  machine_round_representation_wf mbs_model mbs_idle.
Proof.
  eapply machine_admitted_run_preserves_representation_wf;
    eauto using mbp_initial_representation, mbs_two_round_run.
Qed.

Example mbp_same_run_retains_representation_history_and_service :
  machine_round_representation_wf mbs_model mbs_idle /\
  machine_history_wf mbs_model mbs_trace [mbs_request] mbs_idle /\
  lr_service_run 1 1 [LRServiceRequest 1;LRServiceIdle]
    (round_core_service mbs_initial) (round_core_service mbs_idle).
Proof.
  apply (machine_generated_initial_preserves_representation_and_history
    mbs_model mbs_trace mbs_registers 0 [LRServiceRequest 1;LRServiceIdle] [mbs_request] mbs_idle);
    try (vm_compute; reflexivity || discriminate).
  - apply mbs_singleton_coherent.
  - apply mbs_singleton_unique.
  - exact mbs_two_round_run.
Qed.

Example mbp_even_late_operational_resume_preserves_representation :
  exists after,
    machine_resume_round mbs_model mbs_initial mbs_late_departure = Some after /\
    machine_round_representation_wf mbs_model after.
Proof.
  destruct mbs_late_departure_can_resume_operationally as [after Hresume].
  exists after; split; [exact Hresume|].
  eapply machine_resume_preserves_representation_wf; eauto using mbp_initial_representation.
Qed.

Example mbp_representation_does_not_establish_lr_service :
  ~ machine_pending_contract mbs_model mbs_late_trace [] mbs_initial.
Proof. exact mbs_late_departure_has_no_pending_service_contract. Qed.

Definition mbp_bad_cache : machine_round_cache := fun _ => Some (99%nat,123).
Definition mbp_bad_cache_core := MachineRoundCore mbs_registers 0
  (round_core_slots mbs_initial) 0 0 mbp_bad_cache (round_core_service mbs_initial).

Example mbp_boolean_admission_alone_ignores_cache_values :
  machine_round_core_admitted mbs_model mbp_bad_cache_core = true.
Proof. vm_compute; reflexivity. Qed.

Example mbp_representation_rejects_the_overage_wrong_value_cache :
  ~ machine_round_representation_wf mbs_model mbp_bad_cache_core.
Proof.
  intros [_ [Hcache _]]. specialize (Hcache 0 99%nat 123 eq_refl).
  cbn [round_core_model_capacity mbs_model] in Hcache; lia.
Qed.

Definition mbp_overfull_cache : machine_round_cache := fun address =>
  if (0 <=? address) && (address <=? 4) then Some (0%nat,address) else None.
Definition mbp_overfull_core := MachineRoundCore mbs_registers 0
  (round_core_slots mbs_initial) 0 0 mbp_overfull_cache (round_core_service mbs_initial).

Example mbp_age_value_admission_does_not_assert_cache_cardinality :
  machine_round_representation_wf mbs_model mbp_overfull_core.
Proof.
  split; [vm_compute; reflexivity|]. split.
  - intros address age value H.
    change (mbp_overfull_cache address = Some (age,value)) in H.
    unfold mbp_overfull_cache in H.
    destruct (_ && _); [|discriminate]. inversion H; subst.
    split; [cbn [round_core_model_capacity mbs_model]; lia|reflexivity].
  - repeat constructor.
Qed.

Example mbp_five_resident_entries_can_pass_age_bounds_at_capacity_four :
  Forall (fun address => cache_hit mbp_overfull_cache address = true) [0;1;2;3;4] /\
  (round_core_model_capacity mbs_model < length [0;1;2;3;4])%nat.
Proof. vm_compute; repeat constructor. Qed.

Definition mbp_unproven_snapshot_task := MachineRoundTask
  (InstructionOccurrence 0 0) 4 RoundDI mbs_registers [] (fun _ => None).
Definition mbp_unproven_snapshot_core := MachineRoundCore mbs_registers 4
  (MachineRoundSlots (RoundActive mbp_unproven_snapshot_task)
    (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 1
  (fun _ => None) (lr_service_initial 1).

Example mbp_bounded_snapshot_admission_is_not_capture_provenance :
  machine_round_representation_wf mbs_model mbp_unproven_snapshot_core /\
  round_core_task_cache mbp_unproven_snapshot_task 0 = None.
Proof.
  split; [split|reflexivity].
  - vm_compute; reflexivity.
  - split; [intros address age value H; discriminate|].
    constructor; [intros address age value H; discriminate|]. repeat constructor.
Qed.

Definition mbp_max_address := 4294967288.
Definition mbp_boundary_model := MachineRoundModel
  (fun address => if Z.eqb address mbp_max_address
    then Some (RetirementNumeric (MachineMove R0 (MachineConstant 7))) else None)
  4 1 1 1.
Definition mbp_boundary_initial := machine_round_initial mbp_boundary_model mbs_registers mbp_max_address.
Definition mbp_boundary_prepared :=
  match machine_prepare_round mbp_boundary_model mbp_boundary_initial with
  | RoundCoreSuccess prepared => prepared
  | RoundCoreUnknown _ => MachineRoundPrepared mbp_boundary_initial mbp_boundary_initial None [] end.
Definition mbp_boundary_after := machine_round_prepared_after mbp_boundary_prepared.

Example mbp_last_supported_issue_is_successful :
  machine_prepare_round mbp_boundary_model mbp_boundary_initial = RoundCoreSuccess mbp_boundary_prepared.
Proof. vm_compute; reflexivity. Qed.

Example mbp_last_supported_issue_preserves_representation :
  machine_round_representation_wf mbp_boundary_model mbp_boundary_after.
Proof.
  apply (machine_prepare_round_representation_wf mbp_boundary_model
    mbp_boundary_initial mbp_boundary_prepared).
  - apply machine_round_initial_representation_wf; vm_compute; reflexivity.
  - exact mbp_last_supported_issue_is_successful.
Qed.

Example mbp_last_supported_issue_advances_to_unsupported_fetch_boundary :
  round_core_fetch_pc mbp_boundary_after = 4294967292.
Proof. vm_compute; reflexivity. Qed.

Example mbp_boundary_preservation_is_not_next_round_progress :
  machine_prepare_round mbp_boundary_model mbp_boundary_after = RoundCoreUnknown RoundUnsupportedAddress.
Proof. vm_compute; reflexivity. Qed.

Example mbp_initial_representation_does_not_assert_entry_alignment :
  machine_round_representation_wf mbs_model (machine_round_initial mbs_model mbs_registers 1).
Proof. apply machine_round_initial_representation_wf; vm_compute; reflexivity. Qed.

Example mbp_unaligned_entry_is_still_unknown_when_execution_is_requested :
  machine_begin_round mbs_model (machine_round_initial mbs_model mbs_registers 1) =
    RoundCoreUnknown RoundUnsupportedAddress.
Proof. vm_compute; reflexivity. Qed.

Print Assumptions mbp_same_run_retains_representation_history_and_service.
Print Assumptions mbp_bounded_snapshot_admission_is_not_capture_provenance.
Print Assumptions mbp_last_supported_issue_preserves_representation.
