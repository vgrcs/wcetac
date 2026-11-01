(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Executable preparation tests. Chaining prepared cores below exercises stage
   bookkeeping only; the blocking adapter separately publishes LR time. *)
From Stdlib Require Import List ZArith QArith Bool.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineRetirement LRService LRSemantics LRPendingEvents MachineRoundCore.
Import ListNotations.
Local Open Scope Z_scope.

Definition round_test_zero : register_file Z := fun _ => 0.
Definition round_test_add := MachineBinary MachineAdd R0 R0 (MachineConstant 1).
Definition round_test_move := MachineMove R1 (MachineRegister R0).
Definition round_test_single_image address :=
  if Z.eqb address 0 then Some (RetirementNumeric round_test_add) else None.
Definition round_test_two_image address :=
  if Z.eqb address 0 then Some (RetirementNumeric round_test_add)
  else if Z.eqb address 4 then Some (RetirementNumeric round_test_move) else None.
Definition round_test_model := MachineRoundModel round_test_single_image 2 2 1 1.
Definition round_test_two_model := MachineRoundModel round_test_two_image 2 2 1 1.
Definition round_test_cold := machine_round_initial round_test_model round_test_zero 0.
Definition round_test_observe {A : Type} (f : machine_round_prepared -> A) result :=
  match result with RoundCoreSuccess prepared => Some (f prepared) | RoundCoreUnknown _ => None end.
Definition round_test_advance model core := match machine_prepare_round model core with
  | RoundCoreSuccess prepared => machine_round_prepared_after prepared | RoundCoreUnknown _ => core end.
Definition round_test_phase slot := match slot with
  | RoundActive task => Some (round_core_task_phase task) | _ => None end.
Definition round_test_operand slot name := match slot with
  | RoundActive task => Some (register_read (round_core_task_operands task) name) | _ => None end.
Definition round_test_results slot := match slot with
  | RoundActive task => Some (round_core_task_results task) | _ => None end.
Definition round_test_with_registers core registers := MachineRoundCore registers (round_core_fetch_pc core)
  (round_core_slots core) (round_core_next_issue core) (round_core_next_request core)
  (round_core_cache core) (round_core_service core).
Definition round_test_task phase serial address operands results :=
  MachineRoundTask (InstructionOccurrence serial address) (address+4) phase operands results (fun _ => None).
Definition round_test_core registers slots nextIssue fetchPc :=
  MachineRoundCore registers fetchPc slots nextIssue 7 (fun _ => None) (lr_service_initial 2).

Example round_cold_issue_has_fresh_request :
  round_test_observe (fun p => (machine_round_prepared_request p,
    machine_round_prepared_events p, round_core_next_issue (machine_round_prepared_after p),
    round_core_next_request (machine_round_prepared_after p)))
    (machine_prepare_round round_test_model round_test_cold) =
    Some (Some (LRPendingRequest 0 0 0 1), [RoundFetchObservation (InstructionOccurrence 0 0) false],1%nat,1%nat).
Proof. vm_compute; reflexivity. Qed.
Example round_cold_issue_does_not_publish_finish :
  round_test_observe (fun p => lr_service_clock (round_core_service (machine_round_prepared_after p)))
    (machine_prepare_round round_test_model round_test_cold) = Some 0%Q.
Proof. vm_compute; reflexivity. Qed.
Example round_cold_issue_records_sequential_pc :
  round_test_observe (fun p => (round_core_fetch_pc (machine_round_prepared_after p),
    round_test_phase (round_core_slot0 (round_core_slots (machine_round_prepared_after p))),
    round_test_operand (round_core_slot0 (round_core_slots (machine_round_prepared_after p))) PC))
    (machine_prepare_round round_test_model round_test_cold) = Some (4,Some RoundMissFI,Some 4).
Proof. vm_compute; reflexivity. Qed.
Example round_issue_publishes_exact_cache_once :
  round_test_observe (fun p => round_core_cache (machine_round_prepared_after p) 0)
    (machine_prepare_round round_test_model round_test_cold) = Some (Some (0%nat,0)).
Proof. vm_compute; reflexivity. Qed.

Definition round_test_warm := MachineRoundCore round_test_zero 0 (round_core_slots round_test_cold)
  0 0 (cache_concrete_access Z.eq_dec 2 (fun address : Z => address) (fun _ => None) 0)
  (lr_service_initial 2).
Example round_warm_issue_uses_di_without_request :
  round_test_observe (fun p => (machine_round_prepared_request p,
    round_test_phase (round_core_slot0 (round_core_slots (machine_round_prepared_after p)))))
    (machine_prepare_round round_test_model round_test_warm) = Some (None,Some RoundDI).
Proof. vm_compute; reflexivity. Qed.
Definition round_test_first_miss := round_test_advance round_test_model round_test_cold.
Example round_miss_fi_progression_is_not_reissued :
  round_test_observe (fun p => (machine_round_prepared_request p,machine_round_prepared_events p,
    round_core_next_issue (machine_round_prepared_after p), round_core_cache (machine_round_prepared_after p) 0,
    round_test_phase (round_core_slot0 (round_core_slots (machine_round_prepared_after p)))))
    (machine_prepare_round round_test_model round_test_first_miss) =
    Some (None,[],1%nat,Some (0%nat,0),Some RoundDI).
Proof. vm_compute; reflexivity. Qed.
Example round_miss_fi_may_coexist_with_a_distinct_new_miss :
  round_test_observe (fun p => (machine_round_prepared_request p,machine_round_prepared_events p,
    round_test_phase (round_core_slot0 (round_core_slots (machine_round_prepared_after p)))))
    (machine_prepare_round round_test_two_model round_test_first_miss) =
    Some (Some (LRPendingRequest 1 0 0 1),[RoundFetchObservation (InstructionOccurrence 1 4) false],Some RoundDI).
Proof. vm_compute; reflexivity. Qed.

Definition round_test_di := round_test_advance round_test_model round_test_first_miss.
Definition round_test_updated_file := register_write (register_write round_test_zero R0 10) R15 900.
Definition round_test_decode_core := round_test_with_registers round_test_di round_test_updated_file.
Example round_decode_imports_current_operands_and_own_pc :
  round_test_observe (fun p =>
    let slot := round_core_slot0 (round_core_slots (machine_round_prepared_after p)) in
    (round_test_phase slot,round_test_operand slot R0,round_test_operand slot R15))
    (machine_prepare_round round_test_model round_test_decode_core) = Some (Some RoundEX,Some 10,Some 4).
Proof. vm_compute; reflexivity. Qed.
Definition round_test_ex := round_test_advance round_test_model round_test_decode_core.
Definition round_test_current := register_write (register_write round_test_zero R0 20) R3 99.
Definition round_test_execute_core := round_test_with_registers round_test_ex round_test_current.
Example round_execute_uses_captured_operand_environment :
  round_test_observe (fun p => (round_test_results (round_core_slot0 (round_core_slots (machine_round_prepared_after p))),
    register_read (round_core_registers (machine_round_prepared_after p)) R0))
    (machine_prepare_round round_test_model round_test_execute_core) = Some (Some [(R0,11)],20).
Proof. vm_compute; reflexivity. Qed.
Definition round_test_mem := round_test_advance round_test_model round_test_execute_core.
Example round_retirement_commits_only_explicit_results_and_pc :
  round_test_observe (fun p => let registers := round_core_registers (machine_round_prepared_after p) in
    (register_read registers R0,register_read registers R3,register_read registers R15,
     round_core_fetch_pc (machine_round_prepared_after p)))
    (machine_prepare_round round_test_model round_test_mem) = Some (11,99,4,4).
Proof. vm_compute; reflexivity. Qed.
Example round_retired_slot_is_old_done_not_same_round_issue :
  round_test_observe (fun p => (round_core_slot0 (round_core_slots (machine_round_prepared_after p)),
    machine_round_prepared_fetch p,round_core_next_issue (machine_round_prepared_after p)))
    (machine_prepare_round round_test_model round_test_mem) = Some (RoundReusable RoundOldDone,None,1%nat).
Proof. vm_compute; reflexivity. Qed.

Definition round_test_reuse_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady) (RoundReusable RoundOldDone)) 9 0.
Example round_old_done_has_reuse_priority_over_ready :
  round_test_observe (fun p => (round_test_phase (round_core_slot0 (round_core_slots (machine_round_prepared_after p))),
    round_test_phase (round_core_slot2 (round_core_slots (machine_round_prepared_after p))),
    machine_round_prepared_fetch p))
    (machine_prepare_round round_test_model round_test_reuse_core) =
    Some (None,Some RoundMissFI,Some (InstructionOccurrence 9 0,false)).
Proof. vm_compute; reflexivity. Qed.
Example round_global_request_serial_is_distinct_from_instruction_serial :
  round_test_observe (fun p => (machine_round_prepared_request p,machine_round_prepared_fetch p))
    (machine_prepare_round round_test_model round_test_reuse_core) =
    Some (Some (LRPendingRequest 7 0 0 1),Some (InstructionOccurrence 9 0,false)).
Proof. vm_compute; reflexivity. Qed.

Definition round_test_mem_task := round_test_task RoundMEM 0 0 round_test_zero [(R0,1)].
Definition round_test_di_task := round_test_task RoundDI 1 4 round_test_zero [].
Definition round_test_hazard_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive round_test_mem_task) (RoundActive round_test_di_task)
    (RoundReusable RoundReady)) 2 8.
Example round_decode_stalls_on_incoming_retirement_dependencies :
  round_test_observe (fun p => (round_test_phase (round_core_slot1 (round_core_slots (machine_round_prepared_after p))),
    register_read (round_core_registers (machine_round_prepared_after p)) R0))
    (machine_prepare_round round_test_two_model round_test_hazard_core) = Some (Some RoundDI,1).
Proof. vm_compute; reflexivity. Qed.
Example round_decode_retries_with_newly_committed_registers :
  round_test_observe (fun p => (round_test_phase (round_core_slot1 (round_core_slots (machine_round_prepared_after p))),
    round_test_operand (round_core_slot1 (round_core_slots (machine_round_prepared_after p))) R0))
    (machine_prepare_round round_test_two_model (round_test_advance round_test_two_model round_test_hazard_core)) =
    Some (Some RoundEX,Some 1).
Proof. vm_compute; reflexivity. Qed.
Definition round_test_issue_retire_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive round_test_mem_task) (RoundReusable RoundReady)
    (RoundReusable RoundReady)) 1 4.
Example round_issue_precedes_retirement_observation :
  round_test_observe (fun p => match machine_round_prepared_events p with
    | [RoundFetchObservation fresh hit;RoundRetireObservation old target _] => Some (fresh,hit,old,target)
    | _ => None end) (machine_prepare_round round_test_two_model round_test_issue_retire_core) =
    Some (Some (InstructionOccurrence 1 4,false,InstructionOccurrence 0 0,4)).
Proof. vm_compute; reflexivity. Qed.
Example round_new_retirement_slot_cannot_take_the_fresh_issue :
  round_test_observe (fun p => (round_core_slot0 (round_core_slots (machine_round_prepared_after p)),
    round_test_phase (round_core_slot1 (round_core_slots (machine_round_prepared_after p)))))
    (machine_prepare_round round_test_two_model round_test_issue_retire_core) =
    Some (RoundReusable RoundOldDone,Some RoundMissFI).
Proof. vm_compute; reflexivity. Qed.

Definition round_test_oldest_core := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundDI 2 0 round_test_zero []))
    (RoundActive (round_test_task RoundDI 1 4 round_test_zero [])) (RoundReusable RoundReady)) 3 8.
Example round_decode_uses_serial_age_not_slot_position :
  round_test_observe (fun p => (round_test_phase (round_core_slot0 (round_core_slots (machine_round_prepared_after p))),
    round_test_phase (round_core_slot1 (round_core_slots (machine_round_prepared_after p)))))
    (machine_prepare_round round_test_two_model round_test_oldest_core) = Some (Some RoundDI,Some RoundEX).
Proof. vm_compute; reflexivity. Qed.
Example round_repeated_address_keeps_distinct_live_occurrences :
  round_test_observe (fun p => (round_test_phase (round_core_slot0 (round_core_slots (machine_round_prepared_after p))),
    round_test_phase (round_core_slot1 (round_core_slots (machine_round_prepared_after p)))))
    (machine_prepare_round round_test_model (round_test_core round_test_zero
      (MachineRoundSlots (RoundActive (round_test_task RoundDI 1 0 round_test_zero []))
        (RoundActive (round_test_task RoundDI 0 0 round_test_zero []))
        (RoundReusable RoundReady)) 2 4)) = Some (Some RoundDI,Some RoundEX).
Proof. vm_compute; reflexivity. Qed.

Definition round_test_alias_model := MachineRoundModel
  (fun address => if Z.eqb address 0 then Some (RetirementNumeric
    (MachineBinary MachineAdd SL R0 (MachineConstant 1))) else None) 2 2 1 1.
Definition round_test_alias_mem := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundMEM 0 0 round_test_zero [(SL,1)]))
    (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.
Example round_alias_destination_commits_canonical_register :
  round_test_observe (fun p => register_read (round_core_registers (machine_round_prepared_after p)) R10)
    (machine_prepare_round round_test_alias_model round_test_alias_mem) = Some 1.
Proof. vm_compute; reflexivity. Qed.

Definition round_test_forged_mem := round_test_core round_test_zero
  (MachineRoundSlots (RoundActive (round_test_task RoundMEM 0 0 round_test_zero [(R4,777)]))
    (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.
Example round_forged_result_buffer_is_unknown :
  machine_prepare_round round_test_model round_test_forged_mem = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; reflexivity. Qed.
Definition round_test_wrong_pc_task := MachineRoundTask (InstructionOccurrence 0 0) 100 RoundDI
  round_test_zero [] (fun _ => None).
Example round_wrong_fetched_pc_is_unknown : machine_prepare_round round_test_model
  (round_test_core round_test_zero (MachineRoundSlots (RoundActive round_test_wrong_pc_task)
    (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4) = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; reflexivity. Qed.
Example round_duplicate_live_identity_is_unknown : machine_prepare_round round_test_two_model
  (round_test_core round_test_zero (MachineRoundSlots
    (RoundActive (round_test_task RoundDI 0 0 round_test_zero []))
    (RoundActive (round_test_task RoundDI 0 4 round_test_zero []))
    (RoundReusable RoundReady)) 1 8) = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; reflexivity. Qed.
Example round_two_simultaneous_memory_stages_are_unknown : machine_prepare_round round_test_model
  (round_test_core round_test_zero (MachineRoundSlots (RoundActive round_test_mem_task)
    (RoundActive (round_test_task RoundMEM 1 0 round_test_zero [(R0,1)]))
    (RoundReusable RoundReady)) 2 4) = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; reflexivity. Qed.
Definition round_test_pc_writer_model := MachineRoundModel
  (fun _ => Some (RetirementNumeric (MachineMove PC (MachineConstant 12)))) 2 2 1 1.
Example round_pc_destination_remains_outside_fragment :
  machine_prepare_round round_test_pc_writer_model round_test_cold = RoundCoreUnknown RoundUnsupportedInstruction.
Proof. vm_compute; reflexivity. Qed.
Definition round_test_branch_model := MachineRoundModel (fun _ => Some (RetirementBranch 8)) 2 2 1 1.
Example round_branch_remains_outside_fragment :
  machine_prepare_round round_test_branch_model round_test_cold = RoundCoreUnknown RoundUnsupportedInstruction.
Proof. vm_compute; reflexivity. Qed.
Example round_nonpositive_rate_is_unknown : machine_prepare_round
  (MachineRoundModel round_test_single_image 2 2 0 1) round_test_cold = RoundCoreUnknown RoundInvalidModel.
Proof. vm_compute; reflexivity. Qed.
Example round_zero_request_size_is_unknown : machine_prepare_round
  (MachineRoundModel round_test_single_image 2 2 1 0) round_test_cold = RoundCoreUnknown RoundInvalidModel.
Proof. vm_compute; reflexivity. Qed.
Example round_unaligned_fresh_address_is_unknown : machine_prepare_round round_test_model
  (machine_round_initial round_test_model round_test_zero 2) = RoundCoreUnknown RoundUnsupportedAddress.
Proof. vm_compute; reflexivity. Qed.
Example round_image_exhaustion_allows_drain_without_issue :
  round_test_observe (fun p => (machine_round_prepared_fetch p,machine_round_prepared_request p,
    round_core_next_issue (machine_round_prepared_after p)))
    (machine_prepare_round round_test_model (machine_round_initial round_test_model round_test_zero 4)) =
    Some (None,None,0%nat).
Proof. vm_compute; reflexivity. Qed.
Example round_image_exhaustion_releases_old_done_tag :
  round_test_observe (fun p => round_core_slot2 (round_core_slots (machine_round_prepared_after p)))
    (machine_prepare_round round_test_model (round_test_core round_test_zero
      (round_core_slots round_test_reuse_core) 9 4)) = Some (RoundReusable RoundReady).
Proof. vm_compute; reflexivity. Qed.
