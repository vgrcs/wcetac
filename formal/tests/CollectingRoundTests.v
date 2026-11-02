(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Whole-round collecting witnesses: alternatives preserve their complete
   stage state; a failed stage invalidates the transfer as a whole. *)
From Stdlib Require Import List ZArith QArith Bool.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineRetirement MachineRoundCore CollectingCache CollectingSlots CollectingRound.
Import ListNotations.
Local Open Scope Z_scope.

Definition collecting_round_test_zero : register_file signed_interval := fun _ => machine_singleton 0.
Definition collecting_round_test_current := register_write
  (register_write collecting_round_test_zero R0 (machine_singleton 50)) R3 (machine_singleton 99).
Definition collecting_round_test_add := MachineBinary MachineAdd R0 R0 (MachineConstant 1).
Definition collecting_round_test_move := MachineMove R1 (MachineRegister R0).
Definition collecting_round_test_image address :=
  if Z.eqb address 0 then Some (RetirementNumeric collecting_round_test_add)
  else if Z.eqb address 4 then Some (RetirementNumeric collecting_round_test_move)
  else if Z.eqb address 8 then Some (RetirementNumeric (MachineMove R2 (MachineConstant 2)))
  else None.
Definition collecting_round_test_model := MachineRoundModel collecting_round_test_image 2 0 1 1.
Definition collecting_round_test_empty : machine_round_cache := fun _ => None.
Definition collecting_round_test_warm : machine_round_cache :=
  fun address => if Z.eqb address 0 then Some (0%nat,0) else None.
Definition collecting_round_test_ready := CollectingSlots (CollectingReusable RoundReady)
  (CollectingReusable RoundReady) (CollectingReusable RoundReady).
Definition collecting_round_test_cold := CollectingCore collecting_round_test_zero 0
  collecting_round_test_ready 0 0 collecting_round_test_empty.
Definition collecting_round_test_known := CollectingCore collecting_round_test_zero 0
  collecting_round_test_ready 0 0 collecting_round_test_warm.
Definition collecting_round_test_observe {A : Type} (f : collecting_prepared -> A) result :=
  match result with RoundCoreSuccess states => Some (map f states) | RoundCoreUnknown _ => None end.
Definition collecting_round_test_phase slot := match slot with
| CollectingReusable _ => None | CollectingActive task => Some (collecting_task_phase task) end.
Definition collecting_round_test_first_phase prepared := collecting_round_test_phase
  (collecting_slot0 (collecting_core_slots (collecting_prepared_after prepared))).

Example collecting_unknown_cache_keeps_hit_and_miss_rounds :
  collecting_round_test_observe (fun prepared =>
    (collecting_round_test_first_phase prepared, collecting_prepared_miss prepared,
      collecting_prepared_events prepared))
    (collecting_prepare_valid collecting_round_test_model collecting_round_test_cold) =
  Some [(Some RoundDI,false,[RoundFetchObservation (InstructionOccurrence 0 0) true]);
        (Some RoundMissFI,true,[RoundFetchObservation (InstructionOccurrence 0 0) false])].
Proof. vm_compute; reflexivity. Qed.
Example collecting_known_cache_has_one_hit_round :
  collecting_round_test_observe collecting_round_test_first_phase
    (collecting_prepare_valid collecting_round_test_model collecting_round_test_known) = Some [Some RoundDI].
Proof. vm_compute; reflexivity. Qed.

Definition collecting_round_test_retiring := CollectingTask (InstructionOccurrence 0 0) 4 RoundMEM
  (fun _ => SignedInterval 0 10) [(R0,SignedInterval 1 11)] collecting_round_test_empty.
Definition collecting_round_test_retire_core := CollectingCore collecting_round_test_current 4
  (CollectingSlots (CollectingActive collecting_round_test_retiring)
    (CollectingReusable RoundReady) (CollectingReusable RoundReady)) 1 4 collecting_round_test_empty.
Definition collecting_round_test_operand slot name := match slot with
| CollectingReusable _ => None
| CollectingActive task => Some (register_read (collecting_task_operands task) name) end.
Definition collecting_round_test_retirement_observation prepared :=
  let after := collecting_prepared_after prepared in
  (register_read (collecting_registers after) R0,
   register_read (collecting_registers after) R3,
   collecting_round_test_operand (collecting_slot1 (collecting_core_slots after)) R0,
   collecting_round_test_phase (collecting_slot0 (collecting_core_slots after))).
Example collecting_simultaneous_retirement_and_issue_preserve_current_and_buffered_values :
  collecting_round_test_observe collecting_round_test_retirement_observation
    (collecting_prepare_valid collecting_round_test_model collecting_round_test_retire_core) =
  Some [(SignedInterval 1 11,SignedInterval 99 99,Some (SignedInterval 50 50),None);
        (SignedInterval 1 11,SignedInterval 99 99,Some (SignedInterval 50 50),None)].
Proof. vm_compute; reflexivity. Qed.
Example collecting_retirement_cannot_be_reissued_in_same_round :
  collecting_round_test_observe (fun prepared =>
    let slots := collecting_core_slots (collecting_prepared_after prepared) in
    (match collecting_slot0 slots with CollectingReusable RoundOldDone => true | _ => false end,
     collecting_round_test_phase (collecting_slot1 slots)))
    (collecting_prepare_valid collecting_round_test_model collecting_round_test_retire_core) =
  Some [(true,Some RoundDI);(true,Some RoundMissFI)].
Proof. vm_compute; reflexivity. Qed.

Definition collecting_round_test_decode := CollectingTask (InstructionOccurrence 1 4) 8 RoundDI
  collecting_round_test_zero [] collecting_round_test_empty.
Definition collecting_round_test_executing := CollectingTask (InstructionOccurrence 0 0) 4 RoundEX
  collecting_round_test_zero [] collecting_round_test_empty.
Definition collecting_round_test_stalled := CollectingCore collecting_round_test_current 8
  (CollectingSlots (CollectingActive collecting_round_test_decode)
    (CollectingActive collecting_round_test_executing) (CollectingReusable RoundReady)) 2 0
    collecting_round_test_empty.
Example collecting_dependency_stall_is_preserved_in_both_fetch_alternatives :
  collecting_round_test_observe (fun prepared =>
    let slots := collecting_core_slots (collecting_prepared_after prepared) in
    (collecting_round_test_phase (collecting_slot0 slots),
     collecting_round_test_phase (collecting_slot1 slots),
     collecting_round_test_phase (collecting_slot2 slots)))
    (collecting_prepare_valid collecting_round_test_model collecting_round_test_stalled) =
  Some [(Some RoundDI,Some RoundMEM,Some RoundDI);
        (Some RoundDI,Some RoundMEM,Some RoundMissFI)].
Proof. vm_compute; reflexivity. Qed.

Definition collecting_round_test_existing := CollectingTask (InstructionOccurrence 8 0) 4 RoundDI
  collecting_round_test_zero [] collecting_round_test_empty.
Definition collecting_round_test_repeated := CollectingCore collecting_round_test_zero 0
  (CollectingSlots (CollectingActive collecting_round_test_existing)
    (CollectingReusable RoundReady) (CollectingReusable RoundReady)) 9 2 collecting_round_test_empty.
Definition collecting_round_test_identity slot := match slot with
| CollectingReusable _ => None
| CollectingActive task => Some (collecting_task_occurrence task) end.
Example collecting_repeated_address_preserves_distinct_occurrences :
  collecting_round_test_observe (fun prepared =>
    let slots := collecting_core_slots (collecting_prepared_after prepared) in
    (collecting_round_test_identity (collecting_slot0 slots),
     collecting_round_test_identity (collecting_slot1 slots)))
    (collecting_prepare_valid collecting_round_test_model collecting_round_test_repeated) =
  Some [(Some (InstructionOccurrence 8 0),Some (InstructionOccurrence 9 0));
        (Some (InstructionOccurrence 8 0),Some (InstructionOccurrence 9 0))].
Proof. vm_compute; reflexivity. Qed.

Definition collecting_round_test_exhausted := CollectingCore collecting_round_test_zero 12
  collecting_round_test_ready 3 7 collecting_round_test_empty.
Example collecting_source_exhaustion_neither_fetches_nor_increments_counters :
  collecting_round_test_observe (fun prepared =>
    let after := collecting_prepared_after prepared in
    (collecting_prepared_events prepared,collecting_prepared_miss prepared,
     collecting_next_issue after,collecting_next_request after,collecting_fetch_pc after))
    (collecting_prepare_valid collecting_round_test_model collecting_round_test_exhausted) =
  Some [([],false,3%nat,7%nat,12)].
Proof. vm_compute; reflexivity. Qed.

Definition collecting_round_test_bad_task := CollectingTask (InstructionOccurrence 0 0) 4 RoundEX
  (fun _ => SignedInterval 10 0) [] collecting_round_test_empty.
Definition collecting_round_test_bad_core := CollectingCore collecting_round_test_zero 4
  (CollectingSlots (CollectingActive collecting_round_test_bad_task)
    (CollectingReusable RoundReady) (CollectingReusable RoundReady)) 1 0 collecting_round_test_empty.
Example collecting_failed_execute_makes_whole_transfer_unknown :
  collecting_prepare_valid collecting_round_test_model collecting_round_test_bad_core =
    RoundCoreUnknown RoundInvalidResults.
Proof. vm_compute; reflexivity. Qed.
Definition collecting_round_test_second_retiring := CollectingTask (InstructionOccurrence 1 4) 8 RoundMEM
  collecting_round_test_zero [(R1,machine_singleton 0)] collecting_round_test_empty.
Definition collecting_round_test_double_retire := CollectingCore collecting_round_test_zero 8
  (CollectingSlots (CollectingActive collecting_round_test_retiring)
    (CollectingActive collecting_round_test_second_retiring) (CollectingReusable RoundReady)) 2 0
    collecting_round_test_empty.
Example collecting_simultaneous_retirements_are_unknown :
  collecting_prepare_valid collecting_round_test_model collecting_round_test_double_retire =
    RoundCoreUnknown RoundSimultaneousRetirement.
Proof. vm_compute; reflexivity. Qed.
