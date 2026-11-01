(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Word edges, aliases and staged EX/MEM composition for numeric admission. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  LRSemantics MachineRoundCore MachineRoundValues.
Import ListNotations.
Local Open Scope Z_scope.

Definition mrv_file : register_file Z := fun _ => word_maximum.
Definition mrv_instruction := MachineBinary MachineAdd SL R1 (MachineConstant 1).
Definition mrv_image address := if Z.eqb address 0 then Some (RetirementNumeric mrv_instruction) else None.
Definition mrv_model := MachineRoundModel mrv_image 4 1%Q 1%Q 1%Q.
Definition mrv_occurrence := InstructionOccurrence 0 0.
Definition mrv_task := MachineRoundTask mrv_occurrence 4 RoundEX mrv_file [] (fun _ => None).
Definition mrv_core := MachineRoundCore mrv_file 4
  (MachineRoundSlots (RoundActive mrv_task) (RoundReusable RoundReady) (RoundReusable RoundReady))
  1 0 (fun _ => None) (lr_service_initial 1).
Definition mrv_prepared core := match machine_prepare_round mrv_model core with
  | RoundCoreSuccess prepared => prepared
  | RoundCoreUnknown _ => MachineRoundPrepared core core None [] end.
Definition mrv_executed := machine_round_prepared_after (mrv_prepared mrv_core).
Definition mrv_retired := machine_round_prepared_after (mrv_prepared mrv_executed).

Example mrv_file_is_admitted : machine_round_file_admitted mrv_file = true.
Proof. vm_compute; reflexivity. Qed.

Example mrv_maximum_plus_one_wraps :
  machine_eval_concrete (Some mrv_occurrence) mrv_file mrv_instruction =
    Some [(SL,word_minimum)].
Proof. vm_compute; reflexivity. Qed.

Example mrv_generated_overflow_result_is_bounded :
  machine_round_results_bounded [(SL,word_minimum)].
Proof.
  eapply machine_round_evaluation_bounded;
    eauto using mrv_file_is_admitted,mrv_maximum_plus_one_wraps.
Qed.

Example mrv_extreme_multiply_long_is_bounded :
  machine_round_results_bounded [(R0,0);(R1,1073741824)].
Proof.
  eapply machine_round_evaluation_bounded with
    (occurrence := Some mrv_occurrence) (file := fun _ => word_minimum)
    (instruction := MachineMultiplyLong R0 R1 R2 R3); vm_compute; reflexivity.
Qed.

Example mrv_high_address_pc_capture_remains_signed :
  register_read (machine_round_capture mrv_core (InstructionOccurrence 17 4294967288)) PC = -4 /\
  machine_round_file_admitted (machine_round_capture mrv_core (InstructionOccurrence 17 4294967288)) = true.
Proof.
  split; [vm_compute; reflexivity|]. apply machine_round_capture_admitted; exact mrv_file_is_admitted.
Qed.

Example mrv_untracked_cpsr_is_not_a_numeric_operand :
  machine_read_concrete (Some mrv_occurrence)
    (fun key => if Nat.eqb key 16 then 4294967296 else 0) CPSR = None.
Proof. reflexivity. Qed.

Example mrv_source_ex_core_is_admitted : machine_round_core_admitted mrv_model mrv_core = true.
Proof. vm_compute; reflexivity. Qed.

Example mrv_ex_prepare_succeeds :
  machine_prepare_round mrv_model mrv_core = RoundCoreSuccess (mrv_prepared mrv_core).
Proof. vm_compute; reflexivity. Qed.

Example mrv_ex_keeps_committed_registers : round_core_registers mrv_executed = mrv_file.
Proof. vm_compute; reflexivity. Qed.

Example mrv_ex_results_and_slots_stay_admitted :
  machine_round_file_admitted (round_core_registers mrv_executed) = true /\
  forallb (machine_round_slot_admitted mrv_model mrv_executed)
    (machine_round_slot_list (round_core_slots mrv_executed)) = true.
Proof. exact (machine_prepare_round_values _ _ _ mrv_ex_prepare_succeeds). Qed.

Example mrv_mem_prepare_succeeds :
  machine_prepare_round mrv_model mrv_executed = RoundCoreSuccess (mrv_prepared mrv_executed).
Proof. vm_compute; reflexivity. Qed.

Example mrv_retirement_writes_alias_and_sequential_pc :
  register_read (round_core_registers mrv_retired) R10 = word_minimum /\
  register_read (round_core_registers mrv_retired) SL = word_minimum /\
  register_read (round_core_registers mrv_retired) PC = 4 /\
  register_read (round_core_registers mrv_retired) R1 = word_maximum.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example mrv_retirement_values_and_slots_stay_admitted :
  machine_round_file_admitted (round_core_registers mrv_retired) = true /\
  forallb (machine_round_slot_admitted mrv_model mrv_retired)
    (machine_round_slot_list (round_core_slots mrv_retired)) = true.
Proof. exact (machine_prepare_round_values _ _ _ mrv_mem_prepare_succeeds). Qed.

Example mrv_zero_counter_does_not_admit_existing_occurrence :
  machine_round_task_admitted mrv_model
    (MachineRoundCore mrv_file 4 (round_core_slots mrv_core) 0 0
      (round_core_cache mrv_core) (round_core_service mrv_core)) mrv_task = false.
Proof. vm_compute; reflexivity. Qed.

Print Assumptions mrv_ex_results_and_slots_stay_admitted.
Print Assumptions mrv_retirement_values_and_slots_stay_admitted.
