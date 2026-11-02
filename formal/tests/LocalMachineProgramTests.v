(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List ZArith QArith Qminmax Lqa.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRetirement
  LRService LRSemantics MachineRoundCore MachineProgram MachineRoundExactCache
  LocalRoundTiming CollectingTimedRound LocalMachineProgram.
Import ListNotations.
Local Open Scope Q_scope.

Definition local_program_test_program := MachineProgram 0
  [MachineMove R0 (MachineConstant 7);
   MachineBinary MachineAdd R1 R0 (MachineConstant 1)].
Definition local_program_test_parameters := LocalMachineParameters 2 (3#2).
Definition local_program_test_registers : register_file Z := fun _ => 0%Z.
Definition local_program_test_model := local_machine_model local_program_test_program local_program_test_parameters.
Definition local_program_test_initial := local_machine_initial local_program_test_program
  local_program_test_parameters local_program_test_registers 0.

Example local_program_supported : machine_program_admitted local_program_test_program = true.
Proof. vm_compute; reflexivity. Qed.
Example local_program_fractional_local_bound_is_admitted :
  local_machine_parameters_admitted local_program_test_parameters = true.
Proof. reflexivity. Qed.
Example local_program_initial_is_well_formed :
  local_machine_state_wf local_program_test_program local_program_test_parameters local_program_test_initial.
Proof. apply local_machine_initial_wf; vm_compute; reflexivity. Qed.
Example local_program_initial_rank_counts_logical_work :
  local_machine_rank local_program_test_program local_program_test_initial = 10%nat.
Proof. reflexivity. Qed.

Definition local_program_test_first_preparation :=
  match machine_round_prepare_valid local_program_test_model (fst local_program_test_initial) with
  | RoundCoreSuccess prepared => prepared
  | RoundCoreUnknown _ => MachineRoundPrepared (fst local_program_test_initial)
      (fst local_program_test_initial) None [] end.
Lemma local_program_test_first_prepares :
  machine_round_prepare_valid local_program_test_model (fst local_program_test_initial) =
    RoundCoreSuccess local_program_test_first_preparation.
Proof. vm_compute; reflexivity. Qed.
Example local_program_first_access_is_miss :
  machine_local_prepared_label local_program_test_first_preparation = LocalCacheMiss.
Proof. vm_compute; reflexivity. Qed.
Definition local_program_test_after :=
  (machine_round_prepared_after local_program_test_first_preparation,Qmax (0+1) (3#2)).
Example local_program_fractional_completion_is_a_real_step :
  local_machine_step local_program_test_program local_program_test_parameters
    local_program_test_initial LocalCacheMiss local_program_test_after.
Proof.
  split; [reflexivity|].
  change (machine_local_timed_step local_program_test_model (3#2)
    (fst local_program_test_initial,0) (machine_local_prepared_label local_program_test_first_preparation)
    (machine_round_prepared_after local_program_test_first_preparation,Qmax (0+1) (3#2))).
  constructor; [apply local_program_test_first_prepares|].
  rewrite local_program_first_access_is_miss. constructor; lra.
Qed.
Example local_program_first_step_preserves_invariants :
  local_machine_state_wf local_program_test_program local_program_test_parameters local_program_test_after.
Proof.
  eapply local_machine_step_preserves; [apply local_program_supported|
    apply local_program_initial_is_well_formed|apply local_program_fractional_completion_is_a_real_step].
Qed.
Example local_program_first_step_strictly_decreases_rank :
  (local_machine_rank local_program_test_program local_program_test_after <
    local_machine_rank local_program_test_program local_program_test_initial)%nat.
Proof.
  eapply local_machine_step_decreases; [apply local_program_supported|
    apply local_program_initial_is_well_formed|apply local_program_fractional_completion_is_a_real_step].
Qed.
Example local_program_real_clock_is_separate_from_inert_service_field :
  snd local_program_test_after == (3#2) /\
  lr_service_clock (round_core_service (fst local_program_test_after)) == 0.
Proof. vm_compute; split; reflexivity. Qed.
Example local_program_has_a_drained_terminal_execution :
  exists labels after,
    local_machine_path local_program_test_program local_program_test_parameters local_program_test_initial labels after /\
    local_machine_terminal local_program_test_program after = true /\ (length labels <= 10)%nat.
Proof.
  apply local_machine_terminal_path_exists; [apply local_program_supported|unfold local_machine_delay,
    local_program_test_parameters; lra|apply local_program_initial_is_well_formed].
Qed.

Definition local_program_test_undrained :=
  (MachineRoundCore local_program_test_registers 8
    (MachineRoundSlots
      (RoundActive (MachineRoundTask (InstructionOccurrence 1 4) 8 RoundEX
        local_program_test_registers [] (fun _ => None)))
      (RoundReusable RoundReady) (RoundReusable RoundReady)) 2 0 (fun _ => None) (lr_service_initial 0),0).
Example local_program_source_end_is_not_terminal_with_pending_instruction :
  local_machine_terminal local_program_test_program local_program_test_undrained = false.
Proof. reflexivity. Qed.
Definition local_program_test_drained :=
  (MachineRoundCore local_program_test_registers 8
    (MachineRoundSlots (RoundReusable RoundOldDone) (RoundReusable RoundReady)
      (RoundReusable RoundReady)) 2 0 (fun _ => None) (lr_service_initial 0),17).
Example local_program_drained_exit_has_no_successor :
  local_machine_maximal local_program_test_program local_program_test_parameters local_program_test_drained.
Proof. apply local_machine_terminal_stops; reflexivity. Qed.

Print Assumptions local_program_has_a_drained_terminal_execution.
