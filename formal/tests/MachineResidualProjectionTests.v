(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Actual preparations and public prefixes realize the residual scheduler,
   including nonempty entry and an uncompleted service request. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia Sorting.Permutation.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore MachineRoundPrefix
  MachineRoundObservations MachineResidualSeed MachineResidualSchedule MachineResidualProjection
  MachineProgram MachineProgramProgress MachineProgramOccurrences MachineBlocking MachineBlockingPreservation
  MachineBlockingSoundness MachineProgramPublicTermination MachineRankedRuns
  MachineResidualSeedTests MachineProgramTests MachineProgramPublicTerminationTests.
Import ListNotations.
Local Open Scope nat_scope.

Definition projection_program := MachineProgram 0 [residual_test_instruction;residual_test_instruction;residual_test_instruction].
Definition projection_model := machine_program_model projection_program residual_test_model.
Definition projection_prepared := match machine_prepare_round projection_model residual_test_core with
| RoundCoreSuccess prepared => prepared
| RoundCoreUnknown _ => MachineRoundPrepared residual_test_core residual_test_core None [] end.

Example projection_nonempty_source_alignment :
  machine_program_cursor projection_program residual_test_core /\
  machine_program_occurrences_aligned projection_program residual_test_core.
Proof.
  split; [split; vm_compute; lia|]. apply machine_program_occurrences_alignedb_spec. reflexivity.
Qed.

Example projection_actual_nonempty_fetch_retire :
  machine_prepare_round projection_model residual_test_core = RoundCoreSuccess projection_prepared /\
  machine_round_prepared_events projection_prepared =
    [RoundFetchObservation (InstructionOccurrence 1 4) false;
     RoundRetireObservation (InstructionOccurrence 0 0) 4 (fun _ => None)].
Proof. vm_compute; split; reflexivity. Qed.

Example projection_nonempty_one_step_is_derived :
  machine_residual_prepared_equivalent
    (machine_residual_preparation_view projection_model residual_test_core projection_prepared)
    (machine_residual_step (machine_program_resources projection_program)
      (machine_residual_offered projection_model residual_test_core) (machine_residual_view residual_test_core)).
Proof.
  apply machine_program_residual_preparation_matches.
  - exact (proj2 projection_nonempty_source_alignment).
  - exact (proj1 projection_actual_nonempty_fetch_retire).
Qed.

Example projection_nonempty_schedule_has_actual_events :
  let projected := machine_residual_step (machine_program_resources projection_program)
    (machine_residual_offered projection_model residual_test_core) (machine_residual_view residual_test_core) in
  residual_issue projected = Some 1 /\ residual_decode projected = None /\
  residual_retires projected = [0] /\ residual_live (residual_after projected) = [(1,RoundMissFI)].
Proof. vm_compute; repeat split; reflexivity. Qed.

Definition projection_exit_prepared := match machine_prepare_round mpt_model mpt_at_exit with
| RoundCoreSuccess prepared => prepared
| RoundCoreUnknown _ => MachineRoundPrepared mpt_at_exit mpt_at_exit None [] end.
Definition projection_exit_after := machine_round_set_service (machine_round_prepared_after projection_exit_prepared)
  (machine_round_tick (round_core_service mpt_at_exit)).

Lemma projection_nonempty_completed_run departures :
  machine_admitted_run mpt_model departures [] mpt_at_exit [LRSemantics.LRServiceIdle] [] projection_exit_after.
Proof.
  econstructor; [eapply machine_admitted_tick with (prepared:=projection_exit_prepared); vm_compute; reflexivity|constructor].
Qed.

Example projection_nonempty_run_has_native_scheduler (departures : LRPendingEvents.lr_departure_trace) :
  exists inputs actual_steps scheduler_steps final,
    machine_residual_actual_trace mpt_model mpt_at_exit inputs actual_steps projection_exit_after /\
    machine_residual_run (machine_program_resources mpt_program) (machine_residual_view mpt_at_exit)
      inputs scheduler_steps final /\
    Forall2 machine_residual_prepared_equivalent actual_steps scheduler_steps /\
    machine_residual_equivalent (machine_residual_view projection_exit_after) final /\ length inputs = 1.
Proof.
  eapply machine_program_residual_run with (program:=mpt_program)(parameters:=mpt_parameters)
    (departures:=departures)(history:=[])(final_history:=[])(events:=[LRSemantics.LRServiceIdle]).
  - reflexivity.
  - split; vm_compute; lia.
  - apply machine_program_occurrences_alignedb_spec. reflexivity.
  - exact (projection_nonempty_completed_run departures).
Qed.

Example projection_exit_drain_has_no_source_offer :
  machine_residual_offered mpt_model mpt_at_exit = None /\
  residual_issue (machine_residual_step (machine_program_resources mpt_program) None
    (machine_residual_view mpt_at_exit)) = None /\
  residual_retires (machine_residual_step (machine_program_resources mpt_program) None
    (machine_residual_view mpt_at_exit)) = [0].
Proof. vm_compute; repeat split; reflexivity. Qed.

Example projection_pending_begin_is_empty_logical_trace :
  machine_residual_actual_trace mpt_model mpt_initial [] [] mpt_initial /\
  machine_residual_run (machine_program_resources mpt_program) (machine_residual_view mpt_initial)
    [] [] (machine_residual_view mpt_initial) /\
  machine_begin_round mpt_model mpt_initial = RoundCoreSuccess (MachineAwait mpt_initial).
Proof. split; [constructor|]. split; [constructor|reflexivity]. Qed.

Example projection_pending_public_prefix_is_covered (departures : LRPendingEvents.lr_departure_trace) :
  exists inputs actual_steps scheduler_steps final,
    machine_residual_actual_trace mpt_model mpt_initial inputs actual_steps mpt_initial /\
    machine_residual_run (machine_program_resources mpt_program) (machine_residual_view mpt_initial)
      inputs scheduler_steps final /\
    Forall2 machine_residual_prepared_equivalent actual_steps scheduler_steps /\
    machine_residual_equivalent (machine_residual_view mpt_initial) final.
Proof.
  eapply machine_program_public_prefix_residual with
    (departures:=departures)(before:=([],MachineBoundary mpt_initial))
    (public_inputs:=[None])(after:=([],MachineAwait mpt_initial)).
  - reflexivity.
  - split; vm_compute; lia.
  - apply machine_program_initial_occurrences_aligned.
  - econstructor; [apply public_program_cold_begin_is_actual_step|constructor].
Qed.

Print Assumptions projection_nonempty_run_has_native_scheduler.
Print Assumptions projection_pending_public_prefix_is_covered.

Definition projection_permuted_core := MachineRoundCore residual_test_registers 8
  (MachineRoundSlots (RoundReusable RoundReady)
    (RoundActive (MachineRoundTask (InstructionOccurrence 1 4) 8 RoundDI residual_test_registers [] (fun _ => None)))
    (RoundActive (MachineRoundTask (InstructionOccurrence 0 0) 4 RoundEX residual_test_registers [] (fun _ => None))))
  2 0 (fun _ => None) (LRSemantics.lr_service_initial 0).
Definition projection_permuted_prepared := match machine_prepare_round projection_model projection_permuted_core with
| RoundCoreSuccess prepared => prepared
| RoundCoreUnknown _ => MachineRoundPrepared projection_permuted_core projection_permuted_core None [] end.

Example projection_physical_reuse_needs_permutation :
  machine_residual_seed (machine_round_prepared_after projection_permuted_prepared) =
    [(2,RoundMissFI);(1,RoundDI);(0,RoundMEM)] /\
  residual_live (residual_after (machine_residual_step (machine_program_resources projection_program)
    (machine_residual_offered projection_model projection_permuted_core)
    (machine_residual_view projection_permuted_core))) = [(1,RoundDI);(0,RoundMEM);(2,RoundMissFI)].
Proof. vm_compute; split; reflexivity. Qed.

Example projection_physical_reuse_has_exact_events :
  machine_residual_prepared_equivalent
    (machine_residual_preparation_view projection_model projection_permuted_core projection_permuted_prepared)
    (machine_residual_step (machine_program_resources projection_program)
      (machine_residual_offered projection_model projection_permuted_core) (machine_residual_view projection_permuted_core)).
Proof.
  apply machine_program_residual_preparation_matches.
  - apply machine_program_occurrences_alignedb_spec. reflexivity.
  - vm_compute; reflexivity.
Qed.
