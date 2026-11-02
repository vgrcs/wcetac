(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Structural admission does not promise service for an empty departure trace.
   The actual generated Await phase is well formed, but its local progress
   premise fails. This separates environmental liveness from annotations. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import SemanticInterfaces MachineRankedRuns LRService LRSemantics
  LRPendingEvents LRDepartureIdentity MachineRequestTrace MachineRoundCore MachineBlocking
  MachineProgram MachineProgramPublicTermination MachineProgramInterface
  MachineProgramTests MachineProgramPublicTerminationTests.
Import ListNotations.
Local Open Scope Q_scope.

Definition mpi_empty_departures : lr_departure_trace := fun _ => [].
Definition mpi_environment := MachineProgramEnvironment mpt_parameters mpt_file mpi_empty_departures.

Example mpi_actual_semantic_laws : semantic_machine_laws machine_program_semantics.
Proof. exact machine_program_interface_laws. Qed.

Example mpi_no_departures_is_structurally_admitted :
  semantic_admitted machine_program_semantics mpt_program mpi_environment.
Proof.
  split; [reflexivity|]. split; [reflexivity|]. split; [reflexivity|].
  split; [intros earlier later Htime; exists []; reflexivity|].
  split; [intros time; constructor|]. intros observation departure H; contradiction.
Qed.

Example mpi_initial_is_well_formed :
  semantic_wf machine_program_semantics mpt_program mpi_environment
    (program_environment_initial mpt_program mpi_environment).
Proof. exact (public_program_initial_phase_wf mpi_empty_departures). Qed.

Example mpi_initial_progress_needs_no_pending_contract :
  machine_program_progress_scope mpt_program mpi_environment
    (program_environment_initial mpt_program mpi_environment).
Proof. exact I. Qed.

Example mpi_begin_is_executable_and_preserves_clock :
  semantic_step machine_program_semantics mpt_program mpi_environment
    ([],MachineBoundary mpt_initial) None ([],MachineAwait mpt_initial) /\
  semantic_elapsed machine_program_semantics
    ([],MachineBoundary mpt_initial) ([],MachineAwait mpt_initial) == 0.
Proof. split; [apply public_program_cold_begin_is_actual_step|reflexivity]. Qed.

Example mpi_generated_await_is_well_formed :
  semantic_wf machine_program_semantics mpt_program mpi_environment ([],MachineAwait mpt_initial).
Proof. exact (public_program_begin_establishes_pending_phase mpi_empty_departures). Qed.

Example mpi_pending_progress_requires_service :
  ~ machine_program_progress_scope mpt_program mpi_environment ([],MachineAwait mpt_initial).
Proof.
  intros Hscope.
  destruct (semantic_local_progress machine_program_interface_progress
    mpt_program mpi_environment ([],MachineAwait mpt_initial)
    mpi_no_departures_is_structurally_admitted mpi_generated_await_is_well_formed Hscope)
    as [Hterminal|[input [after Hstep]]]; [discriminate|].
  inversion Hstep; subst. contradiction.
Qed.

Example mpi_bare_await_is_not_an_annotation_witness :
  ~ semantic_wf machine_program_semantics mpt_empty mpi_environment ([],MachineAwait mpt_empty_initial).
Proof.
  exact (proj2 (proj2 (public_program_bare_terminal_await_is_not_phase_admitted mpi_empty_departures))).
Qed.

Example mpi_all_successful_begin_transitions_are_covered :
  exists history, semantic_step machine_program_semantics mpt_program mpi_environment
    ([],MachineBoundary mpt_initial) None (history,MachineAwait mpt_initial).
Proof.
  eapply machine_program_interface_covers_success.
  - exact mpi_no_departures_is_structurally_admitted.
  - exact mpi_initial_is_well_formed.
  - exact I.
  - exact I.
  - reflexivity.
Qed.

Example mpi_service_scoped_completion environment :
  semantic_admitted machine_program_semantics mpt_program environment ->
  machine_program_prefix_environment mpt_program environment ->
  exists events after,
    machine_program_semantic_path mpt_program environment
      (program_environment_initial mpt_program environment) events after /\
    semantic_terminal machine_program_semantics mpt_program environment after /\
    (length events <= 11)%nat.
Proof. exact (@machine_program_interface_completed_run mpt_program environment). Qed.

Example mpi_maximal_completion_is_source_terminal environment events after :
  semantic_admitted machine_program_semantics mpt_program environment ->
  machine_program_prefix_environment mpt_program environment ->
  machine_program_semantic_path mpt_program environment
    (program_environment_initial mpt_program environment) events after ->
  machine_ranked_maximal (semantic_step machine_program_semantics mpt_program environment) after ->
  machine_program_public_terminal mpt_program after = true.
Proof. exact (@machine_program_interface_maximal_terminal mpt_program environment events after). Qed.

Print Assumptions mpi_pending_progress_requires_service.
Print Assumptions mpi_service_scoped_completion.
