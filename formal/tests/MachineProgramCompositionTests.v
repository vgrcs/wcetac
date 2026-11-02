(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   An open request prefix has no completed-round event. The maximal public
   theorem requires the external pending-service premise, and a terminal
   endpoint additionally determines the full typed source result. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import RegisterIdentity LRSemantics LRPendingEvents LRDepartureIdentity
  MachineRoundCore MachineBlocking MachineBlockingPreservation MachineBlockingSoundness
  MachineRankedRuns MachineProgram MachineProgramPublicTermination MachineProgramInterface
  MachineProgramSequential MachineProgramComposition SemanticInterfaces
  MachineProgramTests MachineProgramPublicTerminationTests MachineProgramInterfaceTests.
Import ListNotations.
Local Open Scope nat_scope.

Example mpc_open_begin_public_prefix departures :
  machine_program_public_path mpt_program mpt_parameters departures
    ([],MachineBoundary mpt_initial) [None] ([],MachineAwait mpt_initial).
Proof. econstructor; [apply public_program_cold_begin_is_actual_step|constructor]. Qed.

Example mpc_open_begin_has_no_completed_round departures :
  machine_admitted_run mpt_model departures [] mpt_initial [] [] mpt_initial /\
  round_core_next_issue mpt_initial=0 /\
  round_core_next_request mpt_initial=0.
Proof. split; [constructor|split; reflexivity]. Qed.

Example mpc_open_begin_projection_covers_uncompleted_prefix departures :
  exists completed_events, machine_admitted_run mpt_model departures [] mpt_initial
    completed_events [] mpt_initial.
Proof.
  exact (machine_program_public_path_projects _ _ _ _ _ _
    (mpc_open_begin_public_prefix departures)).
Qed.

Example mpc_no_departures_does_not_satisfy_maximal_theorem_premise :
  ~ machine_program_prefix_environment mpt_program mpi_environment.
Proof.
  intro Hservice; apply mpi_pending_progress_requires_service.
  exact (Hservice [None] ([],MachineAwait mpt_initial)
    (mpc_open_begin_public_prefix mpi_empty_departures)).
Qed.

Example mpc_empty_source_public_completion (departures : lr_departure_trace) :
  machine_program_sequential_prefix mpt_empty mpt_file 0
    (round_core_registers mpt_empty_initial).
Proof.
  eapply machine_program_public_terminal_sequential with
    (parameters:=mpt_parameters)(departures:=departures)(inputs:=[])(history:=[]).
  - reflexivity.
  - reflexivity.
  - constructor.
  - reflexivity.
Qed.

Example mpc_all_maximal_public_paths_have_full_source_result environment inputs after :
  semantic_admitted machine_program_semantics mpt_program environment ->
  machine_program_prefix_environment mpt_program environment ->
  machine_program_semantic_path mpt_program environment
    (program_environment_initial mpt_program environment) inputs after ->
  machine_ranked_maximal (semantic_step machine_program_semantics mpt_program environment) after ->
  semantic_terminal machine_program_semantics mpt_program environment after /\
  machine_program_sequential_prefix mpt_program (program_environment_registers environment) 1
    (round_core_registers (machine_blocking_core (snd after))).
Proof. exact (machine_program_interface_maximal_sequential mpt_program environment inputs after). Qed.

Example mpc_public_prefix_projection_needs_no_initial_reachability
    program parameters departures history core inputs final_history after :
  machine_program_public_path program parameters departures
    (history,MachineBoundary core) inputs (final_history,MachineBoundary after) ->
  exists events, machine_admitted_run (machine_program_model program parameters) departures
    history core events final_history after.
Proof. apply machine_program_public_path_projects. Qed.

Print Assumptions mpc_no_departures_does_not_satisfy_maximal_theorem_premise.
Print Assumptions mpc_all_maximal_public_paths_have_full_source_result.
