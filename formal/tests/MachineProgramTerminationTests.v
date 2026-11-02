(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   The rooted service premise belongs to the external execution, while the
   finite-program rank and successor obligations cover arbitrary admitted cores. *)
From Stdlib Require Import List Bool Arith QArith Lia.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRDepartureIdentity
  MachineRequestTrace MachineRoundCore MachineBlocking MachineBlockingSoundness
  MachineProgram MachineProgramProgress MachineProgramTermination MachineRankedRuns
  MachineProgramTests.
Import ListNotations.
Local Open Scope nat_scope.

Example program_termination_initial_representation departures :
  machine_program_state_wf mpt_program mpt_parameters departures ([],mpt_initial).
Proof. apply machine_program_initial_state_wf; vm_compute; reflexivity. Qed.

Example program_termination_zero_length_at_explicit_exit departures :
  machine_program_path mpt_empty mpt_parameters departures
    ([],mpt_empty_initial) [] ([],mpt_empty_initial) /\
  machine_program_terminal mpt_empty mpt_empty_initial = true.
Proof. split; [constructor|reflexivity]. Qed.

Example program_termination_final_retirement_is_a_completed_round departures :
  machine_program_step mpt_program mpt_parameters departures
    ([],mpt_at_exit) LRServiceIdle ([],mpt_retired).
Proof.
  split; [reflexivity|]. apply machine_completed_tick_admitted; vm_compute; reflexivity.
Qed.

Example program_termination_last_round_has_logical_budget_one :
  machine_program_rank mpt_program mpt_at_exit = 1 /\
  machine_program_rank mpt_program mpt_retired = 0 /\
  machine_program_terminal mpt_program mpt_retired = true.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example program_termination_service_yields_single_program_completion departures :
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_departures_visible departures ->
  machine_program_prefix_service mpt_program mpt_parameters departures ([],mpt_initial) ->
  exists events after,
    machine_program_path mpt_program mpt_parameters departures ([],mpt_initial) events after /\
    machine_program_terminal mpt_program (snd after) = true /\ length events <= 5.
Proof.
  intros Hcoherent Hunique Hvisible Hservice.
  apply (machine_program_completion_exists mpt_program mpt_parameters departures
    eq_refl eq_refl Hcoherent Hunique ([],mpt_initial) Hvisible Hservice
    (program_termination_initial_representation departures)).
Qed.
