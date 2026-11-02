(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   A bare Await annotation is not an admitted execution phase. Actual begins
   establish the pending witness, and successful public transitions preserve it. *)
From Stdlib Require Import List Bool Arith QArith Lia.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRDepartureIdentity MachineRequestTrace
  MachineRoundCore MachineBlocking MachineBlockingPreservation MachineProgram
  MachineProgramProgress MachineProgramTermination MachineProgramPublicTermination
  MachineRankedRuns MachineProgramTests MachineProgramTerminationTests.
Import ListNotations.
Local Open Scope nat_scope.

Definition mptt_cold_prepared := match machine_prepare_round mpt_model mpt_initial with
  | RoundCoreSuccess prepared => prepared
  | RoundCoreUnknown _ => MachineRoundPrepared mpt_initial mpt_initial None [] end.

Example public_program_initial_phase_wf departures :
  machine_program_public_wf mpt_program mpt_parameters departures ([],MachineBoundary mpt_initial).
Proof. apply machine_program_public_initial_wf; vm_compute; reflexivity. Qed.

Example public_program_cold_begin_is_actual_step departures :
  machine_program_public_step mpt_program mpt_parameters departures
    ([],MachineBoundary mpt_initial) None ([],MachineAwait mpt_initial).
Proof.
  eapply MachinePublicBegin with (prepared := mptt_cold_prepared)
    (request := LRPendingRequest 0 0 0%Q 1%Q); vm_compute; reflexivity.
Qed.

Example public_program_begin_consumes_only_phase_budget :
  machine_program_public_rank mpt_program ([],MachineBoundary mpt_initial) = 11 /\
  machine_program_public_rank mpt_program ([],MachineAwait mpt_initial) = 10 /\
  lr_service_clock (round_core_service mpt_initial) = 0%Q.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example public_program_begin_establishes_pending_phase departures :
  machine_program_public_wf mpt_program mpt_parameters departures ([],MachineAwait mpt_initial).
Proof.
  split; [apply program_termination_initial_representation|].
  split; [reflexivity|]. exists mptt_cold_prepared, (LRPendingRequest 0 0 0%Q 1%Q).
  split; vm_compute; reflexivity.
Qed.

Example public_program_polling_is_not_execution departures after :
  machine_program_transition mpt_program mpt_parameters None (MachineAwait mpt_initial) =
    RoundCoreSuccess None /\
  ~ machine_program_public_step mpt_program mpt_parameters departures
    ([],MachineAwait mpt_initial) None after.
Proof. split; [reflexivity|apply machine_program_public_no_polling_step]. Qed.

Example public_program_bare_terminal_await_is_not_phase_admitted departures :
  machine_round_core_admitted (machine_program_model mpt_empty mpt_parameters) mpt_empty_initial = true /\
  machine_program_cursor mpt_empty mpt_empty_initial /\
  ~ machine_program_public_wf mpt_empty mpt_parameters departures ([],MachineAwait mpt_empty_initial).
Proof.
  split; [vm_compute; reflexivity|]. split; [split; reflexivity|].
  intros [_ [Hnonterminal _]]. discriminate.
Qed.

Example public_program_bare_terminal_await_is_not_source_completion :
  machine_program_terminal mpt_empty mpt_empty_initial = true /\
  machine_program_public_terminal mpt_empty ([],MachineAwait mpt_empty_initial) = false.
Proof. split; reflexivity. Qed.

Example public_program_final_retirement_is_terminal_boundary :
  machine_program_public_terminal mpt_program ([],MachineBoundary mpt_retired) = true /\
  machine_program_public_rank mpt_program ([],MachineBoundary mpt_at_exit) = 3 /\
  machine_program_public_rank mpt_program ([],MachineBoundary mpt_retired) = 1.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example public_program_initial_prefix_bound departures events after :
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_program_public_path mpt_program mpt_parameters departures
    ([],MachineBoundary mpt_initial) events after -> length events <= 11.
Proof.
  intros Hcoherent Hunique Hpath.
  exact (machine_program_public_path_bound mpt_program mpt_parameters departures
    eq_refl eq_refl Hcoherent Hunique _ _ _
    (public_program_initial_phase_wf departures) Hpath).
Qed.

Example public_program_service_yields_completed_boundary departures :
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_departures_visible departures ->
  machine_program_public_service mpt_program mpt_parameters departures ([],MachineBoundary mpt_initial) ->
  exists events after,
    machine_program_public_path mpt_program mpt_parameters departures
      ([],MachineBoundary mpt_initial) events after /\
    machine_program_public_terminal mpt_program after = true /\ length events <= 11.
Proof.
  intros Hcoherent Hunique Hvisible Hservice.
  exact (machine_program_public_completion_exists mpt_program mpt_parameters departures
    eq_refl eq_refl Hcoherent Hunique _ Hvisible Hservice
    (public_program_initial_phase_wf departures)).
Qed.
