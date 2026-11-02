(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Public begin/resume prefixes project to completed service rounds. Beginning
   a pending request is a structural stutter, not service completion. Every
   actual successful public prefix has the projected run; no completion is
   guessed for an open prefix. Architectural correspondence and LR embedding
   reuse this projection. This is not independent-schedule timing coverage
   and does not instantiate certificate checking. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import RegisterIdentity LRService LRPendingEvents LRDepartureIdentity
  LRAbstraction LRStateDomain LRSemantics MachineRoundCore MachineBlocking
  MachineBlockingSoundness MachineBlockingPreservation MachineRankedRuns MachineProgram MachineProgramTermination
  MachineProgramPublicTermination MachineProgramSequential MachineProgramInterface SemanticInterfaces.
Import ListNotations.

Theorem machine_program_public_step_projects program parameters departures before input after :
  machine_program_public_step program parameters departures before input after ->
  machine_program_public_base before = machine_program_public_base after \/
  exists event, machine_admitted_round (machine_program_model program parameters) departures
    (fst before) (machine_blocking_core (snd before)) event
    (fst after) (machine_blocking_core (snd after)).
Proof.
  intros Hstep; destruct Hstep.
  - right; exists LRServiceIdle; cbn [fst snd machine_blocking_core]; econstructor; eauto.
  - left; reflexivity.
  - right; exists (LRServiceRequest (round_core_model_request_size
      (machine_program_model program parameters))); cbn [fst snd machine_blocking_core].
    eapply machine_admitted_resume; eauto.
Qed.

Theorem machine_program_public_path_projects program parameters departures before inputs after :
  machine_program_public_path program parameters departures before inputs after ->
  exists events, machine_admitted_run (machine_program_model program parameters) departures
    (fst before) (machine_blocking_core (snd before)) events
    (fst after) (machine_blocking_core (snd after)).
Proof.
  intros Hpath; induction Hpath as [state|before input middle inputs after Hstep Hpath IH].
  - exists []; constructor.
  - destruct IH as [events Hrun].
    destruct (machine_program_public_step_projects _ _ _ _ _ _ Hstep)
      as [Hsame|[event Hround]].
    + unfold machine_program_public_base in Hsame.
      apply (f_equal (@fst (list lr_pending_request) machine_round_core)) in Hsame as Hhistory.
      apply (f_equal (@snd (list lr_pending_request) machine_round_core)) in Hsame as Hcore.
      cbn in Hhistory,Hcore. exists events; now rewrite Hhistory,Hcore.
    + exists (event::events); econstructor; eauto.
Qed.

Theorem machine_program_public_terminal_sequential program parameters registers departures inputs history after :
  machine_program_admitted program=true -> machine_round_file_admitted registers=true ->
  machine_program_public_path program parameters departures
    ([],MachineBoundary (machine_round_initial (machine_program_model program parameters)
      registers (machine_program_entry program))) inputs (history,MachineBoundary after) ->
  machine_program_terminal program after=true ->
  machine_program_sequential_prefix program registers (length (machine_program_code program))
    (round_core_registers after).
Proof.
  intros Hprogram Hfile Hpath Hterminal.
  destruct (machine_program_public_path_projects _ _ _ _ _ _ Hpath) as [events Hrun].
  exact (machine_program_terminal_sequential_result program parameters registers departures events history after
    Hprogram Hfile Hrun Hterminal).
Qed.

Theorem machine_program_interface_maximal_sequential program environment inputs after :
  semantic_admitted machine_program_semantics program environment ->
  machine_program_prefix_environment program environment ->
  machine_program_semantic_path program environment
    (program_environment_initial program environment) inputs after ->
  machine_ranked_maximal (semantic_step machine_program_semantics program environment) after ->
  semantic_terminal machine_program_semantics program environment after /\
  machine_program_sequential_prefix program (program_environment_registers environment)
    (length (machine_program_code program))
    (round_core_registers (machine_blocking_core (snd after))).
Proof.
  intros Hadmitted Hservice Hpath Hmaximal.
  pose proof (@machine_program_interface_maximal_terminal program environment inputs after
    Hadmitted Hservice Hpath Hmaximal) as Hterminal.
  split; [exact Hterminal|].
  destruct after as [history [core|core]]; [|discriminate].
  destruct Hadmitted as [Hprogram [Hmodel [Hfile Hrest]]].
  exact (machine_program_public_terminal_sequential program (program_environment_parameters environment)
    (program_environment_registers environment) (program_environment_departures environment)
    inputs history core Hprogram Hfile Hpath Hterminal).
Qed.

Theorem machine_program_public_prefix_embedding program parameters registers departures inputs after :
  (0 <= round_core_model_theta (machine_program_model program parameters))%Q ->
  (0 < round_core_model_rho (machine_program_model program parameters))%Q ->
  (0 < round_core_model_request_size (machine_program_model program parameters))%Q ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_program_public_path program parameters departures
    ([],MachineBoundary (machine_round_initial (machine_program_model program parameters)
      registers (machine_program_entry program))) inputs after ->
  exists events,
    machine_admitted_run (machine_program_model program parameters) departures []
      (machine_round_initial (machine_program_model program parameters) registers
        (machine_program_entry program)) events (fst after) (machine_blocking_core (snd after)) /\
    lr_embedding_gamma (round_core_model_theta (machine_program_model program parameters))
      (round_core_model_rho (machine_program_model program parameters))
      (lr_abstract_run (round_core_model_theta (machine_program_model program parameters))
        (round_core_model_rho (machine_program_model program parameters)) events (lr_pair_principal (0,0)))
      (round_core_service (machine_blocking_core (snd after))).
Proof.
  intros Htheta Hrate Hsize Hcoherent Hunique Hpath.
  destruct (machine_program_public_path_projects _ _ _ _ _ _ Hpath) as [events Hrun].
  exists events; split; [exact Hrun|].
  exact (machine_generated_initial_embedding (machine_program_model program parameters)
    departures registers (machine_program_entry program) events (fst after)
    (machine_blocking_core (snd after)) Htheta Hrate Hsize Hcoherent Hunique Hrun).
Qed.


(* The same projection is valid for arbitrary consistent entry histories; the
   source cursor, nonempty pipeline and LR history are not reset. The abstract
   service run is still driven by the actual observed event word. *)
Theorem machine_program_public_entry_embedding program parameters departures history before inputs final_history after abstraction :
  (0 <= round_core_model_theta (machine_program_model program parameters))%Q ->
  (0 < round_core_model_rho (machine_program_model program parameters))%Q ->
  (0 < round_core_model_request_size (machine_program_model program parameters))%Q ->
  lr_departure_prefix_coherent departures -> lr_departure_ids_unique departures ->
  machine_history_wf (machine_program_model program parameters) departures history
    (machine_blocking_core before) ->
  machine_program_public_path program parameters departures
    (history,before) inputs (final_history,after) ->
  lr_embedding_gamma (round_core_model_theta (machine_program_model program parameters))
    (round_core_model_rho (machine_program_model program parameters)) abstraction
    (round_core_service (machine_blocking_core before)) ->
  exists events,
    machine_admitted_run (machine_program_model program parameters) departures history
      (machine_blocking_core before) events final_history (machine_blocking_core after) /\
    lr_embedding_gamma (round_core_model_theta (machine_program_model program parameters))
      (round_core_model_rho (machine_program_model program parameters))
      (lr_abstract_run (round_core_model_theta (machine_program_model program parameters))
        (round_core_model_rho (machine_program_model program parameters)) events abstraction)
      (round_core_service (machine_blocking_core after)).
Proof.
  intros Htheta Hrate Hsize Hcoherent Hunique Hhistory Hpath Hentry.
  destruct (machine_program_public_path_projects _ _ _ _ _ _ Hpath) as [events Hrun].
  exists events; split; [exact Hrun|].
  exact (machine_generated_run_embedding (machine_program_model program parameters)
    departures history (machine_blocking_core before) events final_history
    (machine_blocking_core after) abstraction Htheta Hrate Hsize Hcoherent Hunique Hhistory Hrun Hentry).
Qed.

Print Assumptions machine_program_public_entry_embedding.

Print Assumptions machine_program_public_path_projects.
Print Assumptions machine_program_interface_maximal_sequential.
Print Assumptions machine_program_public_prefix_embedding.
