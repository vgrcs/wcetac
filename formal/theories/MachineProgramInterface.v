(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Actual finite ordinary-program instance of SemanticInterfaces. Immutable
   code comes from the independent program; parameter images are discarded.
   Histories are semantic proof states, not new executable machine fields.

   Structural well-formedness is the existing public phase/representation,
   cursor and LR-history predicate. It does not imply operand or snapshot
   provenance, full LRU representation, or the complete ISA semantics.
   Environmental progress is separate: pending service is required only on
   relevant generated prefixes in the maximal-execution theorem. Annotation
   admission is not strengthened to require reachability. *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import RegisterIdentity SemanticInterfaces MachineRankedRuns
  LRService LRRoundHistory LRSemantics LRPendingEvents LRDepartureIdentity MachineRequestTrace
  MachineRoundCore MachineRoundPreservation MachineBlocking MachineBlockingSoundness
  MachineBlockingPreservation MachineProgram MachineProgramProgress
  MachineProgramTermination MachineProgramPublicTermination.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Record machine_program_environment := MachineProgramEnvironment {
  program_environment_parameters : machine_round_model;
  program_environment_registers : register_file Z;
  program_environment_departures : lr_departure_trace
}.
Definition program_environment_model program environment :=
  machine_program_model program (program_environment_parameters environment).
Definition program_environment_initial program environment : machine_program_public_state :=
  ([],MachineBoundary (machine_round_initial (program_environment_model program environment)
    (program_environment_registers environment) (machine_program_entry program))).
Definition program_environment_admitted program environment :=
  machine_program_admitted program = true /\
  machine_round_model_admitted (program_environment_model program environment) = true /\
  machine_round_file_admitted (program_environment_registers environment) = true /\
  lr_departure_prefix_coherent (program_environment_departures environment) /\
  lr_departure_ids_unique (program_environment_departures environment) /\
  machine_departures_visible (program_environment_departures environment).

Definition machine_program_semantics :
    semantic_machine machine_program machine_program_environment machine_program_public_state
      (option lr_departure_event) :=
  {| semantic_admitted := program_environment_admitted;
     semantic_wf := fun program environment => machine_program_public_wf program
       (program_environment_parameters environment) (program_environment_departures environment);
     semantic_initial := fun program environment state => state = program_environment_initial program environment;
     semantic_step := fun program environment => machine_program_public_step program
       (program_environment_parameters environment) (program_environment_departures environment);
     semantic_terminal := fun program _ state => machine_program_public_terminal program state = true;
     semantic_clock := fun state => lr_service_clock (round_core_service (machine_blocking_core (snd state))) |}.

Theorem machine_program_interface_clock_monotone program environment before input after :
  semantic_step machine_program_semantics program environment before input after ->
  semantic_clock machine_program_semantics before <= semantic_clock machine_program_semantics after.
Proof.
  intros Hstep; destruct Hstep; cbn [semantic_clock machine_program_semantics snd machine_blocking_core].
  - cbn [machine_round_set_service round_core_service machine_round_tick lr_service_clock]. lra.
  - apply Qle_refl.
  - destruct (machine_resume_derived _ _ _ _ H4)
      as [computed [pending [Hcomputed [_ [_ [_ Hafter]]]]]].
    subst after. cbn [machine_round_set_service round_core_service lr_round_after lr_service_clock].
    rewrite (machine_prepare_round_before _ _ _ Hcomputed).
    pose proof (Q.le_max_l (lr_service_clock (round_core_service core) + 1) (lr_departure_time departure)); lra.
Qed.

Theorem machine_program_interface_laws : semantic_machine_laws machine_program_semantics.
Proof.
  constructor; cbn [semantic_admitted semantic_initial semantic_wf semantic_step
    semantic_terminal machine_program_semantics].
  - intros program environment state [_ [_ [Hfile _]]] ->.
    apply machine_program_public_initial_wf; exact Hfile.
  - intros program environment before input after
      [Hprogram [Hmodel [Hfile [Hcoherent [Hunique Hvisible]]]]] Hwf Hstep.
    eapply machine_program_public_preserves; eauto.
  - intros program environment before input after Hadmitted Hwf Hstep.
    apply machine_program_interface_clock_monotone in Hstep; exact Hstep.
  - intros program environment [history [core|core]] Hadmitted Hwf Hterminal input after Hstep.
    + inversion Hstep; subst; cbn [machine_program_public_terminal snd] in Hterminal; congruence.
    + discriminate.
Qed.

Definition machine_program_progress_scope program environment (state : machine_program_public_state) :=
  match snd state with
  | MachineBoundary _ => True
  | MachineAwait core => machine_pending_contract (program_environment_model program environment)
      (program_environment_departures environment) (fst state) core end.

Theorem machine_program_interface_progress :
  semantic_progress_laws machine_program_semantics machine_program_progress_scope.
Proof.
  constructor. intros program environment [history [core|core]]
      [Hprogram [Hmodel [Hfile [Hcoherent [Hunique Hvisible]]]]] Hwf Hscope.
  - destruct (machine_program_terminal program core) eqn:Hterminal; [now left|right].
    destruct Hwf as [[Hrepresentation [Hcursor Hhistory]] Hphase].
    destruct (machine_program_prepare_total program (program_environment_parameters environment) core
      Hprogram Hmodel (proj1 Hrepresentation) Hcursor) as [prepared Hprepare].
    destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest.
    + exists None,(history,MachineAwait core). eapply MachinePublicBegin; eauto.
    + exists None,(history,MachineBoundary
        (machine_round_set_service (machine_round_prepared_after prepared)
          (machine_round_tick (round_core_service core)))).
      eapply MachinePublicTick; eauto.
  - right.
    destruct (machine_program_public_pending_progress program (program_environment_parameters environment)
      (program_environment_departures environment) Hmodel Hcoherent Hunique history core
      Hvisible Hwf Hscope) as [departure [after [Hdeadline Hstep]]].
    exists (Some departure),(history ++ [machine_core_request (program_environment_model program environment) core],
      MachineBoundary after). exact Hstep.
Qed.

(* Both directions reuse the existing wrapper correspondence. Successful
   executable transitions are covered when their external departure is
   observed and the state-local pending-service premise is satisfied. *)
Theorem machine_program_interface_executable program environment before input after :
  semantic_admitted machine_program_semantics program environment ->
  semantic_wf machine_program_semantics program environment before ->
  semantic_step machine_program_semantics program environment before input after ->
  machine_program_transition program (program_environment_parameters environment) input (snd before) =
    RoundCoreSuccess (Some (snd after)).
Proof.
  intros [Hprogram [Hmodel Hrest]] Hwf Hstep.
  exact (machine_program_public_executable program (program_environment_parameters environment)
    (program_environment_departures environment) Hprogram Hmodel before input after Hwf Hstep).
Qed.

Theorem machine_program_interface_covers_success program environment history before input after :
  semantic_admitted machine_program_semantics program environment ->
  semantic_wf machine_program_semantics program environment (history,before) ->
  (match input with None => True | Some departure =>
    In departure (program_environment_departures environment (lr_departure_time departure)) end) ->
  machine_program_progress_scope program environment (history,before) ->
  machine_program_transition program (program_environment_parameters environment) input before =
    RoundCoreSuccess (Some after) ->
  exists history', semantic_step machine_program_semantics program environment
    (history,before) input (history',after).
Proof.
  intros [Hprogram [Hmodel Hrest]] Hwf Hobserved Hscope Hsuccess.
  exact (machine_program_public_covers_success program (program_environment_parameters environment)
    (program_environment_departures environment) Hprogram Hmodel history before input after
    Hwf Hobserved Hscope Hsuccess).
Qed.

Definition machine_program_semantic_path program environment :=
  machine_ranked_path (semantic_step machine_program_semantics program environment).
Definition machine_program_prefix_environment program environment :=
  forall events state, machine_program_semantic_path program environment
    (program_environment_initial program environment) events state ->
    machine_program_progress_scope program environment state.

Theorem machine_program_interface_prefix_service program environment :
  machine_program_prefix_environment program environment ->
  machine_program_public_service program (program_environment_parameters environment)
    (program_environment_departures environment) (program_environment_initial program environment).
Proof.
  intros Hprefix events history core Hpath.
  exact (Hprefix events (history,MachineAwait core) Hpath).
Qed.

Theorem machine_program_interface_maximal_terminal program environment events after :
  semantic_admitted machine_program_semantics program environment ->
  machine_program_prefix_environment program environment ->
  machine_program_semantic_path program environment
    (program_environment_initial program environment) events after ->
  machine_ranked_maximal (semantic_step machine_program_semantics program environment) after ->
  semantic_terminal machine_program_semantics program environment after.
Proof.
  intros [Hprogram [Hmodel [Hfile [Hcoherent [Hunique Hvisible]]]]] Hservice Hpath Hmaximal.
  eapply machine_program_public_maximal_terminates;
    eauto using machine_program_interface_prefix_service, machine_program_public_initial_wf.
Qed.

Theorem machine_program_interface_no_infinite_run program environment states inputs :
  semantic_admitted machine_program_semantics program environment ->
  semantic_initial machine_program_semantics program environment (states 0%nat) ->
  ~ (forall index, semantic_step machine_program_semantics program environment
    (states index) (inputs index) (states (S index))).
Proof.
  intros [Hprogram [Hmodel [Hfile [Hcoherent [Hunique Hvisible]]]]] Hinitial.
  eapply machine_program_public_no_infinite_run; eauto.
  rewrite Hinitial. apply machine_program_public_initial_wf; exact Hfile.
Qed.

Theorem machine_program_interface_completed_run program environment :
  semantic_admitted machine_program_semantics program environment ->
  machine_program_prefix_environment program environment ->
  exists events after,
    machine_program_semantic_path program environment
      (program_environment_initial program environment) events after /\
    semantic_terminal machine_program_semantics program environment after /\
    (length events <= 10 * length (machine_program_code program) + 1)%nat.
Proof.
  intros [Hprogram [Hmodel [Hfile [Hcoherent [Hunique Hvisible]]]]] Hservice.
  destruct (machine_program_public_completion_exists program (program_environment_parameters environment)
    (program_environment_departures environment) Hprogram Hmodel Hcoherent Hunique
    (program_environment_initial program environment) Hvisible
    (machine_program_interface_prefix_service Hservice)
    (machine_program_public_initial_wf program (program_environment_parameters environment)
      (program_environment_departures environment) (program_environment_registers environment) Hfile))
      as [events [after [Hpath [Hterminal Hlength]]]].
  exists events,after. split; [exact Hpath|]. split; [exact Hterminal|].
  unfold program_environment_initial, program_environment_model in Hlength.
  rewrite machine_program_public_initial_rank in Hlength. exact Hlength.
Qed.

Print Assumptions machine_program_interface_laws.
Print Assumptions machine_program_interface_progress.
Print Assumptions machine_program_interface_maximal_terminal.
Print Assumptions machine_program_interface_no_infinite_run.
Print Assumptions machine_program_interface_completed_run.

Print Assumptions machine_program_interface_covers_success.
