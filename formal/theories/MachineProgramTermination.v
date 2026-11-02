(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Completed-round termination for the independently loaded finite ordinary
   profile. Structural admission and strict decrease quantify over every
   admitted core. Only the environmental service obligation in the rooted
   completion theorem ranges over generated prefixes: it is a condition on
   the independent server execution, not a reachability test on annotations.

   Runs contain actual successful logical rounds, never unsuccessful polling
   calls. A miss obtains a bounded actual departure from pending service.
   The natural rank counts remaining issue/stage work; it is not an
   instruction timing constant, a timing charge, or an optimized WCET. *)
From Stdlib Require Import List Bool Arith QArith Lia.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRDepartureIdentity
  MachineRequestTrace
  MachineRoundCore MachineRoundPreservation MachineBlocking
  MachineBlockingSoundness MachineBlockingPreservation MachineProgram
  MachineProgramProgress MachineRankedRuns.
Import ListNotations.
Local Open Scope Q_scope.

Definition machine_program_state := (list lr_pending_request * machine_round_core)%type.
Definition machine_program_step program parameters departures
    (before : machine_program_state) event (after : machine_program_state) :=
  machine_program_terminal program (snd before) = false /\
  machine_admitted_round (machine_program_model program parameters) departures
    (fst before) (snd before) event (fst after) (snd after).
Definition machine_program_state_wf program parameters departures (state : machine_program_state) :=
  machine_round_representation_wf (machine_program_model program parameters) (snd state) /\
  machine_program_cursor program (snd state) /\
  machine_history_wf (machine_program_model program parameters) departures (fst state) (snd state).
Definition machine_program_path program parameters departures :=
  machine_ranked_path (machine_program_step program parameters departures).
Definition machine_program_maximal program parameters departures :=
  machine_ranked_maximal (machine_program_step program parameters departures).

Lemma machine_program_model_positive model :
  machine_round_model_admitted model = true ->
  0 <= round_core_model_theta model /\ 0 < round_core_model_rho model /\
  0 < round_core_model_request_size model.
Proof.
  unfold machine_round_model_admitted. rewrite !andb_true_iff.
  destruct (Qlt_le_dec 0 (round_core_model_rho model)),
    (Qlt_le_dec 0 (round_core_model_request_size model)); intros [[Htheta Hrate] Hsize];
    try discriminate. apply Qle_bool_iff in Htheta; auto.
Qed.

Section ProgramTermination.
  Variable program : machine_program.
  Variable parameters : machine_round_model.
  Variable departures : lr_departure_trace.
  Let model := machine_program_model program parameters.
  Hypothesis program_admitted : machine_program_admitted program = true.
  Hypothesis model_admitted : machine_round_model_admitted model = true.
  Hypothesis departures_coherent : lr_departure_prefix_coherent departures.
  Hypothesis departures_unique : lr_departure_ids_unique departures.

  Lemma machine_program_round_cursor history core event history' after :
    machine_program_cursor program core ->
    machine_admitted_round model departures history core event history' after ->
    machine_program_cursor program after.
  Proof.
    intros Hcursor Hround. destruct Hround as
      [h c prepared Hprepare Hrequest|
       h c prepared request departure final Hprepare Hrequest Hcontract Hin Hresume].
    - apply machine_program_cursor_set_service.
      eapply machine_program_cursor_preserved; eauto.
    - destruct (machine_resume_derived _ _ _ _ Hresume)
        as [computed [pending [Hcomputed [_ [_ [_ Hafter]]]]]].
      rewrite Hprepare in Hcomputed; inversion Hcomputed; subst computed final.
      apply machine_program_cursor_set_service.
      eapply machine_program_cursor_preserved; eauto.
  Qed.

  Lemma machine_program_step_preserves before event after :
    machine_program_state_wf program parameters departures before ->
    machine_program_step program parameters departures before event after ->
    machine_program_state_wf program parameters departures after.
  Proof.
    destruct before as [history core], after as [history' after].
    intros [Hrepresentation [Hcursor Hhistory]] [_ Hround].
    destruct (machine_program_model_positive _ model_admitted) as [Htheta [Hrate Hsize]].
    split.
    - eapply machine_admitted_round_preserves_representation_wf; eauto.
    - split; [eapply machine_program_round_cursor; eauto|].
      exact (proj2 (machine_admitted_round_sound _ _ _ _ _ _ _
        Htheta Hrate Hsize departures_coherent departures_unique Hhistory Hround)).
  Qed.

  Lemma machine_program_step_decreases before event after :
    machine_program_state_wf program parameters departures before ->
    machine_program_step program parameters departures before event after ->
    (machine_program_rank program (snd after) < machine_program_rank program (snd before))%nat.
  Proof.
    destruct before as [history core], after as [history' after].
    intros [_ [Hcursor _]] [Hterminal Hround].
    destruct Hround as
      [h c prepared Hprepare Hrequest|
       h c prepared request departure final Hprepare Hrequest Hcontract Hin Hresume].
    - rewrite machine_program_rank_set_service.
      eapply machine_program_rank_decreases; eauto.
    - destruct (machine_resume_derived _ _ _ _ Hresume)
        as [computed [pending [Hcomputed [_ [_ [_ Hafter]]]]]].
      rewrite Hprepare in Hcomputed; inversion Hcomputed; subst computed final.
      rewrite machine_program_rank_set_service.
      eapply machine_program_rank_decreases; eauto.
  Qed.

  Theorem machine_program_step_executable history core event history' after :
    machine_program_state_wf program parameters departures (history, core) ->
    machine_program_step program parameters departures (history, core) event (history', after) ->
    machine_program_transition program parameters None (MachineBoundary core) =
      RoundCoreSuccess (Some (MachineBoundary after)) \/
    (machine_program_transition program parameters None (MachineBoundary core) =
      RoundCoreSuccess (Some (MachineAwait core)) /\
     exists departure, In departure (departures (lr_departure_time departure)) /\
       machine_program_transition program parameters (Some departure) (MachineAwait core) =
         RoundCoreSuccess (Some (MachineBoundary after))).
  Proof.
    intros [Hrepresentation [Hcursor Hhistory]] [Hterminal Hround].
    pose proof (proj1 Hrepresentation) as Hcore.
    cbn [fst snd] in Hcore,Hcursor,Hterminal,Hround.
    fold model in Hcore,Hround.
    apply machine_program_cursorb_spec in Hcursor.
    destruct (machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
      as [Hbegin|[Hbegin [departure [Hin Hresume]]]].
    - left. unfold machine_program_transition.
      change ((if machine_program_admitted program && machine_round_model_admitted model then
        if machine_round_core_admitted model core && machine_program_cursorb program core then
        if machine_program_terminal program core then RoundCoreSuccess None
        else machine_transition model None (MachineBoundary core)
        else RoundCoreUnknown RoundInvalidTask else RoundCoreUnknown RoundInvalidModel) =
        RoundCoreSuccess (Some (MachineBoundary after))).
      rewrite program_admitted,model_admitted,Hcore,Hcursor,Hterminal.
      cbn [machine_transition]. now rewrite Hbegin.
    - right. split.
      + unfold machine_program_transition.
        change ((if machine_program_admitted program && machine_round_model_admitted model then
          if machine_round_core_admitted model core && machine_program_cursorb program core then
          if machine_program_terminal program core then RoundCoreSuccess None
          else machine_transition model None (MachineBoundary core)
          else RoundCoreUnknown RoundInvalidTask else RoundCoreUnknown RoundInvalidModel) =
          RoundCoreSuccess (Some (MachineAwait core))).
        rewrite program_admitted,model_admitted,Hcore,Hcursor,Hterminal.
        cbn [machine_transition]. now rewrite Hbegin.
      + exists departure. split; [exact Hin|]. unfold machine_program_transition.
        change ((if machine_program_admitted program && machine_round_model_admitted model then
          if machine_round_core_admitted model core && machine_program_cursorb program core then
          machine_transition model (Some departure) (MachineAwait core)
          else RoundCoreUnknown RoundInvalidTask else RoundCoreUnknown RoundInvalidModel) =
          RoundCoreSuccess (Some (MachineBoundary after))).
        rewrite program_admitted,model_admitted,Hcore,Hcursor.
        cbn [machine_transition]. now rewrite Hresume.
  Qed.

  Theorem machine_program_path_admitted before events after :
    machine_program_path program parameters departures before events after ->
    machine_admitted_run model departures (fst before) (snd before)
      events (fst after) (snd after).
  Proof.
    intros Hpath; induction Hpath; [constructor|].
    destruct H as [_ Hround]. econstructor; eauto.
  Qed.

  Theorem machine_program_initial_state_wf registers :
    machine_round_file_admitted registers = true ->
    machine_program_state_wf program parameters departures
      ([], machine_round_initial model registers (machine_program_entry program)).
  Proof.
    intros Hfile. split; [now apply machine_round_initial_representation_wf|].
    split; [apply machine_program_initial_cursor|apply machine_history_initial].
  Qed.

  Theorem machine_program_prefix_length before events after :
    machine_program_state_wf program parameters departures before ->
    machine_program_path program parameters departures before events after ->
    (length events <= machine_program_rank program (snd before))%nat.
  Proof.
    exact (machine_ranked_path_length
      (machine_program_step program parameters departures)
      (machine_program_state_wf program parameters departures)
      (fun state => machine_program_rank program (snd state))
      machine_program_step_preserves machine_program_step_decreases before events after).
  Qed.

  Theorem machine_program_no_infinite_completed_rounds states events :
    machine_program_state_wf program parameters departures (states 0%nat) ->
    ~ (forall index, machine_program_step program parameters departures
      (states index) (events index) (states (S index))).
  Proof.
    exact (machine_ranked_no_infinite_run
      (machine_program_step program parameters departures)
      (machine_program_state_wf program parameters departures)
      (fun state => machine_program_rank program (snd state))
      machine_program_step_preserves machine_program_step_decreases states events).
  Qed.

  Theorem machine_program_local_progress history core :
    machine_departures_visible departures ->
    machine_program_state_wf program parameters departures (history, core) ->
    (forall prepared request,
      machine_prepare_round model core = RoundCoreSuccess prepared ->
      machine_round_prepared_request prepared = Some request ->
      machine_pending_contract model departures history core) ->
    machine_program_terminal program core = true \/
    exists event after, machine_program_step program parameters departures (history, core) event after.
  Proof.
    intros Hvisible [Hrepresentation [Hcursor Hhistory]] Hserver.
    destruct (machine_program_terminal program core) eqn:Hterminal; [auto|right].
    destruct (machine_program_prepare_total program parameters core
      program_admitted model_admitted (proj1 Hrepresentation) Hcursor) as [prepared Hprepare].
    destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest.
    - pose proof (Hserver _ _ Hprepare Hrequest) as Hcontract.
      destruct (machine_program_model_positive _ model_admitted) as [Htheta [Hrate Hsize]].
      destruct (machine_generated_pending_progress _ _ _ _ _ _
        Htheta Hrate Hsize departures_coherent departures_unique Hvisible
        Hhistory Hcontract Hprepare Hrequest)
        as [departure [after [Hin [Hid [Hdeadline [Hbegin [Hresume Hrest]]]]]]].
      exists (LRServiceRequest (round_core_model_request_size model)),
        (history ++ [machine_core_request model core], after).
      split; [exact Hterminal|]. eapply machine_admitted_resume; eauto.
    - exists LRServiceIdle, (history,
        machine_round_set_service (machine_round_prepared_after prepared)
          (machine_round_tick (round_core_service core))).
      split; [exact Hterminal|]. econstructor; eauto.
  Qed.

  (* The following server obligation is quantified over actual finite prefixes
     from the designated entry, without constraining unreachable annotations. *)
  Definition machine_program_prefix_service (initial : machine_program_state) :=
    forall events history core prepared request,
      machine_program_path program parameters departures initial events (history, core) ->
      machine_prepare_round model core = RoundCoreSuccess prepared ->
      machine_round_prepared_request prepared = Some request ->
      machine_pending_contract model departures history core.

  Definition machine_program_rooted_wf (initial state : machine_program_state) :=
    machine_program_state_wf program parameters departures state /\
    exists events, machine_program_path program parameters departures initial events state.

  Lemma machine_program_rooted_preserves initial before event after :
    machine_program_rooted_wf initial before ->
    machine_program_step program parameters departures before event after ->
    machine_program_rooted_wf initial after.
  Proof.
    intros [Hvalid [events Hpath]] Hstep. split.
    - eapply machine_program_step_preserves; eauto.
    - exists (events ++ [event]). eapply machine_ranked_path_snoc; eauto.
  Qed.

  Lemma machine_program_rooted_progress initial state :
    machine_departures_visible departures -> machine_program_prefix_service initial ->
    machine_program_rooted_wf initial state ->
    machine_program_terminal program (snd state) = true \/
    exists event after, machine_program_step program parameters departures state event after.
  Proof.
    destruct state as [history core]. intros Hvisible Hserver [Hvalid [events Hpath]].
    apply machine_program_local_progress; [exact Hvisible|exact Hvalid|].
    intros prepared request Hprepare Hrequest. eapply Hserver; eauto.
  Qed.

  Theorem machine_program_maximal_terminates initial events after :
    machine_departures_visible departures -> machine_program_prefix_service initial ->
    machine_program_state_wf program parameters departures initial ->
    machine_program_path program parameters departures initial events after ->
    machine_program_maximal program parameters departures after ->
    machine_program_terminal program (snd after) = true.
  Proof.
    intros Hvisible Hserver Hinitial Hpath Hmaximal.
    eapply (machine_ranked_maximal_is_terminal
      (machine_program_step program parameters departures)
      (machine_program_rooted_wf initial)
      (fun state => machine_program_terminal program (snd state) = true)).
    - exact (machine_program_rooted_preserves initial).
    - intros state Hvalid. eapply machine_program_rooted_progress; eauto.
    - split; [exact Hinitial|exists []; constructor].
    - exact Hpath.
    - exact Hmaximal.
  Qed.

  Theorem machine_program_completion_exists initial :
    machine_departures_visible departures -> machine_program_prefix_service initial ->
    machine_program_state_wf program parameters departures initial ->
    exists events after,
      machine_program_path program parameters departures initial events after /\
      machine_program_terminal program (snd after) = true /\
      (length events <= machine_program_rank program (snd initial))%nat.
  Proof.
    intros Hvisible Hserver Hinitial.
    eapply (machine_ranked_terminal_path_exists
      (machine_program_step program parameters departures)
      (machine_program_rooted_wf initial)
      (fun state => machine_program_terminal program (snd state) = true)
      (fun state => machine_program_rank program (snd state))).
    - exact (machine_program_rooted_preserves initial).
    - intros before event after [Hvalid _] Hstep.
      eapply machine_program_step_decreases; eauto.
    - intros state Hvalid. eapply machine_program_rooted_progress; eauto.
    - split; [exact Hinitial|exists []; constructor].
  Qed.
End ProgramTermination.

Print Assumptions machine_program_prefix_length.
Print Assumptions machine_program_no_infinite_completed_rounds.
Print Assumptions machine_program_local_progress.
Print Assumptions machine_program_maximal_terminates.
Print Assumptions machine_program_completion_exists.
