(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Public begin/resume termination, including the possibly pending phase.
   The phase invariant is derived from initialization and executable steps;
   it is not presently part of arbitrary annotation admission. In particular,
   a structurally admitted Await core alone need not contain a request.

   Only successful transitions are steps. Unsuccessful polling has no event,
   elapsed round, or self-loop. Pending progress is supplied by the explicit
   LR service contract on generated prefixes, not by a polling fairness axiom.
   Histories and phase witnesses remain proof-only arguments. *)
From Stdlib Require Import List Bool Arith QArith Lia.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRDepartureIdentity
  MachineRequestTrace MachineRoundCore MachineRoundPreservation MachineBlocking
  MachineBlockingSoundness MachineBlockingPreservation MachineProgram
  MachineProgramProgress MachineProgramTermination MachineRankedRuns.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_program_public_state :=
  (list lr_pending_request * machine_blocking_state)%type.
Definition machine_program_public_base (state : machine_program_public_state) : machine_program_state :=
  (fst state, machine_blocking_core (snd state)).
Definition machine_program_public_terminal program (state : machine_program_public_state) :=
  match snd state with
  | MachineBoundary core => machine_program_terminal program core
  | MachineAwait _ => false end.
Definition machine_program_public_rank program (state : machine_program_public_state) :=
  2 * machine_program_rank program (machine_blocking_core (snd state)) +
  match snd state with MachineBoundary _ => 1 | MachineAwait _ => 0 end.
Definition machine_program_public_wf program parameters departures (state : machine_program_public_state) :=
  machine_program_state_wf program parameters departures (machine_program_public_base state) /\
  match snd state with
  | MachineBoundary _ => True
  | MachineAwait core => machine_program_terminal program core = false /\
      exists prepared request,
        machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared /\
        machine_round_prepared_request prepared = Some request end.

Inductive machine_program_public_step program parameters departures :
    machine_program_public_state -> option lr_departure_event -> machine_program_public_state -> Prop :=
| MachinePublicTick history core prepared :
    machine_program_terminal program core = false ->
    machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
    machine_round_prepared_request prepared = None ->
    machine_program_public_step program parameters departures (history, MachineBoundary core) None
      (history, MachineBoundary (machine_round_set_service (machine_round_prepared_after prepared)
        (machine_round_tick (round_core_service core))))
| MachinePublicBegin history core prepared request :
    machine_program_terminal program core = false ->
    machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
    machine_round_prepared_request prepared = Some request ->
    machine_program_public_step program parameters departures (history, MachineBoundary core) None
      (history, MachineAwait core)
| MachinePublicResume history core prepared request departure after :
    machine_program_terminal program core = false ->
    machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
    machine_round_prepared_request prepared = Some request ->
    machine_pending_contract (machine_program_model program parameters) departures history core ->
    In departure (departures (lr_departure_time departure)) ->
    machine_resume_round (machine_program_model program parameters) core departure = Some after ->
    machine_program_public_step program parameters departures (history, MachineAwait core) (Some departure)
      (history ++ [machine_core_request (machine_program_model program parameters) core], MachineBoundary after).

Definition machine_program_public_path program parameters departures :=
  machine_ranked_path (machine_program_public_step program parameters departures).
Definition machine_program_public_maximal program parameters departures :=
  machine_ranked_maximal (machine_program_public_step program parameters departures).

Theorem machine_program_public_no_polling_step program parameters departures history core after :
  ~ machine_program_public_step program parameters departures (history, MachineAwait core) None after.
Proof. intros H; inversion H. Qed.

Section PublicTermination.
  Variable program : machine_program.
  Variable parameters : machine_round_model.
  Variable departures : lr_departure_trace.
  Let model := machine_program_model program parameters.
  Hypothesis program_admitted : machine_program_admitted program = true.
  Hypothesis model_admitted : machine_round_model_admitted model = true.
  Hypothesis departures_coherent : lr_departure_prefix_coherent departures.
  Hypothesis departures_unique : lr_departure_ids_unique departures.

  Theorem machine_program_public_preserves before input after :
    machine_program_public_wf program parameters departures before ->
    machine_program_public_step program parameters departures before input after ->
    machine_program_public_wf program parameters departures after.
  Proof.
    intros [Hbase Hphase] Hstep. destruct Hstep.
    - split; [|exact I].
      eapply machine_program_step_preserves with (event := LRServiceIdle);
        eauto. split; [exact H|econstructor; eauto].
    - split; [exact Hbase|]. split; [exact H|eauto].
    - split; [|exact I].
      eapply machine_program_step_preserves
        with (event := LRServiceRequest (round_core_model_request_size model));
        eauto. split; [exact H|eapply machine_admitted_resume; eauto].
  Qed.

  Theorem machine_program_public_decreases before input after :
    machine_program_public_wf program parameters departures before ->
    machine_program_public_step program parameters departures before input after ->
    machine_program_public_rank program after < machine_program_public_rank program before.
  Proof.
    intros [Hbase Hphase] Hstep. destruct Hstep.
    - assert (Hround : machine_program_step program parameters departures
        (history,core) LRServiceIdle
        (history,machine_round_set_service (machine_round_prepared_after prepared)
          (machine_round_tick (round_core_service core)))).
      { split; [exact H|econstructor; eauto]. }
      pose proof (machine_program_step_decreases _ _ _ program_admitted _ _ _ Hbase Hround) as Hrank.
      unfold machine_program_public_rank.
      cbn [machine_program_public_base snd machine_blocking_core] in Hrank |- *; lia.
    - unfold machine_program_public_rank. cbn [snd machine_blocking_core]; lia.
    - assert (Hround : machine_program_step program parameters departures
        (history,core) (LRServiceRequest (round_core_model_request_size model))
        (history ++ [machine_core_request model core],after)).
      { split; [exact H|eapply machine_admitted_resume; eauto]. }
      pose proof (machine_program_step_decreases _ _ _ program_admitted _ _ _ Hbase Hround) as Hrank.
      unfold machine_program_public_rank.
      cbn [machine_program_public_base snd machine_blocking_core] in Hrank |- *; lia.
  Qed.

  Theorem machine_program_public_executable before input after :
    machine_program_public_wf program parameters departures before ->
    machine_program_public_step program parameters departures before input after ->
    machine_program_transition program parameters input (snd before) =
      RoundCoreSuccess (Some (snd after)).
  Proof.
    intros [[Hrepresentation [Hcursor Hhistory]] Hphase] Hstep.
    pose proof (proj1 Hrepresentation) as Hcore.
    apply machine_program_cursorb_spec in Hcursor.
    destruct Hstep;
      cbn [machine_program_public_base fst snd machine_blocking_core] in Hcore,Hcursor |- *;
      unfold machine_program_transition; fold model;
      rewrite program_admitted,model_admitted;
      fold model in Hcore; rewrite Hcore,Hcursor; cbn [andb]; rewrite ?H.
    - cbn [machine_transition].
      pose proof (machine_begin_tick _ _ _ H0 H1) as Hbegin.
      rewrite (machine_prepare_round_before _ _ _ H0) in Hbegin.
      fold model in Hbegin. now rewrite Hbegin.
    - cbn [machine_transition]. pose proof (machine_begin_miss _ _ _ _ H0 H1) as Hbegin.
      fold model in Hbegin. now rewrite Hbegin.
    - cbn [machine_transition]. fold model in H4. now rewrite H4.
  Qed.

  (* Converse coverage is essential: the proof relation covers every
     successful public transition admitted by the independent server, not
     merely a selected terminating subset of executable transitions. *)
  Theorem machine_program_public_covers_success history before input after :
    machine_program_public_wf program parameters departures (history,before) ->
    (match input with None => True | Some departure =>
      In departure (departures (lr_departure_time departure)) end) ->
    (match before with MachineBoundary _ => True | MachineAwait core =>
      machine_pending_contract model departures history core end) ->
    machine_program_transition program parameters input before = RoundCoreSuccess (Some after) ->
    exists history', machine_program_public_step program parameters departures
      (history,before) input (history',after).
  Proof.
    intros [[Hrepresentation [Hcursor Hhistory]] Hphase] Hobserved Hserver Hsuccess.
    pose proof (proj1 Hrepresentation) as Hcore.
    apply machine_program_cursorb_spec in Hcursor.
    destruct before as [core|core], input as [departure|];
      cbn [machine_program_public_base fst snd machine_blocking_core] in Hcore,Hcursor,Hphase,Hobserved,Hserver;
      unfold machine_program_transition in Hsuccess; fold model in Hsuccess,Hcore;
      rewrite program_admitted,model_admitted,Hcore,Hcursor in Hsuccess;
      cbn [andb] in Hsuccess.
    - destruct (machine_program_terminal program core); discriminate.
    - destruct (machine_program_terminal program core) eqn:Hterminal; [discriminate|].
      cbn [machine_transition] in Hsuccess.
      unfold machine_begin_round in Hsuccess.
      destruct (machine_prepare_round model core) as [prepared|reason] eqn:Hprepare; [|discriminate].
      destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest;
        inversion Hsuccess; subst after; exists history.
      + eapply MachinePublicBegin; eauto.
      + rewrite (machine_prepare_round_before _ _ _ Hprepare).
        eapply MachinePublicTick; eauto.
    - cbn [machine_transition] in Hsuccess.
      destruct (machine_resume_round model core departure) as [resumed|] eqn:Hresume; [|discriminate].
      inversion Hsuccess; subst after.
      destruct Hphase as [Hterminal [prepared [request [Hprepare Hrequest]]]].
      exists (history ++ [machine_core_request model core]). eapply MachinePublicResume; eauto.
    - discriminate.
  Qed.

  Theorem machine_program_public_path_bound before events after :
    machine_program_public_wf program parameters departures before ->
    machine_program_public_path program parameters departures before events after ->
    length events <= machine_program_public_rank program before.
  Proof.
    exact (machine_ranked_path_length
      (machine_program_public_step program parameters departures)
      (machine_program_public_wf program parameters departures)
      (machine_program_public_rank program)
      machine_program_public_preserves machine_program_public_decreases before events after).
  Qed.

  Theorem machine_program_public_no_infinite_run states inputs :
    machine_program_public_wf program parameters departures (states 0) ->
    ~ (forall index, machine_program_public_step program parameters departures
      (states index) (inputs index) (states (S index))).
  Proof.
    exact (machine_ranked_no_infinite_run
      (machine_program_public_step program parameters departures)
      (machine_program_public_wf program parameters departures)
      (machine_program_public_rank program)
      machine_program_public_preserves machine_program_public_decreases states inputs).
  Qed.

  (* A proof of actual bounded completion is retained in the public phase
     theorem; no assumed endpoint is put into an awaiting machine state. *)
  Theorem machine_program_public_pending_progress history core :
    machine_departures_visible departures ->
    machine_program_public_wf program parameters departures (history, MachineAwait core) ->
    machine_pending_contract model departures history core ->
    exists departure after,
      (lr_departure_time departure <= machine_pending_deadline model history core)%Q /\
      machine_program_public_step program parameters departures
        (history,MachineAwait core) (Some departure)
        (history ++ [machine_core_request model core],MachineBoundary after).
  Proof.
    intros Hvisible [Hbase [Hterminal [prepared [request [Hprepare Hrequest]]]]] Hserver.
    destruct Hbase as [Hrepresentation [Hcursor Hhistory]].
    destruct (machine_program_model_positive _ model_admitted) as [Htheta [Hrate Hsize]].
    destruct (machine_generated_pending_progress _ _ _ _ _ _
      Htheta Hrate Hsize departures_coherent departures_unique Hvisible
      Hhistory Hserver Hprepare Hrequest)
      as [departure [after [Hin [Hid [Hdeadline [Hbegin [Hresume Hrest]]]]]]].
    exists departure,after. split; [exact Hdeadline|].
    eapply MachinePublicResume; eauto.
  Qed.

  Definition machine_program_public_service initial :=
    forall events history core,
      machine_program_public_path program parameters departures initial events (history,MachineAwait core) ->
      machine_pending_contract model departures history core.
  Definition machine_program_public_rooted initial state :=
    machine_program_public_wf program parameters departures state /\
    exists events, machine_program_public_path program parameters departures initial events state.

  Lemma machine_program_public_rooted_preserves initial before input after :
    machine_program_public_rooted initial before ->
    machine_program_public_step program parameters departures before input after ->
    machine_program_public_rooted initial after.
  Proof.
    intros [Hvalid [events Hpath]] Hstep. split.
    - eapply machine_program_public_preserves; eauto.
    - exists (events ++ [input]). eapply machine_ranked_path_snoc; eauto.
  Qed.

  Theorem machine_program_public_prefix_covers_success initial events history before input after :
    machine_program_public_service initial ->
    machine_program_public_wf program parameters departures initial ->
    machine_program_public_path program parameters departures initial events (history,before) ->
    (match input with None => True | Some departure =>
      In departure (departures (lr_departure_time departure)) end) ->
    machine_program_transition program parameters input before = RoundCoreSuccess (Some after) ->
    exists history',
      machine_program_public_path program parameters departures initial (events ++ [input]) (history',after) /\
      machine_program_public_wf program parameters departures (history',after).
  Proof.
    intros Hserver Hinitial Hpath Hobserved Hsuccess.
    pose proof (machine_ranked_path_valid
      (machine_program_public_step program parameters departures)
      (machine_program_public_wf program parameters departures)
      machine_program_public_preserves _ _ _ Hinitial Hpath) as Hbefore.
    assert (Hpending : match before with MachineBoundary _ => True | MachineAwait core =>
      machine_pending_contract model departures history core end).
    { destruct before; [exact I|eapply Hserver; exact Hpath]. }
    destruct (machine_program_public_covers_success _ _ _ _ Hbefore Hobserved Hpending Hsuccess)
      as [history' Hstep].
    exists history'. split.
    - eapply machine_ranked_path_snoc; eauto.
    - eapply machine_program_public_preserves; eauto.
  Qed.

  Lemma machine_program_public_rooted_progress initial state :
    machine_departures_visible departures -> machine_program_public_service initial ->
    machine_program_public_rooted initial state ->
    machine_program_public_terminal program state = true \/
    exists input after, machine_program_public_step program parameters departures state input after.
  Proof.
    destruct state as [history [core|core]].
    - intros Hvisible Hserver [[Hbase Hphase] [events Hpath]].
      destruct (machine_program_terminal program core) eqn:Hterminal; [now left|right].
      destruct Hbase as [Hrepresentation [Hcursor Hhistory]].
      destruct (machine_program_prepare_total program parameters core
        program_admitted model_admitted (proj1 Hrepresentation) Hcursor) as [prepared Hprepare].
      destruct (machine_round_prepared_request prepared) as [request|] eqn:Hrequest.
      + exists None, (history, MachineAwait core). eapply MachinePublicBegin; eauto.
      + exists None, (history, MachineBoundary
          (machine_round_set_service (machine_round_prepared_after prepared)
            (machine_round_tick (round_core_service core)))).
        eapply MachinePublicTick; eauto.
    - intros Hvisible Hserver [Hvalid [events Hpath]]. right.
      destruct (machine_program_public_pending_progress history core Hvisible Hvalid
        (Hserver _ _ _ Hpath)) as [departure [after [Hdeadline Hstep]]].
      exists (Some departure), (history ++ [machine_core_request model core],MachineBoundary after).
      exact Hstep.
  Qed.

  Theorem machine_program_public_maximal_terminates initial events after :
    machine_departures_visible departures -> machine_program_public_service initial ->
    machine_program_public_wf program parameters departures initial ->
    machine_program_public_path program parameters departures initial events after ->
    machine_program_public_maximal program parameters departures after ->
    machine_program_public_terminal program after = true.
  Proof.
    intros Hvisible Hserver Hinitial Hpath Hmaximal.
    eapply (machine_ranked_maximal_is_terminal
      (machine_program_public_step program parameters departures)
      (machine_program_public_rooted initial)
      (fun state => machine_program_public_terminal program state = true)).
    - exact (machine_program_public_rooted_preserves initial).
    - intros state Hvalid. eapply machine_program_public_rooted_progress; eauto.
    - split; [exact Hinitial|exists []; constructor].
    - exact Hpath.
    - exact Hmaximal.
  Qed.

  Theorem machine_program_public_completion_exists initial :
    machine_departures_visible departures -> machine_program_public_service initial ->
    machine_program_public_wf program parameters departures initial ->
    exists events after,
      machine_program_public_path program parameters departures initial events after /\
      machine_program_public_terminal program after = true /\
      length events <= machine_program_public_rank program initial.
  Proof.
    intros Hvisible Hserver Hinitial.
    eapply (machine_ranked_terminal_path_exists
      (machine_program_public_step program parameters departures)
      (machine_program_public_rooted initial)
      (fun state => machine_program_public_terminal program state = true)
      (machine_program_public_rank program)).
    - exact (machine_program_public_rooted_preserves initial).
    - intros before input after [Hvalid _] Hstep.
      eapply machine_program_public_decreases; eauto.
    - intros state Hvalid. eapply machine_program_public_rooted_progress; eauto.
    - split; [exact Hinitial|exists []; constructor].
  Qed.

  Theorem machine_program_public_initial_wf registers :
    machine_round_file_admitted registers = true ->
    machine_program_public_wf program parameters departures
      ([],MachineBoundary (machine_round_initial model registers (machine_program_entry program))).
  Proof.
    intros Hfile. split; [apply machine_program_initial_state_wf; exact Hfile|exact I].
  Qed.

  Theorem machine_program_public_initial_rank registers :
    machine_program_public_rank program
      ([],MachineBoundary (machine_round_initial model registers (machine_program_entry program))) =
    10 * length (machine_program_code program) + 1.
  Proof.
    change (2 * machine_program_rank program
      (machine_round_initial model registers (machine_program_entry program)) + 1 =
      10 * length (machine_program_code program) + 1).
    unfold model. rewrite machine_program_initial_rank; lia.
  Qed.
End PublicTermination.

Print Assumptions machine_program_public_preserves.
Print Assumptions machine_program_public_executable.
Print Assumptions machine_program_public_covers_success.
Print Assumptions machine_program_public_prefix_covers_success.
Print Assumptions machine_program_public_pending_progress.
Print Assumptions machine_program_public_no_infinite_run.
Print Assumptions machine_program_public_maximal_terminates.
Print Assumptions machine_program_public_completion_exists.
