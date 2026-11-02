(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Dense numeric programs under bounded LOCAL memory service. The legacy
   core's service record is fixed inert padding; real time is the separate
   rational clock. No LR service guarantee or recurrence is a premise.

   Completed rounds admit every actual completion within the local bound.
   Progress in an external pending-event model additionally uses that model's
   pending-service contract; a bound on completed departures alone is not
   claimed to exclude an infinite wait. *)
From Stdlib Require Import List Bool Arith ZArith QArith Qminmax Lia Lqa.
From WcetProof Require Import RegisterIdentity LRService LRSemantics MachineRoundCore
  MachineRoundPreservation MachineStructuralInvariant MachineNumericInvariant
  MachineRoundExactCache MachineRoundOrdering MachineRoundOwnership MachineRoundOwnershipTransitions
  MachineRoundReservations MachineOperandInvariant
  MachineProgram MachineProgramProgress MachineRankedRuns
  LocalRoundTiming CollectingTimedRound.
Import ListNotations.
Local Open Scope Q_scope.

Record local_machine_parameters := LocalMachineParameters {
  local_machine_capacity : nat;
  local_machine_delay : Q
}.
Definition local_machine_parameters_admitted parameters :=
  Qle_bool 0 (local_machine_delay parameters).
Definition local_machine_bridge_parameters parameters :=
  MachineRoundModel (fun _ => None) (local_machine_capacity parameters) 0 1 1.
Definition local_machine_model program parameters :=
  machine_program_model program (local_machine_bridge_parameters parameters).
Definition local_machine_state := machine_local_timed_state.
Definition local_machine_terminal program (state : local_machine_state) :=
  machine_program_terminal program (fst state).
Definition local_machine_rank program (state : local_machine_state) :=
  machine_program_rank program (fst state).
Definition local_machine_state_wf program parameters (state : local_machine_state) :=
  machine_numeric_wf (local_machine_model program parameters) (fst state) /\
  machine_program_cursor program (fst state) /\
  round_core_service (fst state) = lr_service_initial 0.
Definition local_machine_step program parameters (before : local_machine_state) label after :=
  local_machine_terminal program before = false /\
  machine_local_timed_step (local_machine_model program parameters) (local_machine_delay parameters)
    before label after.
Definition local_machine_path program parameters := machine_ranked_path (local_machine_step program parameters).
Definition local_machine_maximal program parameters := machine_ranked_maximal (local_machine_step program parameters).
Definition local_machine_initial program parameters registers clock : local_machine_state :=
  (machine_round_initial (local_machine_model program parameters) registers (machine_program_entry program),clock).
Definition local_machine_initial_cache program (parameters : local_machine_parameters) registers cache clock : local_machine_state :=
  (MachineRoundCore registers (machine_program_entry program)
    (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady) (RoundReusable RoundReady))
    0%nat 0%nat cache (lr_service_initial 0),clock).

Theorem local_machine_model_admitted program parameters :
  machine_round_model_admitted (local_machine_model program parameters) = true.
Proof. reflexivity. Qed.
Theorem local_machine_parameters_admitted_spec parameters :
  local_machine_parameters_admitted parameters = true <-> 0 <= local_machine_delay parameters.
Proof. apply Qle_bool_iff. Qed.
Theorem local_machine_initial_wf program parameters registers clock :
  machine_round_file_admitted registers = true ->
  local_machine_state_wf program parameters (local_machine_initial program parameters registers clock).
Proof.
  intro Hregisters; split; [apply machine_initial_numeric_wf; exact Hregisters|].
  split; [apply machine_program_initial_cursor|reflexivity].
Qed.
Theorem local_machine_initial_rank program parameters registers clock :
  local_machine_rank program (local_machine_initial program parameters registers clock) =
    (5 * length (machine_program_code program))%nat.
Proof. apply machine_program_initial_rank. Qed.

Theorem local_machine_initial_cache_wf program parameters registers cache clock :
  machine_round_file_admitted registers = true ->
  machine_round_exact_cache_wf (local_machine_model program parameters) cache ->
  local_machine_state_wf program parameters
    (local_machine_initial_cache program parameters registers cache clock).
Proof.
  intros Hregisters Hcache. split.
  - constructor.
    + constructor.
      * constructor.
        -- change (machine_round_core_admitted (local_machine_model program parameters)
             (machine_round_initial (local_machine_model program parameters) registers (machine_program_entry program)) = true).
           now apply machine_round_initial_admitted.
        -- change (machine_round_ordered
             (machine_round_initial (local_machine_model program parameters) registers (machine_program_entry program))).
           apply machine_round_initial_ordered.
        -- split; [exact Hcache|repeat constructor].
      * change (machine_round_owned
          (machine_round_initial (local_machine_model program parameters) registers (machine_program_entry program))).
        apply machine_round_initial_owned.
    + change (machine_round_reservations_separated (local_machine_model program parameters)
        (machine_round_initial (local_machine_model program parameters) registers (machine_program_entry program))).
      apply machine_round_initial_reservations_separated.
    + change (machine_round_operands_current (local_machine_model program parameters)
        (machine_round_initial (local_machine_model program parameters) registers (machine_program_entry program))).
      apply machine_round_initial_operands_current.
  - split.
    + change (machine_program_cursor program
        (machine_round_initial (local_machine_model program parameters) registers (machine_program_entry program))).
      apply machine_program_initial_cursor.
    + reflexivity.
Qed.

Theorem local_machine_initial_cache_rank program parameters registers cache clock :
  local_machine_rank program (local_machine_initial_cache program parameters registers cache clock) =
    (5 * length (machine_program_code program))%nat.
Proof. exact (machine_program_initial_rank program (local_machine_bridge_parameters parameters) registers). Qed.

Lemma local_machine_core_admitted program parameters state :
  local_machine_state_wf program parameters state ->
  machine_round_core_admitted (local_machine_model program parameters) (fst state) = true.
Proof.
  intros [Hnumeric _]. exact (machine_structural_admitted _ _
    (machine_owned_structure _ _ (machine_numeric_structure _ _ Hnumeric))).
Qed.
Lemma local_machine_preparation_checked program parameters state prepared :
  local_machine_state_wf program parameters state ->
  machine_round_prepare_valid (local_machine_model program parameters) (fst state) = RoundCoreSuccess prepared ->
  machine_prepare_round (local_machine_model program parameters) (fst state) = RoundCoreSuccess prepared.
Proof.
  intros Hwf Hprepare. unfold machine_prepare_round.
  now rewrite local_machine_model_admitted, (local_machine_core_admitted _ _ _ Hwf).
Qed.
Lemma local_machine_preparation_structural program parameters core prepared :
  machine_prepare_round (local_machine_model program parameters) core = RoundCoreSuccess prepared ->
  machine_round_prepare_valid (local_machine_model program parameters) core = RoundCoreSuccess prepared.
Proof.
  unfold machine_prepare_round. rewrite local_machine_model_admitted.
  destruct (machine_round_core_admitted (local_machine_model program parameters) core); auto; discriminate.
Qed.

Theorem local_machine_step_preserves program parameters before label after :
  machine_program_admitted program = true ->
  local_machine_state_wf program parameters before -> local_machine_step program parameters before label after ->
  local_machine_state_wf program parameters after.
Proof.
  intros Hprogram Hwf [_ Hstep].
  inversion Hstep as [core clock prepared afterClock Hprepare Htime]; subst.
  pose proof (local_machine_preparation_checked _ _ _ _ Hwf Hprepare) as Hchecked.
  destruct Hwf as [Hnumeric [Hcursor Hservice]]; split; simpl.
  - eapply machine_prepare_preserves_numeric_wf; eauto.
  - split.
    + eapply machine_program_cursor_preserved; eauto.
    + rewrite (machine_prepare_round_service _ _ _ Hchecked); exact Hservice.
Qed.

Theorem local_machine_step_decreases program parameters before label after :
  machine_program_admitted program = true ->
  local_machine_state_wf program parameters before -> local_machine_step program parameters before label after ->
  (local_machine_rank program after < local_machine_rank program before)%nat.
Proof.
  intros Hprogram Hwf [Hnonterminal Hstep].
  inversion Hstep as [core clock prepared afterClock Hprepare Htime]; subst.
  pose proof (local_machine_preparation_checked _ _ _ _ Hwf Hprepare) as Hchecked.
  destruct Hwf as [_ [Hcursor _]].
  eapply machine_program_rank_decreases; eauto.
Qed.

Theorem local_machine_terminal_stops program parameters state :
  local_machine_terminal program state = true -> local_machine_maximal program parameters state.
Proof. intros Hterminal label after [Hnonterminal _]; congruence. Qed.

Lemma local_machine_round_clock_exists delay clock label : 0 <= delay ->
  exists after, local_round_step delay clock label after.
Proof.
  intro Hdelay; destruct label.
  - exists (clock+1); constructor.
  - exists (clock+1); constructor.
  - exists (Qmax (clock+1) clock); constructor; lra.
Qed.

Theorem local_machine_progress program parameters state :
  machine_program_admitted program = true -> 0 <= local_machine_delay parameters ->
  local_machine_state_wf program parameters state ->
  local_machine_terminal program state = true \/
    exists label after, local_machine_step program parameters state label after.
Proof.
  destruct state as [core clock]; intros Hprogram Hdelay Hwf.
  destruct (local_machine_terminal program (core,clock)) eqn:Hterminal; [now left|].
  right.
  destruct (machine_program_prepare_total program (local_machine_bridge_parameters parameters) core
    Hprogram (local_machine_model_admitted _ _) (local_machine_core_admitted _ _ _ Hwf)
    (proj1 (proj2 Hwf))) as [prepared Hprepare].
  destruct (local_machine_round_clock_exists _ clock (machine_local_prepared_label prepared) Hdelay)
    as [afterClock Htime].
  exists (machine_local_prepared_label prepared),(machine_round_prepared_after prepared,afterClock).
  split; [exact Hterminal|]. constructor; [now apply local_machine_preparation_structural|exact Htime].
Qed.

(* When a preparation actually issues a pending miss, the independent service
   contract supplies a real departure witness and the corresponding step.
   Neither a preassigned finish nor a mere completed-response bound is used. *)
Theorem local_machine_pending_completion program parameters core clock prepared
    (pending : nat -> Q -> Prop) (departure : nat -> Q -> Q -> Prop) :
  local_machine_terminal program (core,clock) = false ->
  machine_round_prepare_valid (local_machine_model program parameters) core = RoundCoreSuccess prepared ->
  machine_local_prepared_label prepared = LocalCacheMiss ->
  local_pending_service pending departure (local_machine_delay parameters) ->
  pending (round_core_next_request core) clock ->
  exists finish, departure (round_core_next_request core) clock finish /\
    local_machine_step program parameters (core,clock) LocalCacheMiss
      (machine_round_prepared_after prepared,Qmax (clock+1) finish).
Proof.
  intros Hterminal Hprepare Hlabel Hservice Hpending.
  destruct (local_pending_service_completed_round (round_core_next_request core) clock Hservice Hpending)
    as [finish [Hdeparture Htime]].
  exists finish; split; [exact Hdeparture|]. split; [exact Hterminal|].
  rewrite <- Hlabel. constructor; [exact Hprepare|now rewrite Hlabel].
Qed.

Section Termination.
  Variable program : machine_program.
  Variable parameters : local_machine_parameters.
  Hypothesis Hprogram : machine_program_admitted program = true.
  Hypothesis Hdelay : 0 <= local_machine_delay parameters.

  Theorem local_machine_path_preserves before labels after :
    local_machine_state_wf program parameters before -> local_machine_path program parameters before labels after ->
    local_machine_state_wf program parameters after.
  Proof.
    eapply machine_ranked_path_valid. intros; eapply local_machine_step_preserves; eauto.
  Qed.
  Theorem local_machine_path_rank_bound before labels after :
    local_machine_state_wf program parameters before -> local_machine_path program parameters before labels after ->
    (length labels + local_machine_rank program after <= local_machine_rank program before)%nat.
  Proof.
    eapply machine_ranked_path_bound.
    - intros; eapply local_machine_step_preserves; eauto.
    - intros; eapply local_machine_step_decreases; eauto.
  Qed.
  Theorem local_machine_no_infinite_run states labels :
    local_machine_state_wf program parameters (states 0%nat) ->
    ~ (forall index, local_machine_step program parameters (states index) (labels index) (states (S index))).
  Proof.
    eapply machine_ranked_no_infinite_run.
    - intros; eapply local_machine_step_preserves; eauto.
    - intros; eapply local_machine_step_decreases; eauto.
  Qed.
  Theorem local_machine_maximal_is_terminal before labels after :
    local_machine_state_wf program parameters before -> local_machine_path program parameters before labels after ->
    local_machine_maximal program parameters after -> local_machine_terminal program after = true.
  Proof.
    eapply (machine_ranked_maximal_is_terminal (local_machine_step program parameters)
      (local_machine_state_wf program parameters) (fun state => local_machine_terminal program state = true)).
    - intros; eapply local_machine_step_preserves; eauto.
    - intros; eapply local_machine_progress; eauto.
  Qed.
  Theorem local_machine_terminal_path_exists before :
    local_machine_state_wf program parameters before -> exists labels after,
      local_machine_path program parameters before labels after /\ local_machine_terminal program after = true /\
      (length labels <= local_machine_rank program before)%nat.
  Proof.
    eapply (machine_ranked_terminal_path_exists (local_machine_step program parameters)
      (local_machine_state_wf program parameters) (fun state => local_machine_terminal program state = true)
      (local_machine_rank program)).
    - intros; eapply local_machine_step_preserves; eauto.
    - intros; eapply local_machine_step_decreases; eauto.
    - intros; eapply local_machine_progress; eauto.
  Qed.
End Termination.

Theorem local_machine_path_timing program parameters before labels after :
  local_machine_path program parameters before labels after ->
  machine_local_timed_trace (local_machine_model program parameters) (local_machine_delay parameters)
    before labels after.
Proof.
  intro Hpath; induction Hpath; [constructor|]. constructor 2 with middle; [exact (proj2 H)|exact IHHpath].
Qed.
Theorem local_machine_path_charge program parameters before labels after :
  local_machine_path program parameters before labels after ->
  snd after - snd before <= local_round_charge_sum (local_machine_delay parameters) labels.
Proof.
  intro Hpath; eapply machine_local_timed_trace_charge.
  exact (local_machine_path_timing _ _ _ _ _ Hpath).
Qed.

Print Assumptions local_machine_step_preserves.
Print Assumptions local_machine_no_infinite_run.
Print Assumptions local_machine_maximal_is_terminal.
Print Assumptions local_machine_pending_completion.
