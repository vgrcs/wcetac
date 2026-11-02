(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Numeric collecting states share the reference machine's immutable identity
   and scheduling rules. Interval operands/results and must-cache snapshots
   represent arbitrary concrete values. No reachability premise, service
   implementation, clock, producer state or supplied successor is used here. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineRetirement MachineRoundCore.
Import ListNotations.
Local Open Scope Z_scope.

Record collecting_task := CollectingTask {
  collecting_task_occurrence : instruction_occurrence;
  collecting_task_sequential_pc : Z;
  collecting_task_phase : machine_round_phase;
  collecting_task_operands : register_file signed_interval;
  collecting_task_results : machine_results signed_interval;
  collecting_task_cache : machine_round_cache
}.
Inductive collecting_slot :=
| CollectingReusable (reuse : machine_round_reuse)
| CollectingActive (task : collecting_task).
Record collecting_slots := CollectingSlots {
  collecting_slot0 : collecting_slot;
  collecting_slot1 : collecting_slot;
  collecting_slot2 : collecting_slot
}.
Record collecting_core := CollectingCore {
  collecting_registers : register_file signed_interval;
  collecting_fetch_pc : Z;
  collecting_core_slots : collecting_slots;
  collecting_next_issue : nat;
  collecting_next_request : nat;
  collecting_cache : machine_round_cache
}.

Record collecting_task_gamma (a : collecting_task) (c : machine_round_task) : Prop := {
  collecting_task_occurrence_same : collecting_task_occurrence a = round_core_task_occurrence c;
  collecting_task_pc_same : collecting_task_sequential_pc a = round_core_task_sequential_pc c;
  collecting_task_phase_same : collecting_task_phase a = round_core_task_phase c;
  collecting_task_operands_contain : machine_registers_gamma
    (collecting_task_operands a) (round_core_task_operands c);
  collecting_task_results_contain : machine_results_gamma
    (collecting_task_results a) (round_core_task_results c);
  collecting_task_cache_contains : cache_contains
    (collecting_task_cache a) (round_core_task_cache c)
}.
Inductive collecting_slot_gamma : collecting_slot -> machine_round_slot -> Prop :=
| CollectingReusableContains reuse : collecting_slot_gamma (CollectingReusable reuse) (RoundReusable reuse)
| CollectingActiveContains a c : collecting_task_gamma a c ->
    collecting_slot_gamma (CollectingActive a) (RoundActive c).
Record collecting_slots_gamma (a : collecting_slots) (c : machine_round_slots) : Prop := {
  collecting_slot0_contains : collecting_slot_gamma (collecting_slot0 a) (round_core_slot0 c);
  collecting_slot1_contains : collecting_slot_gamma (collecting_slot1 a) (round_core_slot1 c);
  collecting_slot2_contains : collecting_slot_gamma (collecting_slot2 a) (round_core_slot2 c)
}.
Record collecting_core_gamma (a : collecting_core) (c : machine_round_core) : Prop := {
  collecting_registers_contain : machine_registers_gamma (collecting_registers a) (round_core_registers c);
  collecting_fetch_pc_same : collecting_fetch_pc a = round_core_fetch_pc c;
  collecting_core_slots_contain : collecting_slots_gamma (collecting_core_slots a) (round_core_slots c);
  collecting_next_issue_same : collecting_next_issue a = round_core_next_issue c;
  collecting_next_request_same : collecting_next_request a = round_core_next_request c;
  collecting_core_cache_contains : cache_contains (collecting_cache a) (round_core_cache c)
}.

Definition collecting_slot_list slots :=
  [collecting_slot0 slots; collecting_slot1 slots; collecting_slot2 slots].
(* Erase values only for queries whose answer depends exclusively on identity,
   phase and reusable priority. This reuses the existing arbitration code. *)
Definition collecting_slot_shape slot := match slot with
| CollectingReusable reuse => RoundReusable reuse
| CollectingActive task => RoundActive (MachineRoundTask
    (collecting_task_occurrence task) (collecting_task_sequential_pc task)
    (collecting_task_phase task) (fun _ => 0) [] (fun _ => None)) end.
Definition collecting_slots_shape slots := MachineRoundSlots
  (collecting_slot_shape (collecting_slot0 slots))
  (collecting_slot_shape (collecting_slot1 slots))
  (collecting_slot_shape (collecting_slot2 slots)).
Definition collecting_reuse_index slots := machine_round_reuse_index (collecting_slots_shape slots).
Definition collecting_decode_index slots := machine_round_decode_index (collecting_slots_shape slots).
Definition collecting_reservations model core :=
  flat_map (machine_round_slot_reservations model)
    (machine_round_slot_list (collecting_slots_shape (collecting_core_slots core))).
Definition collecting_dependencies_clear model core instruction :=
  forallb (fun key => negb (existsb (Nat.eqb key) (collecting_reservations model core)))
    (machine_dependency_keys instruction).
Definition collecting_capture core occurrence :=
  match occurrence_pc (Some occurrence) with
  | PcOperand pc => register_write (collecting_registers core) R15 (machine_singleton pc)
  | PcUnknown _ => collecting_registers core end.

Lemma collecting_slot_list_contains a c : collecting_slots_gamma a c ->
  Forall2 collecting_slot_gamma (collecting_slot_list a) (machine_round_slot_list c).
Proof. intros [H0 H1 H2]; repeat constructor; assumption. Qed.
Lemma collecting_shape_is_phase a c phase : collecting_slot_gamma a c ->
  machine_round_is_phase phase (collecting_slot_shape a) = machine_round_is_phase phase c.
Proof. intros H; destruct H; [reflexivity|]. destruct H; cbn; now rewrite collecting_task_phase_same0. Qed.
Lemma collecting_shape_old_done a c : collecting_slot_gamma a c ->
  machine_round_is_old_done (collecting_slot_shape a) = machine_round_is_old_done c.
Proof. intros H; destruct H; reflexivity. Qed.
Lemma collecting_shape_ready a c : collecting_slot_gamma a c ->
  (match collecting_slot_shape a with RoundReusable RoundReady => true | _ => false end) =
  (match c with RoundReusable RoundReady => true | _ => false end).
Proof. intros H; destruct H; reflexivity. Qed.
Lemma collecting_find_slot_contains predicate a c index :
  Forall2 collecting_slot_gamma a c ->
  (forall x y, collecting_slot_gamma x y -> predicate (collecting_slot_shape x) = predicate y) ->
  machine_round_find_slot predicate (map collecting_slot_shape a) index =
    machine_round_find_slot predicate c index.
Proof.
  intros H; revert index; induction H; intros index Hpredicate; simpl; auto.
  rewrite (Hpredicate _ _ H); destruct (predicate y); auto.
Qed.
Lemma collecting_slots_shape_list slots :
  machine_round_slot_list (collecting_slots_shape slots) =
    map collecting_slot_shape (collecting_slot_list slots).
Proof. reflexivity. Qed.
Theorem collecting_reuse_index_contains a c : collecting_slots_gamma a c ->
  collecting_reuse_index a = machine_round_reuse_index c.
Proof.
  intro H; unfold collecting_reuse_index, machine_round_reuse_index.
  rewrite collecting_slots_shape_list.
  rewrite (collecting_find_slot_contains _ _ _ _ (collecting_slot_list_contains _ _ H)
    collecting_shape_old_done).
  destruct (machine_round_find_slot machine_round_is_old_done (machine_round_slot_list c) 0);
    [reflexivity|]. apply collecting_find_slot_contains;
    auto using collecting_slot_list_contains, collecting_shape_ready.
Qed.
Lemma collecting_oldest_di_contains a c index : Forall2 collecting_slot_gamma a c ->
  machine_round_oldest_di (map collecting_slot_shape a) index = machine_round_oldest_di c index.
Proof.
  intro H; revert index; induction H; intro index; [reflexivity|].
  destruct H; cbn; rewrite IHForall2; [reflexivity|].
  destruct H; cbn; now rewrite collecting_task_phase_same0, collecting_task_occurrence_same0.
Qed.
Theorem collecting_decode_index_contains a c : collecting_slots_gamma a c ->
  collecting_decode_index a = machine_round_decode_index c.
Proof.
  intro H; unfold collecting_decode_index, machine_round_decode_index.
  rewrite collecting_slots_shape_list.
  now rewrite (collecting_oldest_di_contains _ _ _ (collecting_slot_list_contains _ _ H)).
Qed.
Lemma collecting_slot_reservations_contains model a c : collecting_slot_gamma a c ->
  machine_round_slot_reservations model (collecting_slot_shape a) = machine_round_slot_reservations model c.
Proof.
  intro H; destruct H; [reflexivity|]. destruct H; cbn.
  now rewrite collecting_task_phase_same0, collecting_task_occurrence_same0.
Qed.
Theorem collecting_reservations_contains model a c : collecting_core_gamma a c ->
  collecting_reservations model a = machine_round_reservations model c.
Proof.
  intros H; destruct (collecting_core_slots_contain _ _ H) as [H0 H1 H2].
  unfold collecting_reservations, machine_round_reservations; cbn.
  now rewrite (collecting_slot_reservations_contains _ _ _ H0),
    (collecting_slot_reservations_contains _ _ _ H1),
    (collecting_slot_reservations_contains _ _ _ H2).
Qed.
Theorem collecting_dependencies_clear_contains model a c instruction : collecting_core_gamma a c ->
  collecting_dependencies_clear model a instruction = machine_round_dependencies_clear model c instruction.
Proof.
  intro H; unfold collecting_dependencies_clear, machine_round_dependencies_clear.
  now rewrite (collecting_reservations_contains _ _ _ H).
Qed.
Theorem collecting_capture_contains a c occurrence : collecting_core_gamma a c ->
  machine_registers_gamma (collecting_capture a occurrence) (machine_round_capture c occurrence).
Proof.
  intro H; unfold collecting_capture, machine_round_capture.
  destruct (occurrence_pc (Some occurrence)); [|exact (collecting_registers_contain _ _ H)].
  apply machine_register_write_contains; auto using collecting_registers_contain, machine_singleton_contains.
Qed.

Definition collecting_task_phase_set task phase :=
  CollectingTask (collecting_task_occurrence task) (collecting_task_sequential_pc task)
    phase (collecting_task_operands task) (collecting_task_results task) (collecting_task_cache task).
Definition collecting_task_decoded core task :=
  CollectingTask (collecting_task_occurrence task) (collecting_task_sequential_pc task)
    RoundEX (collecting_capture core (collecting_task_occurrence task)) [] (collecting_task_cache task).
Definition collecting_task_executed task results :=
  CollectingTask (collecting_task_occurrence task) (collecting_task_sequential_pc task)
    RoundMEM (collecting_task_operands task) results (collecting_task_cache task).
Record collecting_retirement := CollectingRetirement {
  collecting_retired_registers : register_file signed_interval;
  collecting_retired_event : machine_round_observation
}.
Record collecting_slot_output := CollectingSlotOutput {
  collecting_output_slot : collecting_slot;
  collecting_output_retirement : option collecting_retirement
}.
Inductive collecting_event_gamma : machine_round_observation -> machine_round_observation -> Prop :=
| CollectingFetchEventContains occurrence hit : collecting_event_gamma
    (RoundFetchObservation occurrence hit) (RoundFetchObservation occurrence hit)
| CollectingRetireEventContains occurrence pc abstract concrete : cache_contains abstract concrete ->
    collecting_event_gamma (RoundRetireObservation occurrence pc abstract)
      (RoundRetireObservation occurrence pc concrete).
Record collecting_retirement_gamma (a : collecting_retirement) (c : machine_round_retirement) : Prop := {
  collecting_retired_registers_contain : machine_registers_gamma
    (collecting_retired_registers a) (machine_round_retired_registers c);
  collecting_retired_event_contains : collecting_event_gamma
    (collecting_retired_event a) (machine_round_retired_event c)
}.
Inductive collecting_optional_retirement_gamma : option collecting_retirement -> option machine_round_retirement -> Prop :=
| CollectingNoRetirementContains : collecting_optional_retirement_gamma None None
| CollectingSomeRetirementContains a c : collecting_retirement_gamma a c ->
    collecting_optional_retirement_gamma (Some a) (Some c).
Record collecting_output_gamma (a : collecting_slot_output) (c : machine_round_slot_output) : Prop := {
  collecting_output_slot_contains : collecting_slot_gamma (collecting_output_slot a) (machine_round_output_slot c);
  collecting_output_retirement_contains : collecting_optional_retirement_gamma
    (collecting_output_retirement a) (machine_round_output_retirement c)
}.

Definition collecting_advance_slot model core chosen index slot := match slot with
| CollectingReusable _ => RoundCoreSuccess (CollectingSlotOutput slot None)
| CollectingActive task => match machine_round_instruction model (collecting_task_occurrence task) with
  | None => RoundCoreUnknown RoundUnsupportedInstruction
  | Some instruction => match collecting_task_phase task with
    | RoundMissFI => RoundCoreSuccess (CollectingSlotOutput
        (CollectingActive (collecting_task_phase_set task RoundDI)) None)
    | RoundDI => RoundCoreSuccess (CollectingSlotOutput
        (if machine_round_chosen chosen index && collecting_dependencies_clear model core instruction
         then CollectingActive (collecting_task_decoded core task) else slot) None)
    | RoundEX => match machine_eval_abstract (Some (collecting_task_occurrence task))
        (collecting_task_operands task) instruction with
        | None => RoundCoreUnknown RoundInvalidResults
        | Some results => RoundCoreSuccess (CollectingSlotOutput
            (CollectingActive (collecting_task_executed task results)) None) end
    | RoundMEM =>
        let committed := retirement_finish_abstract
          (machine_commit (collecting_registers core) (collecting_task_results task))
          (collecting_task_sequential_pc task) in
        RoundCoreSuccess (CollectingSlotOutput (CollectingReusable RoundOldDone)
          (Some (CollectingRetirement (retirement_registers committed)
            (RoundRetireObservation (collecting_task_occurrence task)
              (retirement_next_pc committed) (collecting_task_cache task)))))
    end end end.

Lemma collecting_phase_set_contains a c phase : collecting_task_gamma a c ->
  collecting_task_gamma (collecting_task_phase_set a phase) (machine_round_task_phase_set c phase).
Proof. intros H; destruct H; constructor; simpl; auto. Qed.
Lemma collecting_decoded_contains ac cc a c : collecting_core_gamma ac cc -> collecting_task_gamma a c ->
  collecting_task_gamma (collecting_task_decoded ac a) (machine_round_task_decoded cc c).
Proof.
  intros Hcore Htask; destruct Htask; constructor; simpl; auto; [|constructor].
  rewrite collecting_task_occurrence_same0; now apply collecting_capture_contains.
Qed.
Lemma collecting_executed_contains a c ar cr : collecting_task_gamma a c -> machine_results_gamma ar cr ->
  collecting_task_gamma (collecting_task_executed a ar) (machine_round_task_executed c cr).
Proof. intros Htask Hresults; destruct Htask; constructor; simpl; auto. Qed.

Theorem collecting_advance_slot_contains model ac cc chosen index a c result :
  collecting_core_gamma ac cc -> collecting_slot_gamma a c ->
  collecting_advance_slot model ac chosen index a = RoundCoreSuccess result ->
  exists actual, machine_round_advance_slot model cc chosen index c = RoundCoreSuccess actual /\
    collecting_output_gamma result actual.
Proof.
  intros Hcore Hslot; destruct Hslot as [reuse|a c Htask].
  - cbn [collecting_advance_slot machine_round_advance_slot]. intros H; inversion H; subst.
    eexists; split; [reflexivity|]. constructor; constructor.
  - unfold collecting_advance_slot, machine_round_advance_slot.
    pose proof (collecting_task_occurrence_same _ _ Htask) as Hocc.
    pose proof (collecting_task_phase_same _ _ Htask) as Hphase.
    rewrite <- Hocc, <- Hphase.
    destruct (machine_round_instruction model (collecting_task_occurrence a)) as [instruction|]; [|discriminate].
    destruct (collecting_task_phase a).
    + intros H; inversion H; subst. eexists; split; [reflexivity|].
      constructor; [constructor; now apply collecting_phase_set_contains|constructor].
    + rewrite <- (collecting_dependencies_clear_contains _ _ _ instruction Hcore).
      destruct (machine_round_chosen chosen index && collecting_dependencies_clear model ac instruction).
      * intros H; inversion H; subst. eexists; split; [reflexivity|].
        constructor; [constructor; now apply collecting_decoded_contains|constructor].
      * intros H; inversion H; subst. eexists; split; [reflexivity|].
        constructor; [constructor; exact Htask|constructor].
    + destruct (machine_eval_abstract (Some (collecting_task_occurrence a))
        (collecting_task_operands a) instruction) as [results|] eqn:Heval; [|discriminate].
      intros H; inversion H; subst result.
      destruct (@machine_numeric_evaluation_contains _ _ _ _ _
        (collecting_task_operands_contain _ _ Htask) Heval) as [actual [Hactual Hresults]].
      rewrite Hactual. eexists; split; [reflexivity|].
      constructor; [constructor; now apply collecting_executed_contains|constructor].
    + intros H; inversion H; subst. eexists; split; [reflexivity|].
      constructor; [constructor|]. constructor; constructor.
      * cbn [collecting_retired_registers machine_round_retired_registers retirement_finish_abstract
          retirement_finish_concrete retirement_registers].
        rewrite (collecting_task_pc_same _ _ Htask).
        apply machine_register_write_contains; [|apply machine_singleton_contains].
        apply machine_commit_contains; [exact (collecting_registers_contain _ _ Hcore)|
          exact (collecting_task_results_contain _ _ Htask)].
      * cbn [collecting_retired_event machine_round_retired_event retirement_finish_abstract
          retirement_finish_concrete retirement_next_pc].
        rewrite Hocc, (collecting_task_pc_same _ _ Htask).
        constructor; exact (collecting_task_cache_contains _ _ Htask).
Qed.

(* Initial cache knowledge is independent of initial exact cache contents.
   In particular, no must facts can represent a warm cache. The supplied
   service state is immaterial to this structural interpretation. *)
Definition collecting_initial registers entry cache :=
  CollectingCore registers entry
    (CollectingSlots (CollectingReusable RoundReady) (CollectingReusable RoundReady)
      (CollectingReusable RoundReady)) 0%nat 0%nat cache.

Theorem collecting_initial_contains ar cr entry ac cc service :
  machine_registers_gamma ar cr -> cache_contains ac cc ->
  collecting_core_gamma (collecting_initial ar entry ac)
    (MachineRoundCore cr entry
      (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady)
        (RoundReusable RoundReady)) 0%nat 0%nat cc service).
Proof.
  intros Hregisters Hcache; constructor; simpl; auto.
  constructor; constructor.
Qed.

Corollary collecting_initial_cold_contains model ar cr entry :
  machine_registers_gamma ar cr ->
  collecting_core_gamma (collecting_initial ar entry (fun _ => None))
    (machine_round_initial model cr entry).
Proof.
  intro Hregisters; apply collecting_initial_contains; auto using cache_empty_contains.
Qed.

Corollary collecting_initial_unknown_cache_contains ar cr entry cc service :
  machine_registers_gamma ar cr ->
  collecting_core_gamma (collecting_initial ar entry (fun _ => None))
    (MachineRoundCore cr entry
      (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady)
        (RoundReusable RoundReady)) 0%nat 0%nat cc service).
Proof.
  intro Hregisters; apply collecting_initial_contains; auto using cache_empty_contains.
Qed.

Print Assumptions collecting_initial_contains.
Print Assumptions collecting_advance_slot_contains.
