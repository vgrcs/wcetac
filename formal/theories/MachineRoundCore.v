(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   One executable ordinary-round core, with exactly three authoritative slots.
   This integration fragment admits the existing numeric instruction operations
   only when they do not write PC. It does not change frontend ISA admission.
   Conditional operations, control transfer, tagged values, data memory and
   source loading/CFG correspondence are outside this fragment.

   All arbitration reads the incoming core. Instructions and canonical resource
   dependencies come from its immutable model image. Decode captures current
   committed operands; EX saves computed explicit writes; MEM applies them to
   the current committed file and installs the fetched sequential PC. A fresh
   access is computed once; its following miss-FI progression does not access
   the cache again. Ready and already retired Done slots retain distinct reuse
   priority. A newly retired task cannot issue again within that same round.

   Preparation records a request without a finish and does not publish an LR
   clock or block update. The blocking-phase adapter owns that publication.
   No proof history, supplied successor/mask, or precomputed schedule is stored
   in the runtime core. No whole-machine preservation theorem is claimed here. *)
From Stdlib Require Import List Bool Arith ZArith QArith Qminmax Lia Lqa.
From WcetProof Require Import RegisterIdentity Word32 CacheLRU MachineInstructions
  MachineOwnership MachineRetirement LRService LRSemantics LRPendingEvents.
Import ListNotations.
Local Open Scope Z_scope.

Definition machine_round_cache := @age_cache Z Z.

Record machine_round_model := MachineRoundModel {
  round_core_model_image : retirement_image;
  round_core_model_capacity : nat;
  round_core_model_theta : Q;
  round_core_model_rho : Q;
  round_core_model_request_size : Q
}.

Inductive machine_round_phase := RoundMissFI | RoundDI | RoundEX | RoundMEM.
Inductive machine_round_reuse := RoundReady | RoundOldDone.
Record machine_round_task := MachineRoundTask {
  round_core_task_occurrence : instruction_occurrence;
  round_core_task_sequential_pc : Z;
  round_core_task_phase : machine_round_phase;
  round_core_task_operands : register_file Z;
  round_core_task_results : machine_results Z;
  round_core_task_cache : machine_round_cache
}.
Inductive machine_round_slot :=
| RoundReusable (reuse : machine_round_reuse)
| RoundActive (task : machine_round_task).
Record machine_round_slots := MachineRoundSlots {
  round_core_slot0 : machine_round_slot;
  round_core_slot1 : machine_round_slot;
  round_core_slot2 : machine_round_slot
}.
Record machine_round_core := MachineRoundCore {
  round_core_registers : register_file Z;
  round_core_fetch_pc : Z;
  round_core_slots : machine_round_slots;
  round_core_next_issue : nat;
  round_core_next_request : nat;
  round_core_cache : machine_round_cache;
  round_core_service : lr_service_state
}.
Inductive machine_round_observation :=
| RoundFetchObservation (occurrence : instruction_occurrence) (hit : bool)
| RoundRetireObservation (occurrence : instruction_occurrence) (next_pc : Z)
    (saved_cache : machine_round_cache).
Record machine_round_prepared := MachineRoundPrepared {
  machine_round_prepared_before : machine_round_core;
  machine_round_prepared_after : machine_round_core;
  machine_round_prepared_request : option lr_pending_request;
  machine_round_prepared_events : list machine_round_observation
}.
Inductive machine_round_error :=
| RoundInvalidModel | RoundInvalidTask | RoundMissingInstruction
| RoundUnsupportedInstruction | RoundUnsupportedAddress
| RoundInvalidResults | RoundSimultaneousRetirement.
Inductive machine_round_result (A : Type) :=
| RoundCoreSuccess (value : A)
| RoundCoreUnknown (reason : machine_round_error).
Arguments RoundCoreSuccess {A}.
Arguments RoundCoreUnknown {A}.

Definition machine_round_set_service core service :=
  MachineRoundCore (round_core_registers core) (round_core_fetch_pc core)
    (round_core_slots core) (round_core_next_issue core) (round_core_next_request core)
    (round_core_cache core) service.
Definition machine_round_slot_list slots :=
  [round_core_slot0 slots; round_core_slot1 slots; round_core_slot2 slots].
Definition machine_round_phase_eqb first second := match first,second with
| RoundMissFI,RoundMissFI | RoundDI,RoundDI | RoundEX,RoundEX | RoundMEM,RoundMEM => true
| _,_ => false end.
Definition machine_round_file_admitted (file : register_file Z) :=
  forallb (fun key => (word_minimum <=? file key) && (file key <=? word_maximum)) (seq 0 16).
Definition machine_round_model_admitted model :=
  Qle_bool 0 (round_core_model_theta model) &&
  (if Qlt_le_dec 0 (round_core_model_rho model) then true else false) &&
  (if Qlt_le_dec 0 (round_core_model_request_size model) then true else false).

Definition machine_round_instruction model occurrence :=
  match retirement_lookup (round_core_model_image model) occurrence with
  | Some (RetirementNumeric instruction) =>
      if retirement_writes_pc (RetirementNumeric instruction) then None else Some instruction
  | _ => None end.
Definition machine_round_capture core occurrence :=
  match occurrence_pc (Some occurrence) with
  | PcOperand pc => register_write (round_core_registers core) R15 (word_wrap pc)
  | PcUnknown _ => round_core_registers core end.

Definition machine_round_register_eq_dec : forall first second : register_name,
  {first=second}+{first<>second}.
Proof. decide equality. Defined.
Definition machine_round_result_eq_dec : forall first second : register_name * Z,
  {first=second}+{first<>second}.
Proof. decide equality; auto using Z.eq_dec,machine_round_register_eq_dec. Defined.

Definition machine_round_task_admitted model core task :=
  (occurrence_number (round_core_task_occurrence task) <? round_core_next_issue core)%nat &&
  match occurrence_pc (Some (round_core_task_occurrence task)) with
  | PcUnknown _ => false
  | PcOperand sequential => Z.eqb sequential (round_core_task_sequential_pc task) &&
      match machine_round_instruction model (round_core_task_occurrence task) with
      | None => false
      | Some instruction => match round_core_task_phase task with
        | RoundMissFI | RoundDI => true
        | RoundEX => machine_round_file_admitted (round_core_task_operands task)
        | RoundMEM => machine_round_file_admitted (round_core_task_operands task) &&
            match machine_eval_concrete (Some (round_core_task_occurrence task))
              (round_core_task_operands task) instruction with
            | None => false
            | Some expected => if list_eq_dec machine_round_result_eq_dec
                (round_core_task_results task) expected then true else false end
        end end end.
Definition machine_round_slot_admitted model core slot := match slot with
| RoundReusable _ => true | RoundActive task => machine_round_task_admitted model core task end.
Definition machine_round_slot_id slot := match slot with
| RoundReusable _ => [] | RoundActive task => [occurrence_number (round_core_task_occurrence task)] end.
Definition machine_round_is_phase phase slot := match slot with
| RoundReusable _ => false | RoundActive task => machine_round_phase_eqb (round_core_task_phase task) phase end.
Definition machine_round_is_old_done slot := match slot with
| RoundReusable RoundOldDone => true | _ => false end.
Definition machine_round_core_admitted model core :=
  let slots := machine_round_slot_list (round_core_slots core) in
  machine_round_file_admitted (round_core_registers core) &&
  Qle_bool 0 (lr_service_clock (round_core_service core)) &&
  Qle_bool 0 (lr_busy_work (lr_service_block (round_core_service core))) &&
  forallb (machine_round_slot_admitted model core) slots &&
  frame_nodupb (flat_map machine_round_slot_id slots) &&
  (length (filter (machine_round_is_phase RoundMissFI) slots) <=? 1)%nat &&
  (length (filter (machine_round_is_phase RoundEX) slots) <=? 1)%nat &&
  (length (filter (machine_round_is_phase RoundMEM) slots) <=? 1)%nat &&
  (length (filter machine_round_is_old_done slots) <=? 1)%nat.

Fixpoint machine_round_find_slot (predicate : machine_round_slot -> bool)
    (slots : list machine_round_slot) (index : nat) : option nat := match slots with
| [] => None
| slot :: rest => if predicate slot then Some index else machine_round_find_slot predicate rest (S index)
end.
Definition machine_round_reuse_index slots :=
  match machine_round_find_slot machine_round_is_old_done (machine_round_slot_list slots) 0%nat with
  | Some index => Some index
  | None => machine_round_find_slot (fun slot => match slot with
      | RoundReusable RoundReady => true | _ => false end) (machine_round_slot_list slots) 0%nat end.
Fixpoint machine_round_oldest_di slots index : option (nat * nat) := match slots with
| [] => None
| slot :: rest =>
    let later := machine_round_oldest_di rest (S index) in
    match slot with
    | RoundActive task => match round_core_task_phase task with
      | RoundDI => let serial := occurrence_number (round_core_task_occurrence task) in
          match later with None => Some (index,serial)
          | Some (other,age) => if (serial <=? age)%nat then Some (index,serial) else later end
      | _ => later end
    | _ => later end end.
Definition machine_round_decode_index slots :=
  option_map fst (machine_round_oldest_di (machine_round_slot_list slots) 0%nat).
Definition machine_round_slot_reservations model slot := match slot with
| RoundReusable _ => []
| RoundActive task => match round_core_task_phase task with
  | RoundEX | RoundMEM => match machine_round_instruction model (round_core_task_occurrence task) with
      | Some instruction => machine_dependency_keys instruction | None => [] end
  | _ => [] end end.
Definition machine_round_reservations model core :=
  flat_map (machine_round_slot_reservations model) (machine_round_slot_list (round_core_slots core)).
Definition machine_round_dependencies_clear model core instruction :=
  forallb (fun key => negb (existsb (Nat.eqb key) (machine_round_reservations model core)))
    (machine_dependency_keys instruction).
Definition machine_round_chosen chosen index := match chosen with
| Some selected => Nat.eqb selected index | None => false end.

Definition machine_round_task_phase_set task phase :=
  MachineRoundTask (round_core_task_occurrence task) (round_core_task_sequential_pc task)
    phase (round_core_task_operands task) (round_core_task_results task) (round_core_task_cache task).
Definition machine_round_task_decoded core task :=
  MachineRoundTask (round_core_task_occurrence task) (round_core_task_sequential_pc task)
    RoundEX (machine_round_capture core (round_core_task_occurrence task)) [] (round_core_task_cache task).
Definition machine_round_task_executed task results :=
  MachineRoundTask (round_core_task_occurrence task) (round_core_task_sequential_pc task)
    RoundMEM (round_core_task_operands task) results (round_core_task_cache task).
Record machine_round_retirement := MachineRoundRetirement {
  machine_round_retired_registers : register_file Z;
  machine_round_retired_event : machine_round_observation
}.
Record machine_round_slot_output := MachineRoundSlotOutput {
  machine_round_output_slot : machine_round_slot;
  machine_round_output_retirement : option machine_round_retirement
}.

Definition machine_round_advance_slot model core chosen index slot := match slot with
| RoundReusable _ => RoundCoreSuccess (MachineRoundSlotOutput slot None)
| RoundActive task => match machine_round_instruction model (round_core_task_occurrence task) with
  | None => RoundCoreUnknown RoundUnsupportedInstruction
  | Some instruction => match round_core_task_phase task with
    | RoundMissFI => RoundCoreSuccess (MachineRoundSlotOutput
        (RoundActive (machine_round_task_phase_set task RoundDI)) None)
    | RoundDI => RoundCoreSuccess (MachineRoundSlotOutput
        (if machine_round_chosen chosen index && machine_round_dependencies_clear model core instruction
         then RoundActive (machine_round_task_decoded core task) else slot) None)
    | RoundEX => match machine_eval_concrete (Some (round_core_task_occurrence task))
        (round_core_task_operands task) instruction with
        | None => RoundCoreUnknown RoundInvalidResults
        | Some results => RoundCoreSuccess (MachineRoundSlotOutput
            (RoundActive (machine_round_task_executed task results)) None) end
    | RoundMEM =>
        let committed := retirement_finish_concrete
          (machine_commit (round_core_registers core) (round_core_task_results task))
          (round_core_task_sequential_pc task) in
        RoundCoreSuccess (MachineRoundSlotOutput (RoundReusable RoundOldDone)
          (Some (MachineRoundRetirement (retirement_registers committed)
            (RoundRetireObservation (round_core_task_occurrence task)
              (retirement_next_pc committed) (round_core_task_cache task)))))
    end end end.

Record machine_round_issue := MachineRoundIssue {
  machine_round_issue_slot : machine_round_slot;
  machine_round_issue_occurrence : option instruction_occurrence;
  machine_round_issue_hit : bool;
  machine_round_issue_cache : machine_round_cache;
  machine_round_issue_next_pc : Z
}.
Definition machine_round_prepare_issue model core :=
  let occurrence := InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core) in
  match occurrence_pc (Some occurrence) with
  | PcUnknown _ => RoundCoreUnknown RoundUnsupportedAddress
  | PcOperand sequential =>
      match round_core_model_image model (round_core_fetch_pc core) with
      | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
          (round_core_cache core) (round_core_fetch_pc core))
      | Some _ => match machine_round_instruction model occurrence with
        | None => RoundCoreUnknown RoundUnsupportedInstruction
        | Some instruction =>
            let hit := cache_hit (round_core_cache core) (round_core_fetch_pc core) in
            let post := cache_concrete_access Z.eq_dec (round_core_model_capacity model)
              (fun address : Z => address) (round_core_cache core) (round_core_fetch_pc core) in
            let task := MachineRoundTask occurrence sequential (if hit then RoundDI else RoundMissFI)
              (machine_round_capture core occurrence) [] post in
            RoundCoreSuccess (MachineRoundIssue (RoundActive task) (Some occurrence) hit post sequential)
        end end end.

Definition machine_round_retirements first second third :=
  (match machine_round_output_retirement first with Some r => [r] | None => [] end) ++
  (match machine_round_output_retirement second with Some r => [r] | None => [] end) ++
  (match machine_round_output_retirement third with Some r => [r] | None => [] end).

Definition machine_round_publish_preparation model core chosen issue first second third retirement :=
  let replace index output := if machine_round_chosen chosen index
    then machine_round_issue_slot issue else machine_round_output_slot output in
  let fresh := machine_round_issue_occurrence issue in
  let request := match fresh with
    | Some _ => if machine_round_issue_hit issue then None
      else Some (LRPendingRequest (round_core_next_request core) 0
        (lr_service_clock (round_core_service core)) (round_core_model_request_size model))
    | None => None end in
  let events := match fresh with
    | Some occurrence => [RoundFetchObservation occurrence (machine_round_issue_hit issue)]
    | None => [] end ++
    match retirement with Some r => [machine_round_retired_event r] | None => [] end in
  let after := MachineRoundCore
    (match retirement with Some r => machine_round_retired_registers r | None => round_core_registers core end)
    (machine_round_issue_next_pc issue)
    (MachineRoundSlots (replace 0%nat first) (replace 1%nat second) (replace 2%nat third))
    (match fresh with Some _ => S (round_core_next_issue core) | None => round_core_next_issue core end)
    (match request with Some _ => S (round_core_next_request core) | None => round_core_next_request core end)
    (machine_round_issue_cache issue) (round_core_service core) in
  MachineRoundPrepared core after request events.

Definition machine_round_prepare_valid model core :=
  let slots := round_core_slots core in
  let decode := machine_round_decode_index slots in
  let chosen := machine_round_reuse_index slots in
  let issueResult := match chosen with
    | Some _ => machine_round_prepare_issue model core
    | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
        (round_core_cache core) (round_core_fetch_pc core)) end in
  match issueResult with
  | RoundCoreUnknown reason => RoundCoreUnknown reason
  | RoundCoreSuccess issue =>
    match machine_round_advance_slot model core decode 0%nat (round_core_slot0 slots) with
    | RoundCoreUnknown reason => RoundCoreUnknown reason
    | RoundCoreSuccess first =>
      match machine_round_advance_slot model core decode 1%nat (round_core_slot1 slots) with
      | RoundCoreUnknown reason => RoundCoreUnknown reason
      | RoundCoreSuccess second =>
        match machine_round_advance_slot model core decode 2%nat (round_core_slot2 slots) with
        | RoundCoreUnknown reason => RoundCoreUnknown reason
        | RoundCoreSuccess third => match machine_round_retirements first second third with
          | [] => RoundCoreSuccess (machine_round_publish_preparation model core chosen issue first second third None)
          | [retired] => RoundCoreSuccess (machine_round_publish_preparation model core chosen issue first second third (Some retired))
          | _ => RoundCoreUnknown RoundSimultaneousRetirement end
        end end end end.

Definition machine_prepare_round model core :=
  if machine_round_model_admitted model then
    if machine_round_core_admitted model core then machine_round_prepare_valid model core
    else RoundCoreUnknown RoundInvalidTask
  else RoundCoreUnknown RoundInvalidModel.

Definition machine_round_initial model registers entry :=
  MachineRoundCore registers entry
    (MachineRoundSlots (RoundReusable RoundReady) (RoundReusable RoundReady) (RoundReusable RoundReady))
    0%nat 0%nat (fun _ => None) (lr_service_initial (round_core_model_theta model)).

Theorem machine_round_slots_three slots : length (machine_round_slot_list slots) = 3%nat.
Proof. reflexivity. Qed.
Theorem machine_round_model_admitted_spec model :
  machine_round_model_admitted model = true <->
  (0 <= round_core_model_theta model)%Q /\
  (0 < round_core_model_rho model)%Q /\ (0 < round_core_model_request_size model)%Q.
Proof.
  unfold machine_round_model_admitted. rewrite !andb_true_iff,Qle_bool_iff.
  destruct (Qlt_le_dec 0 (round_core_model_rho model));
    destruct (Qlt_le_dec 0 (round_core_model_request_size model)); simpl;
    intuition auto; try discriminate; lra.
Qed.
Theorem machine_round_initial_admitted model registers entry :
  machine_round_file_admitted registers = true ->
  machine_round_core_admitted model (machine_round_initial model registers entry) = true.
Proof.
  intros Hfile. unfold machine_round_core_admitted,machine_round_initial.
  cbn [round_core_registers round_core_service round_core_slots machine_round_slot_list
    round_core_slot0 round_core_slot1 round_core_slot2 machine_round_slot_admitted
    machine_round_slot_id machine_round_is_phase machine_round_is_old_done
    lr_service_initial lr_service_clock lr_service_block lr_busy_work
    forallb flat_map filter length frame_nodupb].
  rewrite Hfile; reflexivity.
Qed.
Theorem machine_round_set_service_preserves core service :
  round_core_service (machine_round_set_service core service) = service /\
  round_core_registers (machine_round_set_service core service) = round_core_registers core /\
  round_core_fetch_pc (machine_round_set_service core service) = round_core_fetch_pc core /\
  round_core_slots (machine_round_set_service core service) = round_core_slots core /\
  round_core_cache (machine_round_set_service core service) = round_core_cache core /\
  round_core_next_issue (machine_round_set_service core service) = round_core_next_issue core /\
  round_core_next_request (machine_round_set_service core service) = round_core_next_request core.
Proof. repeat split; reflexivity. Qed.

Theorem machine_round_instruction_from_image model occurrence instruction :
  machine_round_instruction model occurrence = Some instruction ->
  round_core_model_image model (occurrence_address occurrence) = Some (RetirementNumeric instruction) /\
  machine_numeric_admitted instruction = true /\
  retirement_writes_pc (RetirementNumeric instruction) = false.
Proof.
  unfold machine_round_instruction.
  destruct (retirement_lookup (round_core_model_image model) occurrence) as [[numeric|offset|offset]|]
    eqn:Hlookup; try discriminate.
  destruct (retirement_writes_pc (RetirementNumeric numeric)) eqn:Hwrites; [discriminate|].
  intros H; inversion H; subst numeric.
  destruct (@retirement_lookup_from_image _ _ _ Hlookup) as [Himage [Hadmitted _]].
  repeat split; assumption.
Qed.
Theorem machine_round_capture_pc core occurrence pc :
  occurrence_pc (Some occurrence) = PcOperand pc ->
  register_read (machine_round_capture core occurrence) R15 = word_wrap pc.
Proof. intros Hpc. unfold machine_round_capture. rewrite Hpc. apply register_write_same. Qed.
Theorem machine_round_task_admitted_pc model core task :
  machine_round_task_admitted model core task = true ->
  round_core_task_sequential_pc task = occurrence_address (round_core_task_occurrence task) + 4 /\
  (occurrence_number (round_core_task_occurrence task) < round_core_next_issue core)%nat.
Proof.
  unfold machine_round_task_admitted. rewrite andb_true_iff.
  intros [Hserial Htask]. apply Nat.ltb_lt in Hserial.
  destruct (occurrence_pc (Some (round_core_task_occurrence task))) as [pc|] eqn:Hpc; [|discriminate].
  apply andb_true_iff in Htask as [Hsequential _]. apply Z.eqb_eq in Hsequential.
  split; [rewrite <- Hsequential; exact (proj1 (occurrence_pc_rule _ _ Hpc))|assumption].
Qed.
Theorem machine_round_generated_reservations model task instruction :
  machine_round_instruction model (round_core_task_occurrence task) = Some instruction ->
  (round_core_task_phase task = RoundEX \/ round_core_task_phase task = RoundMEM) ->
  machine_round_slot_reservations model (RoundActive task) = machine_dependency_keys instruction.
Proof. intros Hi [Hp|Hp]; unfold machine_round_slot_reservations; rewrite Hp,Hi; reflexivity. Qed.
Theorem machine_round_reserves_reads_and_writes instruction key :
  In key (machine_read_keys instruction) \/ In key (machine_write_keys instruction) ->
  In key (machine_dependency_keys instruction).
Proof. intros [H|H]; [now apply machine_read_is_dependency|now apply machine_write_is_dependency]. Qed.

Theorem machine_round_extra_fetch_phase model core chosen index task instruction :
  round_core_task_phase task = RoundMissFI ->
  machine_round_instruction model (round_core_task_occurrence task) = Some instruction ->
  machine_round_advance_slot model core chosen index (RoundActive task) =
    RoundCoreSuccess (MachineRoundSlotOutput
      (RoundActive (machine_round_task_phase_set task RoundDI)) None).
Proof. intros Hp Hi. unfold machine_round_advance_slot. rewrite Hi,Hp; reflexivity. Qed.

Theorem machine_round_advance_keeps_occurrence model core chosen index task output after :
  machine_round_advance_slot model core chosen index (RoundActive task) = RoundCoreSuccess output ->
  machine_round_output_slot output = RoundActive after ->
  round_core_task_occurrence after = round_core_task_occurrence task /\
  round_core_task_sequential_pc after = round_core_task_sequential_pc task /\
  round_core_task_cache after = round_core_task_cache task.
Proof.
  unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence task)); [|discriminate].
  destruct (round_core_task_phase task).
  - intros H; inversion H; subst. simpl. intros Hafter; inversion Hafter; repeat split; reflexivity.
  - destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m);
      intros H; inversion H; subst; simpl; intros Hafter; inversion Hafter; repeat split; reflexivity.
  - destruct (machine_eval_concrete _ _ _); [|discriminate].
    intros H; inversion H; subst. simpl. intros Hafter; inversion Hafter; repeat split; reflexivity.
  - intros H; inversion H; subst. discriminate.
Qed.

Lemma machine_round_concrete_eval_writes occurrence file instruction results :
  machine_eval_concrete occurrence file instruction = Some results ->
  map fst results = machine_write_names instruction.
Proof.
  unfold machine_eval_concrete; destruct (machine_numeric_admitted instruction); [|discriminate].
  destruct instruction; cbn [machine_write_names];
    repeat match goal with
    | |- context [match ?x with Some _ => _ | None => _ end] => destruct x eqn:?; cbn [option_map]
    | |- context [option_map _ ?x] => destruct x eqn:?; cbn [option_map]
    end; cbn [map fst]; try discriminate;
    intros H; inversion H; reflexivity.
Qed.
Theorem machine_round_admitted_buffer_writes model core task instruction :
  machine_round_task_admitted model core task = true -> round_core_task_phase task = RoundMEM ->
  machine_round_instruction model (round_core_task_occurrence task) = Some instruction ->
  map fst (round_core_task_results task) = machine_write_names instruction.
Proof.
  unfold machine_round_task_admitted. intros Hadmitted Hphase Hinstruction.
  apply andb_true_iff in Hadmitted as [_ Hadmitted].
  destruct (occurrence_pc (Some (round_core_task_occurrence task))); [|discriminate].
  apply andb_true_iff in Hadmitted as [_ Hadmitted]. rewrite Hinstruction,Hphase in Hadmitted.
  apply andb_true_iff in Hadmitted as [_ Hadmitted].
  destruct (machine_eval_concrete (Some (round_core_task_occurrence task))
    (round_core_task_operands task) instruction) as [expected|] eqn:Heval; [|discriminate].
  destruct (list_eq_dec machine_round_result_eq_dec (round_core_task_results task) expected)
    as [Hequal|Hdifferent]; [|discriminate]. rewrite Hequal. now apply machine_round_concrete_eval_writes in Heval.
Qed.

Lemma machine_round_prepare_is_publication model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  exists chosen issue first second third retirement,
    chosen = machine_round_reuse_index (round_core_slots core) /\
    (match chosen with Some _ => machine_round_prepare_issue model core
      | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
          (round_core_cache core) (round_core_fetch_pc core)) end) = RoundCoreSuccess issue /\
    prepared = machine_round_publish_preparation model core chosen issue first second third retirement.
Proof.
  unfold machine_prepare_round.
  destruct (machine_round_model_admitted model); [|discriminate].
  destruct (machine_round_core_admitted model core); [|discriminate].
  unfold machine_round_prepare_valid.
  remember (machine_round_reuse_index (round_core_slots core)) as chosen.
  destruct (match chosen with Some _ => machine_round_prepare_issue model core
    | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
        (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason] eqn:Hissue; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    0%nat (round_core_slot0 (round_core_slots core))) as [first|reason]; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    1%nat (round_core_slot1 (round_core_slots core))) as [second|reason]; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    2%nat (round_core_slot2 (round_core_slots core))) as [third|reason]; [|discriminate].
  destruct (machine_round_retirements first second third) as [|retired rest].
  - intros H; inversion H; subst. do 6 eexists; repeat split; eauto.
  - destruct rest; [|discriminate]. intros H; inversion H; subst.
    do 6 eexists; repeat split; eauto.
Qed.

Theorem machine_prepare_round_before model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_before prepared = core.
Proof.
  intros H. destruct (machine_round_prepare_is_publication _ _ _ H)
    as [chosen [issue [first [second [third [retirement [_ [_ ->]]]]]]]]. reflexivity.
Qed.
Theorem machine_prepare_round_service model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  round_core_service (machine_round_prepared_after prepared) = round_core_service core.
Proof.
  intros H. destruct (machine_round_prepare_is_publication _ _ _ H)
    as [chosen [issue [first [second [third [retirement [_ [_ ->]]]]]]]]. reflexivity.
Qed.
Theorem machine_prepare_round_request model core prepared request :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_request prepared = Some request ->
  request = LRPendingRequest (round_core_next_request core) 0
    (lr_service_clock (round_core_service core)) (round_core_model_request_size model) /\
  round_core_next_request (machine_round_prepared_after prepared) = S (round_core_next_request core).
Proof.
  intros H. destruct (machine_round_prepare_is_publication _ _ _ H)
    as [chosen [issue [first [second [third [retirement [_ [_ ->]]]]]]]].
  unfold machine_round_publish_preparation.
  destruct (machine_round_issue_occurrence issue); [|discriminate].
  destruct (machine_round_issue_hit issue); [discriminate|].
  simpl. intros Hrequest; inversion Hrequest; subst. split; reflexivity.
Qed.
Theorem machine_prepare_round_no_request_counter model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_request prepared = None ->
  round_core_next_request (machine_round_prepared_after prepared) = round_core_next_request core.
Proof.
  intros H. destruct (machine_round_prepare_is_publication _ _ _ H)
    as [chosen [issue [first [second [third [retirement [_ [_ ->]]]]]]]].
  unfold machine_round_publish_preparation.
  destruct (machine_round_issue_occurrence issue); [destruct (machine_round_issue_hit issue)|];
    simpl; intros; congruence.
Qed.
Theorem machine_prepare_round_issue_counter model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  round_core_next_issue (machine_round_prepared_after prepared) = round_core_next_issue core \/
  round_core_next_issue (machine_round_prepared_after prepared) = S (round_core_next_issue core).
Proof.
  intros H. destruct (machine_round_prepare_is_publication _ _ _ H)
    as [chosen [issue [first [second [third [retirement [_ [_ ->]]]]]]]].
  unfold machine_round_publish_preparation. destruct (machine_round_issue_occurrence issue); simpl; auto.
Qed.
Theorem machine_prepare_round_no_reuse model core prepared :
  machine_round_reuse_index (round_core_slots core) = None ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_prepared_request prepared = None /\
  round_core_next_issue (machine_round_prepared_after prepared) = round_core_next_issue core /\
  round_core_cache (machine_round_prepared_after prepared) = round_core_cache core.
Proof.
  intros Hreuse H. destruct (machine_round_prepare_is_publication _ _ _ H)
    as [chosen [issue [first [second [third [retirement [Hchosen [Hissue ->]]]]]]]].
  rewrite Hreuse in Hchosen. subst chosen. inversion Hissue; subst issue. repeat split; reflexivity.
Qed.

Theorem machine_round_issue_fresh model core issue occurrence :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  machine_round_issue_occurrence issue = Some occurrence ->
  occurrence = InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core) /\
  machine_round_issue_next_pc issue = occurrence_address occurrence + 4 /\
  machine_round_issue_cache issue = cache_concrete_access Z.eq_dec (round_core_model_capacity model)
    (fun address : Z => address) (round_core_cache core) (occurrence_address occurrence).
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))))
    as [pc|] eqn:Hpc; [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [|intros H; inversion H; discriminate].
  destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)));
    [|discriminate].
  intros H; inversion H; subst issue; simpl. intros Hocc; inversion Hocc; subst occurrence.
  repeat split; try reflexivity. exact (proj1 (occurrence_pc_rule _ _ Hpc)).
Qed.

Definition machine_round_retirement_event event := match event with
| RoundRetireObservation _ _ _ => True | _ => False end.
Definition machine_round_prepared_fetch prepared : option (instruction_occurrence * bool) :=
  match machine_round_prepared_events prepared with
  | RoundFetchObservation occurrence hit :: _ => Some (occurrence,hit)
  | _ => None end.

Lemma machine_round_advance_retirement_valid model core chosen index slot output :
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  forall retired, machine_round_output_retirement output = Some retired ->
  machine_round_retirement_event (machine_round_retired_event retired).
Proof.
  unfold machine_round_advance_slot. destruct slot as [reuse|task].
  - intros H; inversion H; subst. intros retired; discriminate.
  - destruct (machine_round_instruction model (round_core_task_occurrence task)); [|discriminate].
    destruct (round_core_task_phase task);
      try (intros H; inversion H; subst; intros retired; discriminate).
    + destruct (machine_eval_concrete _ _ _); [|discriminate].
      intros H; inversion H; subst. intros retired; discriminate.
    + intros H; inversion H; subst. intros retired Hret; inversion Hret; subst; exact I.
Qed.

Lemma machine_round_prepare_publication_valid model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  exists chosen issue first second third retirement,
    chosen = machine_round_reuse_index (round_core_slots core) /\
    (match chosen with Some _ => machine_round_prepare_issue model core
      | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
          (round_core_cache core) (round_core_fetch_pc core)) end) = RoundCoreSuccess issue /\
    prepared = machine_round_publish_preparation model core chosen issue first second third retirement /\
    (match retirement with Some retired => machine_round_retirement_event (machine_round_retired_event retired)
     | None => True end).
Proof.
  unfold machine_prepare_round.
  destruct (machine_round_model_admitted model); [|discriminate].
  destruct (machine_round_core_admitted model core); [|discriminate].
  unfold machine_round_prepare_valid.
  remember (machine_round_reuse_index (round_core_slots core)) as chosen.
  destruct (match chosen with Some _ => machine_round_prepare_issue model core
    | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
        (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason] eqn:Hissue; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    0%nat (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:Hfirst; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    1%nat (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:Hsecond; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    2%nat (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:Hthird; [|discriminate].
  assert (Hvalid : Forall (fun retired => machine_round_retirement_event (machine_round_retired_event retired))
    (machine_round_retirements first second third)).
  { unfold machine_round_retirements. rewrite !Forall_app. repeat split.
    - destruct (machine_round_output_retirement first) as [r|] eqn:Hr; constructor.
      + exact (machine_round_advance_retirement_valid _ _ _ _ _ _ Hfirst r Hr).
      + constructor.
    - destruct (machine_round_output_retirement second) as [r|] eqn:Hr; constructor.
      + exact (machine_round_advance_retirement_valid _ _ _ _ _ _ Hsecond r Hr).
      + constructor.
    - destruct (machine_round_output_retirement third) as [r|] eqn:Hr; constructor.
      + exact (machine_round_advance_retirement_valid _ _ _ _ _ _ Hthird r Hr).
      + constructor. }
  destruct (machine_round_retirements first second third) as [|retired rest].
  - intros H; inversion H; subst. do 6 eexists; repeat split; eauto.
  - destruct rest; [|discriminate]. inversion Hvalid; subst.
    intros H; inversion H; subst. do 6 eexists; repeat split; eauto.
Qed.

Lemma machine_round_issue_cache_view model core issue :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  match machine_round_issue_occurrence issue with
  | None => machine_round_issue_cache issue = round_core_cache core
  | Some occurrence =>
      machine_round_issue_hit issue = cache_hit (round_core_cache core) (occurrence_address occurrence) /\
      machine_round_issue_cache issue = cache_concrete_access Z.eq_dec (round_core_model_capacity model)
        (fun address : Z => address) (round_core_cache core) (occurrence_address occurrence)
  end.
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))));
    [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [|intros H; inversion H; reflexivity].
  destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)));
    [|discriminate]. intros H; inversion H; subst. split; reflexivity.
Qed.

Definition machine_round_cache_view model core prepared :=
  exists suffix,
    Forall machine_round_retirement_event suffix /\ (length suffix <= 1)%nat /\
    match machine_round_prepared_fetch prepared with
    | None => machine_round_prepared_events prepared = suffix /\
        machine_round_prepared_request prepared = None /\
        round_core_cache (machine_round_prepared_after prepared) = round_core_cache core
    | Some (occurrence,hit) =>
        machine_round_prepared_events prepared = RoundFetchObservation occurrence hit :: suffix /\
        hit = cache_hit (round_core_cache core) (occurrence_address occurrence) /\
        round_core_cache (machine_round_prepared_after prepared) =
          cache_concrete_access Z.eq_dec (round_core_model_capacity model) (fun address : Z => address)
            (round_core_cache core) (occurrence_address occurrence) /\
        machine_round_prepared_request prepared =
          (if hit then None else Some (LRPendingRequest (round_core_next_request core) 0
            (lr_service_clock (round_core_service core)) (round_core_model_request_size model)))
    end.

Theorem machine_prepare_cache_view model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_cache_view model core prepared.
Proof.
  intros H. destruct (machine_round_prepare_publication_valid _ _ _ H)
    as [chosen [issue [first [second [third [retirement [Hchosen [Hissue [-> Hvalid]]]]]]]]].
  assert (Hcache : match machine_round_issue_occurrence issue with
    | None => machine_round_issue_cache issue = round_core_cache core
    | Some occurrence =>
        machine_round_issue_hit issue = cache_hit (round_core_cache core) (occurrence_address occurrence) /\
        machine_round_issue_cache issue = cache_concrete_access Z.eq_dec (round_core_model_capacity model)
          (fun address : Z => address) (round_core_cache core) (occurrence_address occurrence)
    end).
  { destruct chosen; [eapply machine_round_issue_cache_view; eauto|inversion Hissue; reflexivity]. }
  unfold machine_round_cache_view,machine_round_prepared_fetch,machine_round_publish_preparation.
  destruct retirement as [[registers event]|]; simpl in *.
  - destruct event; [contradiction|].
    exists [RoundRetireObservation occurrence next_pc saved_cache].
    split; [constructor; [exact I|constructor]|]. split; [simpl; lia|].
    destruct (machine_round_issue_occurrence issue) as [fresh|]; simpl in *; intuition.
  - exists []. split; [constructor|]. split; [simpl; lia|].
    destruct (machine_round_issue_occurrence issue) as [fresh|]; simpl in *; intuition.
Qed.

Print Assumptions machine_prepare_round_before.
Print Assumptions machine_prepare_round_service.
Print Assumptions machine_prepare_round_request.
Print Assumptions machine_round_issue_fresh.
Print Assumptions machine_prepare_cache_view.
