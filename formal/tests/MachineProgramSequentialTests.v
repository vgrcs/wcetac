(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Source-prefix evidence counts retired instructions rather than elapsed LR
   time. Actual prepared retirement extends the prefix; a fetch-only round
   does not. The empty-program case exercises the complete run adapter. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  LRSemantics LRPendingEvents MachineRoundCore MachineRoundOrdering MachineRoundPrefix MachineRoundOwnership
  MachineOperandInvariant MachineProgram MachineProgramOccurrences MachineProgramSequential
  MachineBlocking MachineBlockingSoundness MachineProgramTests.
Import ListNotations.
Local Open Scope nat_scope.

Definition mps_prepared := match machine_prepare_round mpt_model mpt_at_exit with
  | RoundCoreSuccess prepared=>prepared | _=>MachineRoundPrepared mpt_at_exit mpt_at_exit None [] end.
Definition mps_after := machine_round_prepared_after mps_prepared.

Lemma mps_live_interval_before : machine_round_live_interval mpt_at_exit 0.
Proof.
  split; [simpl; lia|]. intros serial. split.
  - intros [task [Hin Eserial]].
    cbn [mpt_at_exit round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2] in Hin.
    destruct Hin as [E|[E|[E|Hfalse]]]; try contradiction; try discriminate.
    inversion E; subst task. cbv [machine_round_task_serial mpt_mem round_core_task_occurrence occurrence_number] in Eserial.
    simpl; lia.
  - simpl; intros Hbound. assert(E:serial=0)by lia; subst serial.
    exists mpt_mem; split; [now left|reflexivity].
Qed.

Lemma mps_before_architectural_prefix : machine_program_architectural_prefix mpt_program mpt_file mpt_at_exit.
Proof. exists 0; split; [exact mps_live_interval_before|constructor]. Qed.

Lemma mps_before_current : machine_round_operands_current mpt_model mpt_at_exit.
Proof.
  intros task instruction Hin Hphase Hi name Hname.
  cbn [mpt_at_exit round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2] in Hin.
  destruct Hin as [E|[E|[E|Hfalse]]]; try contradiction; try discriminate.
  inversion E; subst task. vm_compute in Hi; inversion Hi; subst instruction; contradiction.
Qed.

Example mps_actual_retirement_extends_architectural_prefix :
  machine_program_architectural_prefix mpt_program mpt_file mps_after.
Proof.
  eapply machine_prepare_round_preserves_architectural_prefix with (parameters:=mpt_parameters)(core:=mpt_at_exit).
  - reflexivity.
  - apply machine_round_orderedb_spec; reflexivity.
  - apply machine_program_occurrences_alignedb_spec; reflexivity.
  - exact mps_before_current.
  - exact mps_before_architectural_prefix.
Qed.

Example mps_drained_machine_matches_all_source_instructions :
  machine_program_sequential_prefix mpt_program mpt_file 1 (round_core_registers mps_after).
Proof.
  destruct mps_actual_retirement_extends_architectural_prefix as [retired [Hinterval Hprefix]].
  pose proof(machine_program_drained_interval_complete mpt_program mps_after retired eq_refl Hinterval) as E.
  rewrite E in Hprefix; exact Hprefix.
Qed.

Example mps_retirement_executes_source_value_and_pc :
  register_read(round_core_registers mps_after)R0=7%Z /\
  register_read(round_core_registers mps_after)PC=4%Z.
Proof. vm_compute; split; reflexivity. Qed.

Example mps_wrong_architectural_result_cannot_have_same_source_prefix :
  ~ machine_program_sequential_prefix mpt_program mpt_file 1
    (register_write(round_core_registers mps_after)R0 8%Z).
Proof.
  intros Hwrong.
  pose proof(machine_program_sequential_prefix_deterministic _ _ _ _ _
    mps_drained_machine_matches_all_source_instructions Hwrong) as E.
  apply(f_equal(fun file=>register_read file R0))in E. vm_compute in E; discriminate.
Qed.

Definition mps_fetch_prepared := match machine_prepare_round mpt_model mpt_initial with
  | RoundCoreSuccess prepared=>prepared | _=>MachineRoundPrepared mpt_initial mpt_initial None [] end.
Example mps_fetch_only_round_has_no_architectural_effect :
  round_core_registers(machine_round_prepared_after mps_fetch_prepared)=round_core_registers mpt_initial.
Proof. eapply machine_prepare_round_no_retirement_frame with (model:=mpt_model); reflexivity. Qed.

Example mps_terminal_requires_draining_the_issued_instruction :
  machine_program_cursor mpt_program mpt_at_exit /\
  machine_program_terminal mpt_program mpt_at_exit=false /\
  machine_round_live_interval mpt_at_exit 0.
Proof. split; [split; reflexivity|]. split; [reflexivity|exact mps_live_interval_before]. Qed.

Example mps_empty_program_actual_run_is_complete (departures : lr_departure_trace) :
  machine_program_sequential_prefix mpt_empty mpt_file (length(machine_program_code mpt_empty))
    (round_core_registers mpt_empty_initial).
Proof.
  eapply machine_program_terminal_sequential_result with (parameters:=mpt_parameters)
    (departures:=departures)(events:=[])(history:=[]).
  - reflexivity.
  - reflexivity.
  - constructor.
  - reflexivity.
Qed.

Example mps_source_index_does_not_depend_on_service_clock service :
  machine_program_sequential_prefix mpt_program mpt_file 1
    (round_core_registers(machine_round_set_service mps_after service)).
Proof. exact mps_drained_machine_matches_all_source_instructions. Qed.

Print Assumptions mps_drained_machine_matches_all_source_instructions.
Print Assumptions mps_empty_program_actual_run_is_complete.
