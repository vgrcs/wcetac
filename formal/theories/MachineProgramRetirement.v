(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   An observed retirement of the dense ordinary profile executes the source
   instruction at the retired-prefix cursor, using the current architectural
   file. Source identity, prefix ownership and captured-source provenance are
   separate premises, each with its own initialization/preservation theorem.
   This is a local architectural correspondence, not complete ISA/CFG or WCET
   acceptance, nor an assumption that annotations were produced by execution. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  MachineRoundCore MachineRoundFacts MachineRoundOrdering MachineRoundPrefix MachineRoundOwnership
  MachineProgram MachineProgramOccurrences MachineOperandInvariant.
Import ListNotations.
Local Open Scope Z_scope.

Lemma machine_round_admitted_task_instruction model core task :
  machine_round_task_admitted model core task = true ->
  exists instruction, machine_round_instruction model (round_core_task_occurrence task) = Some instruction.
Proof.
  unfold machine_round_task_admitted. rewrite andb_true_iff. intros [_ Htask].
  destruct (occurrence_pc (Some (round_core_task_occurrence task))); [|discriminate].
  apply andb_true_iff in Htask as [_ Htask].
  destruct (machine_round_instruction model (round_core_task_occurrence task)) as [instruction|] eqn:Hi;
    [eauto|discriminate].
Qed.

Theorem machine_program_observed_retirement_source program parameters core prepared retired occurrence :
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  machine_program_occurrences_aligned program core ->
  machine_round_operands_current (machine_program_model program parameters) core ->
  In occurrence (machine_round_observed_retires prepared) ->
  exists task instruction,
    In (RoundActive task) (machine_round_slot_list (round_core_slots core)) /\
    round_core_task_phase task = RoundMEM /\ occurrence = round_core_task_occurrence task /\
    occurrence = InstructionOccurrence retired (machine_program_address program retired) /\
    nth_error (machine_program_code program) retired = Some instruction /\
    machine_round_instruction (machine_program_model program parameters) (round_core_task_occurrence task) = Some instruction /\
    machine_eval_concrete (Some occurrence) (round_core_registers core) instruction = Some (round_core_task_results task) /\
    round_core_task_sequential_pc task = machine_program_address program retired + 4.
Proof.
  intros Hp Ho Hinterval Haligned Hcurrent Hretire.
  pose proof (machine_round_retire_interval_first _ _ _ _ _ Hp Ho Hinterval Hretire) as Hserial.
  apply (machine_round_observed_retire_source _ _ _ _ Hp) in Hretire as [task [Hin [Hmem Hocc]]].
  pose proof (Haligned task Hin) as Haddress. rewrite <- Hocc in Haddress.
  unfold machine_round_task_serial in Haddress. rewrite <- Hocc,Hserial in Haddress.
  assert (Hidentity : occurrence = InstructionOccurrence retired (machine_program_address program retired)).
  { destruct occurrence; simpl in Hserial,Haddress. subst; reflexivity. }
  destruct (machine_prepare_round_inputs _ _ _ Hp) as [_ [Hadmitted _]].
  pose proof (machine_round_admitted_slots _ _ Hadmitted) as Hslots.
  apply forallb_forall with (x:=RoundActive task) in Hslots; [|exact Hin].
  destruct (machine_round_admitted_task_instruction _ _ _ Hslots) as [instruction Hi].
  exists task,instruction. repeat split; try assumption.
  - pose proof (machine_program_aligned_instruction _ _ _ _ _ Haligned Hin Hi) as Hnth.
    unfold machine_round_task_serial in Hnth. now rewrite <- Hocc,Hserial in Hnth.
  - rewrite Hocc. eapply machine_round_mem_current_evaluation; eauto.
  - destruct (machine_round_task_admitted_pc _ _ _ Hslots) as [Hpc _].
    rewrite <- Hocc,Haddress in Hpc. exact Hpc.
Qed.

Theorem machine_prepare_round_mem_commit model core prepared task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase task = RoundMEM ->
  round_core_registers (machine_round_prepared_after prepared) =
    register_write (machine_commit (round_core_registers core) (round_core_task_results task)) R15
      (word_wrap (round_core_task_sequential_pc task)).
Proof.
  intros Hp Hin Hmem.
  destruct (machine_prepare_round_inputs _ _ _ Hp) as [_ [Hadmitted _]].
  pose proof (machine_round_admitted_slots _ _ Hadmitted) as Hslots.
  apply forallb_forall with (x:=RoundActive task) in Hslots; [|exact Hin].
  destruct (machine_round_admitted_task_instruction _ _ _ Hslots) as [instruction Hi].
  destruct (machine_prepare_round_execution _ _ _ Hp)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  assert (Hpublish : forall r, In r (machine_round_retirements first second third) ->
    round_core_registers (machine_round_prepared_after prepared) = machine_round_retired_registers r).
  { rewrite Hretirement,Hprepared.
    destruct retirement as [r|]; simpl; intros item Hinitem; [destruct Hinitem as [<-|Hfalse]|];
      try contradiction; reflexivity. }
  assert (Hadvance : forall index, machine_round_advance_slot model core
    (machine_round_decode_index (round_core_slots core)) index (RoundActive task) =
    RoundCoreSuccess (MachineRoundSlotOutput (RoundReusable RoundOldDone)
      (Some (MachineRoundRetirement
        (register_write (machine_commit (round_core_registers core) (round_core_task_results task)) R15
          (word_wrap (round_core_task_sequential_pc task)))
        (RoundRetireObservation (round_core_task_occurrence task) (round_core_task_sequential_pc task)
          (round_core_task_cache task)))))).
  { intros index. unfold machine_round_advance_slot. now rewrite Hi,Hmem. }
  set (retired_task := MachineRoundRetirement
    (register_write (machine_commit (round_core_registers core) (round_core_task_results task)) R15
      (word_wrap (round_core_task_sequential_pc task)))
    (RoundRetireObservation (round_core_task_occurrence task) (round_core_task_sequential_pc task)
      (round_core_task_cache task))).
  change (round_core_registers (machine_round_prepared_after prepared) = machine_round_retired_registers retired_task).
  unfold machine_round_slot_list in Hin. simpl in Hin.
  destruct Hin as [Hslot|[Hslot|[Hslot|Hfalse]]]; [| | |contradiction].
  - rewrite Hslot,Hadvance in Hfirst. inversion Hfirst; subst first.
    apply (Hpublish retired_task). unfold retired_task,machine_round_retirements; simpl; now left.
  - rewrite Hslot,Hadvance in Hsecond. inversion Hsecond; subst second.
    apply (Hpublish retired_task). unfold retired_task,machine_round_retirements.
    apply in_or_app; right; simpl; now left.
  - rewrite Hslot,Hadvance in Hthird. inversion Hthird; subst third.
    apply (Hpublish retired_task). unfold retired_task,machine_round_retirements.
    apply in_or_app; right; apply in_or_app; right; simpl; now left.
Qed.

Theorem machine_program_observed_retirement_effect program parameters core prepared retired occurrence :
  machine_prepare_round (machine_program_model program parameters) core = RoundCoreSuccess prepared ->
  machine_round_ordered core -> machine_round_live_interval core retired ->
  machine_program_occurrences_aligned program core ->
  machine_round_operands_current (machine_program_model program parameters) core ->
  In occurrence (machine_round_observed_retires prepared) ->
  exists instruction results,
    occurrence = InstructionOccurrence retired (machine_program_address program retired) /\
    nth_error (machine_program_code program) retired = Some instruction /\
    machine_eval_concrete (Some occurrence) (round_core_registers core) instruction = Some results /\
    round_core_registers (machine_round_prepared_after prepared) =
      register_write (machine_commit (round_core_registers core) results) R15
        (word_wrap (machine_program_address program retired + 4)).
Proof.
  intros Hp Ho Hinterval Haligned Hcurrent Hretire.
  destruct (machine_program_observed_retirement_source _ _ _ _ _ _ Hp Ho Hinterval Haligned Hcurrent Hretire)
    as [task [instruction [Hin [Hmem [Hocc [Hidentity [Hnth [Hi [Heval Hpc]]]]]]]]].
  exists instruction,(round_core_task_results task). repeat split; try assumption.
  rewrite <- Hpc. eapply machine_prepare_round_mem_commit; eauto.
Qed.

Print Assumptions machine_program_observed_retirement_source.
Print Assumptions machine_prepare_round_mem_commit.
Print Assumptions machine_program_observed_retirement_effect.
