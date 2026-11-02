(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Totality of an executable ordinary preparation on its admitted numeric
   fragment. Fetch support is explicit: representation admission alone does
   not guarantee that the next PC or instruction is supported. This result
   neither assumes a successful successor nor asserts source termination. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundFacts.
Import ListNotations.
Local Open Scope Z_scope.

Lemma machine_round_read_total occurrence file name pc :
  machine_numeric_register name = true ->
  occurrence_pc occurrence = PcOperand pc ->
  exists value, machine_read_concrete occurrence file name = Some value.
Proof.
  unfold machine_numeric_register,machine_read_concrete.
  intros Hname Hpc. apply negb_true_iff in Hname; rewrite Hname.
  destruct (register_eqb name R15); [rewrite Hpc|]; eexists; reflexivity.
Qed.

Lemma machine_round_operand_total occurrence file operand pc :
  machine_operand_admitted operand = true ->
  occurrence_pc occurrence = PcOperand pc ->
  exists value, machine_operand_concrete occurrence file operand = Some value.
Proof.
  destruct operand; cbn [machine_operand_admitted machine_operand_concrete].
  - apply machine_round_read_total.
  - intros; eexists; reflexivity.
Qed.

Theorem machine_round_evaluation_total occurrence file instruction pc :
  machine_numeric_admitted instruction = true ->
  occurrence_pc occurrence = PcOperand pc ->
  exists results, machine_eval_concrete occurrence file instruction = Some results.
Proof.
  intros Hadmitted Hpc. unfold machine_eval_concrete; rewrite Hadmitted.
  destruct instruction; cbn [machine_numeric_admitted] in Hadmitted;
    rewrite !andb_true_iff in Hadmitted;
    repeat match goal with H : _ /\ _ |- _ => destruct H end;
    repeat match goal with
    | |- context [machine_read_concrete ?o ?f ?r] =>
        let value := fresh "value" in let Hread := fresh "Hread" in
        destruct (machine_round_read_total o f r pc ltac:(assumption) Hpc)
          as [value Hread]; rewrite Hread
    | |- context [machine_operand_concrete ?o ?f ?r] =>
        let value := fresh "value" in let Hread := fresh "Hread" in
        destruct (machine_round_operand_total o f r pc ltac:(assumption) Hpc)
          as [value Hread]; rewrite Hread
    end; eexists; reflexivity.
Qed.

Theorem machine_round_advance_total model core chosen index slot :
  machine_round_slot_admitted model core slot = true ->
  exists output, machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output.
Proof.
  destruct slot as [reuse|task]; [intros; eexists; reflexivity|].
  cbn [machine_round_slot_admitted]. unfold machine_round_task_admitted.
  rewrite andb_true_iff; intros [_ Htask].
  destruct (occurrence_pc (Some (round_core_task_occurrence task))) as [pc|] eqn:Hpc;
    [|discriminate].
  apply andb_true_iff in Htask as [_ Htask].
  destruct (machine_round_instruction model (round_core_task_occurrence task))
    as [instruction|] eqn:Hi; [|discriminate].
  unfold machine_round_advance_slot; rewrite Hi.
  destruct (round_core_task_phase task); try (eexists; reflexivity).
  destruct (machine_round_instruction_from_image _ _ _ Hi) as [_ [Hnumeric _]].
  destruct (machine_round_evaluation_total _ (round_core_task_operands task) _ _ Hnumeric Hpc)
    as [results Heval]. rewrite Heval; eexists; reflexivity.
Qed.

Lemma machine_round_advance_retirement_count model core chosen index slot output :
  machine_round_advance_slot model core chosen index slot = RoundCoreSuccess output ->
  length (match machine_round_output_retirement output with Some r => [r] | None => [] end) =
    (if machine_round_is_phase RoundMEM slot then 1 else 0)%nat.
Proof.
  destruct slot as [reuse|task]; cbn [machine_round_advance_slot machine_round_is_phase].
  - intros H; inversion H; reflexivity.
  - destruct (machine_round_instruction model (round_core_task_occurrence task)); [|discriminate].
    destruct (round_core_task_phase task); cbn [machine_round_phase_eqb];
      try (intros H; inversion H; reflexivity).
    destruct (machine_eval_concrete (Some (round_core_task_occurrence task))
      (round_core_task_operands task) m); [|discriminate].
    intros H; inversion H; reflexivity.
Qed.

Theorem machine_round_retirements_count model core chosen first second third :
  machine_round_advance_slot model core chosen 0%nat (round_core_slot0 (round_core_slots core)) =
    RoundCoreSuccess first ->
  machine_round_advance_slot model core chosen 1%nat (round_core_slot1 (round_core_slots core)) =
    RoundCoreSuccess second ->
  machine_round_advance_slot model core chosen 2%nat (round_core_slot2 (round_core_slots core)) =
    RoundCoreSuccess third ->
  length (machine_round_retirements first second third) =
    length (filter (machine_round_is_phase RoundMEM)
      (machine_round_slot_list (round_core_slots core))).
Proof.
  intros Hfirst Hsecond Hthird. unfold machine_round_retirements; rewrite !length_app.
  rewrite (machine_round_advance_retirement_count _ _ _ _ _ _ Hfirst),
    (machine_round_advance_retirement_count _ _ _ _ _ _ Hsecond),
    (machine_round_advance_retirement_count _ _ _ _ _ _ Hthird).
  cbn [machine_round_slot_list filter].
  destruct (machine_round_is_phase RoundMEM (round_core_slot0 (round_core_slots core))),
    (machine_round_is_phase RoundMEM (round_core_slot1 (round_core_slots core))),
    (machine_round_is_phase RoundMEM (round_core_slot2 (round_core_slots core))); reflexivity.
Qed.

Theorem machine_round_prepare_issue_total model core :
  (exists pc, occurrence_pc (Some (InstructionOccurrence
    (round_core_next_issue core) (round_core_fetch_pc core))) = PcOperand pc) ->
  (round_core_model_image model (round_core_fetch_pc core) = None \/
    exists instruction, machine_round_instruction model (InstructionOccurrence
      (round_core_next_issue core) (round_core_fetch_pc core)) = Some instruction) ->
  exists issue, machine_round_prepare_issue model core = RoundCoreSuccess issue.
Proof.
  intros [pc Hpc] Himage. unfold machine_round_prepare_issue; rewrite Hpc.
  destruct Himage as [Himage|[instruction Hi]].
  - rewrite Himage; eexists; reflexivity.
  - destruct (round_core_model_image model (round_core_fetch_pc core));
      [rewrite Hi|]; eexists; reflexivity.
Qed.

Theorem machine_prepare_round_total_when_reusable model core :
  machine_round_model_admitted model = true ->
  machine_round_core_admitted model core = true ->
  (machine_round_reuse_index (round_core_slots core) <> None ->
    (exists pc, occurrence_pc (Some (InstructionOccurrence
      (round_core_next_issue core) (round_core_fetch_pc core))) = PcOperand pc) /\
    (round_core_model_image model (round_core_fetch_pc core) = None \/
      exists instruction, machine_round_instruction model (InstructionOccurrence
        (round_core_next_issue core) (round_core_fetch_pc core)) = Some instruction)) ->
  exists prepared, machine_prepare_round model core = RoundCoreSuccess prepared.
Proof.
  intros Hmodel Hcore Hfetch.
  pose proof (machine_round_admitted_slots _ _ Hcore) as Hslots.
  rewrite forallb_forall in Hslots.
  assert (Hmem : (length (filter (machine_round_is_phase RoundMEM)
    (machine_round_slot_list (round_core_slots core))) <= 1)%nat).
  { apply Nat.leb_le. unfold machine_round_core_admitted in Hcore.
    rewrite !andb_true_iff in Hcore; tauto. }
  destruct (machine_round_advance_total model core
    (machine_round_decode_index (round_core_slots core)) 0%nat
    (round_core_slot0 (round_core_slots core))
    ltac:(apply Hslots; unfold machine_round_slot_list; simpl; auto)) as [first Hfirst].
  destruct (machine_round_advance_total model core
    (machine_round_decode_index (round_core_slots core)) 1%nat
    (round_core_slot1 (round_core_slots core))
    ltac:(apply Hslots; unfold machine_round_slot_list; simpl; auto)) as [second Hsecond].
  destruct (machine_round_advance_total model core
    (machine_round_decode_index (round_core_slots core)) 2%nat
    (round_core_slot2 (round_core_slots core))
    ltac:(apply Hslots; unfold machine_round_slot_list; simpl; auto)) as [third Hthird].
  pose proof (machine_round_retirements_count _ _ _ _ _ _ Hfirst Hsecond Hthird) as Hcount.
  unfold machine_prepare_round; rewrite Hmodel,Hcore.
  unfold machine_round_prepare_valid; rewrite Hfirst,Hsecond,Hthird.
  destruct (machine_round_reuse_index (round_core_slots core)) as [index|] eqn:Hreuse.
  - destruct (Hfetch ltac:(discriminate)) as [Hpc Himage].
    destruct (machine_round_prepare_issue_total _ _ Hpc Himage) as [issue Hissue].
    rewrite Hissue.
    destruct (machine_round_retirements first second third) as [|retired rest] eqn:Hretired;
      [eexists; reflexivity|].
    destruct rest; [eexists; reflexivity|]; cbn [length] in Hcount; lia.
  - destruct (machine_round_retirements first second third) as [|retired rest] eqn:Hretired;
      [eexists; reflexivity|].
    destruct rest; [eexists; reflexivity|]; cbn [length] in Hcount; lia.
Qed.

Theorem machine_prepare_round_total model core :
  machine_round_model_admitted model = true ->
  machine_round_core_admitted model core = true ->
  (exists pc, occurrence_pc (Some (InstructionOccurrence
    (round_core_next_issue core) (round_core_fetch_pc core))) = PcOperand pc) ->
  (round_core_model_image model (round_core_fetch_pc core) = None \/
    exists instruction, machine_round_instruction model (InstructionOccurrence
      (round_core_next_issue core) (round_core_fetch_pc core)) = Some instruction) ->
  exists prepared, machine_prepare_round model core = RoundCoreSuccess prepared.
Proof.
  intros Hmodel Hcore Hpc Himage. apply machine_prepare_round_total_when_reusable; auto.
Qed.

Print Assumptions machine_round_evaluation_total.
Print Assumptions machine_round_advance_total.
Print Assumptions machine_prepare_round_total_when_reusable.
Print Assumptions machine_prepare_round_total.
