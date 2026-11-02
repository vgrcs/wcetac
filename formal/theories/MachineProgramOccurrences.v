(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Source provenance for the dense ordinary program profile. A live serial
   determines its source address; immutable survivors preserve that identity
   and fresh issue derives it from the independently checked source cursor.
   This is annotation consistency, not a producer or reachability premise. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore MachineRoundFacts
  MachineRoundOrdering MachineRoundPrefix MachineRoundOwnership MachineProgram MachineProgramProgress
  MachineBlocking MachineBlockingSoundness MachineBlockingPreservation.
Import ListNotations.
Local Open Scope Z_scope.

Definition machine_program_occurrences_aligned program core := forall task,
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  occurrence_address (round_core_task_occurrence task) =
    machine_program_address program (machine_round_task_serial task).
Definition machine_program_occurrences_alignedb program core :=
  forallb (fun slot => match slot with
  | RoundReusable _ => true
  | RoundActive task => Z.eqb (occurrence_address (round_core_task_occurrence task))
      (machine_program_address program (machine_round_task_serial task)) end)
    (machine_round_slot_list (round_core_slots core)).

Theorem machine_program_occurrences_alignedb_spec program core :
  machine_program_occurrences_alignedb program core = true <->
  machine_program_occurrences_aligned program core.
Proof.
  unfold machine_program_occurrences_alignedb,machine_program_occurrences_aligned.
  rewrite forallb_forall. split.
  - intros H task Hin. apply Z.eqb_eq. exact (H _ Hin).
  - intros H [reuse|task] Hin; [reflexivity|]. apply Z.eqb_eq; now apply H.
Qed.

Lemma machine_round_issue_slot_occurrence model core issue task :
  machine_round_prepare_issue model core = RoundCoreSuccess issue ->
  machine_round_issue_slot issue = RoundActive task ->
  round_core_task_occurrence task = InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core).
Proof.
  unfold machine_round_prepare_issue.
  destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))));
    [|discriminate].
  destruct (round_core_model_image model (round_core_fetch_pc core));
    [destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)));
      [|discriminate]|]; intros H; inversion H; subst; simpl; intros Htask; try discriminate.
  inversion Htask; reflexivity.
Qed.

Theorem machine_round_active_occurrence_origin model core prepared task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) ->
  (exists before, In (RoundActive before) (machine_round_slot_list (round_core_slots core)) /\
    round_core_task_occurrence task = round_core_task_occurrence before) \/
  round_core_task_occurrence task = InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core).
Proof.
  intros Hp Hin.
  destruct (machine_prepare_round_execution _ _ _ Hp)
    as [chosen [issue [first [second [third [retirement
      [Hchosen [Hissue [Hfirst [Hsecond [Hthird [Hretirement Hprepared]]]]]]]]]]]].
  rewrite Hprepared in Hin.
  destruct (machine_round_publication_active_origin _ _ _ _ _ _ _ _ _ Hin) as [Hold|Hfresh].
  - assert (Hsurvivor : machine_round_survivor model core task).
    { simpl in Hold. destruct Hold as [E|[E|[E|Hfalse]]]; [| | |contradiction].
      - eapply machine_round_advance_survivor with (index:=0%nat); [reflexivity|exact Hfirst|exact E].
      - eapply machine_round_advance_survivor with (index:=1%nat); [reflexivity|exact Hsecond|exact E].
      - eapply machine_round_advance_survivor with (index:=2%nat); [reflexivity|exact Hthird|exact E]. }
    destruct Hsurvivor as [index [before [output [Hslot [Hadvance Hafter]]]]].
    left. exists before. split; [eapply nth_error_In; exact Hslot|].
    exact (proj1 (machine_round_advance_keeps_occurrence _ _ _ _ _ _ _ Hadvance Hafter)).
  - right. destruct chosen; [eapply machine_round_issue_slot_occurrence; eauto|].
    inversion Hissue; subst issue; discriminate.
Qed.

Theorem machine_program_initial_occurrences_aligned program model registers entry :
  machine_program_occurrences_aligned program (machine_round_initial model registers entry).
Proof. intros task Hin; simpl in Hin; intuition discriminate. Qed.

Theorem machine_program_set_service_occurrences_aligned program core service :
  machine_program_occurrences_aligned program (machine_round_set_service core service) <->
  machine_program_occurrences_aligned program core.
Proof. reflexivity. Qed.

Theorem machine_prepare_round_preserves_occurrences_aligned program model core prepared :
  machine_program_cursor program core -> machine_program_occurrences_aligned program core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_program_occurrences_aligned program (machine_round_prepared_after prepared).
Proof.
  intros [_ Hcursor] Haligned Hp task Hin.
  destruct (machine_round_active_occurrence_origin _ _ _ _ Hp Hin) as [[before [Hbefore Ho]]|Ho].
  - unfold machine_round_task_serial. rewrite Ho. now apply Haligned.
  - unfold machine_round_task_serial. rewrite Ho. exact Hcursor.
Qed.

Theorem machine_begin_preserves_occurrences_aligned program model core state :
  machine_program_cursor program core -> machine_program_occurrences_aligned program core ->
  machine_begin_round model core = RoundCoreSuccess state ->
  machine_program_occurrences_aligned program (machine_blocking_core state).
Proof.
  intros Hcursor Haligned Hbegin. destruct state as [after|after].
  - destruct (machine_round_begin_completed_preparation _ _ _ Hbegin) as [prepared [service [Hp ->]]].
    apply machine_program_set_service_occurrences_aligned.
    eapply machine_prepare_round_preserves_occurrences_aligned; eauto.
  - unfold machine_begin_round in Hbegin.
    destruct (machine_prepare_round model core) as [prepared|reason]; [|discriminate].
    destruct (machine_round_prepared_request prepared); [|discriminate].
    inversion Hbegin; subst; exact Haligned.
Qed.

Theorem machine_resume_preserves_occurrences_aligned program model core departure after :
  machine_program_cursor program core -> machine_program_occurrences_aligned program core ->
  machine_resume_round model core departure = Some after -> machine_program_occurrences_aligned program after.
Proof.
  intros Hcursor Haligned Hresume.
  destruct (machine_round_resume_completed_preparation _ _ _ _ Hresume) as [prepared [service [Hp ->]]].
  apply machine_program_set_service_occurrences_aligned.
  eapply machine_prepare_round_preserves_occurrences_aligned; eauto.
Qed.

Theorem machine_transition_preserves_occurrences_aligned program model input before after :
  machine_program_cursor program (machine_blocking_core before) ->
  machine_program_occurrences_aligned program (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_program_occurrences_aligned program (machine_blocking_core after).
Proof.
  destruct input as [departure|], before as [core|core]; cbn [machine_transition machine_blocking_core];
    intros Hcursor Haligned; try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intros H; inversion H; subst. eapply machine_resume_preserves_occurrences_aligned; eauto.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intros H; inversion H; subst. eapply machine_begin_preserves_occurrences_aligned; eauto.
Qed.

Theorem machine_program_aligned_instruction program parameters core task instruction :
  machine_program_occurrences_aligned program core ->
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  machine_round_instruction (machine_program_model program parameters) (round_core_task_occurrence task) = Some instruction ->
  nth_error (machine_program_code program) (machine_round_task_serial task) = Some instruction.
Proof.
  intros Haligned Hin Hi.
  destruct (machine_round_instruction_from_image _ _ _ Hi) as [Himage _].
  cbn [machine_program_model round_core_model_image] in Himage.
  rewrite (Haligned task Hin) in Himage. unfold machine_program_image,machine_program_address in Himage.
  rewrite machine_program_image_nth in Himage.
  destruct (nth_error (machine_program_code program) (machine_round_task_serial task));
    simpl in Himage; congruence.
Qed.

Theorem machine_program_round_preserves_occurrences_aligned
    program parameters departures history core event final_history after :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_program_occurrences_aligned program core ->
  machine_admitted_round (machine_program_model program parameters) departures
    history core event final_history after ->
  machine_program_cursor program after /\ machine_program_occurrences_aligned program after.
Proof.
  intros Hprogram Hcursor Haligned Hround.
  destruct (machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
    as [Hbegin|[_ [departure [_ Hresume]]]].
  - destruct (machine_round_begin_completed_preparation _ _ _ Hbegin) as [prepared [service [Hp ->]]].
    split; [apply machine_program_cursor_set_service|apply machine_program_set_service_occurrences_aligned].
    + eapply machine_program_cursor_preserved; eauto.
    + eapply machine_prepare_round_preserves_occurrences_aligned; eauto.
  - destruct (machine_round_resume_completed_preparation _ _ _ _ Hresume) as [prepared [service [Hp ->]]].
    split; [apply machine_program_cursor_set_service|apply machine_program_set_service_occurrences_aligned].
    + eapply machine_program_cursor_preserved; eauto.
    + eapply machine_prepare_round_preserves_occurrences_aligned; eauto.
Qed.

Theorem machine_program_run_preserves_occurrences_aligned
    program parameters departures history core events final_history after :
  machine_program_admitted program = true -> machine_program_cursor program core ->
  machine_program_occurrences_aligned program core ->
  machine_admitted_run (machine_program_model program parameters) departures
    history core events final_history after ->
  machine_program_cursor program after /\ machine_program_occurrences_aligned program after.
Proof.
  intros Hprogram Hcursor Haligned Hrun. revert Hcursor Haligned.
  induction Hrun; intros Hcursor Haligned; [auto|].
  destruct (machine_program_round_preserves_occurrences_aligned _ _ _ _ _ _ _ _ Hprogram Hcursor Haligned H)
    as [Hc Ha]. now apply IHHrun.
Qed.

Print Assumptions machine_program_occurrences_alignedb_spec.
Print Assumptions machine_prepare_round_preserves_occurrences_aligned.
Print Assumptions machine_transition_preserves_occurrences_aligned.
Print Assumptions machine_program_aligned_instruction.
Print Assumptions machine_program_run_preserves_occurrences_aligned.
