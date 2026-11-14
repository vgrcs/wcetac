(* SPDX-License-Identifier: BSD-3-Clause
   Straight-line cursor and drained-exit checks independent of occurrence IDs. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
 MachineProgram MachineOccurrenceNames MachineOccurrenceAdmission CollectingNormalized.
Import ListNotations.
Local Open Scope nat_scope.
Set Implicit Arguments.
Definition positioned_cursorb program state :=
 (positioned_source_index state <=? length (machine_program_code program)) &&
 Z.eqb (round_core_fetch_pc (positioned_core state))
 (machine_program_address program (positioned_source_index state)).
Definition positioned_terminal program state :=
 Nat.eqb (positioned_source_index state) (length (machine_program_code program)) &&
 Z.eqb (round_core_fetch_pc (positioned_core state)) (machine_program_exit program) &&
 machine_program_empty (positioned_core state).
Theorem positioned_cursorb_spec program state :
 positioned_cursorb program state = true <-> positioned_cursor program state.
Proof. unfold positioned_cursorb, positioned_cursor; rewrite andb_true_iff, Nat.leb_le, Z.eqb_eq; tauto. Qed.
Theorem positioned_terminal_spec program state : positioned_terminal program state = true <->
 positioned_source_index state = length (machine_program_code program) /\
 round_core_fetch_pc (positioned_core state) = machine_program_exit program /\
 machine_program_empty (positioned_core state) = true.
Proof. unfold positioned_terminal; rewrite !andb_true_iff, Nat.eqb_eq, Z.eqb_eq; tauto. Qed.
Theorem positioned_terminal_legacy program core :
 positioned_terminal program (positioned_legacy core) = machine_program_terminal program core.
Proof. reflexivity. Qed.
Theorem positioned_terminal_rename program f state :
 positioned_terminal program (positioned_rename f state) = positioned_terminal program state.
Proof.
 unfold positioned_terminal; cbn [positioned_rename positioned_source_index positioned_core round_rename_core round_core_fetch_pc].
 unfold machine_program_empty, machine_round_slot_list.
 cbn [round_rename_core round_core_slots round_rename_slots round_core_slot0 round_core_slot1 round_core_slot2].
 destruct (round_core_slot0 (round_core_slots (positioned_core state))),
 (round_core_slot1 (round_core_slots (positioned_core state))),
 (round_core_slot2 (round_core_slots (positioned_core state))); reflexivity.
Qed.

Lemma positioned_issue_pc program parameters core index issue :
 machine_program_admitted program = true ->
 index <= length (machine_program_code program) ->
 round_core_fetch_pc core = machine_program_address program index ->
 machine_round_prepare_issue (machine_program_model program parameters) core = RoundCoreSuccess issue ->
 (machine_round_issue_occurrence issue = None /\ machine_round_issue_next_pc issue = machine_program_address program index) \/
 (exists occurrence, machine_round_issue_occurrence issue = Some occurrence /\
 machine_round_issue_next_pc issue = machine_program_address program (S index) /\
 index < length (machine_program_code program)).
Proof.
 intros Hp Hb Hcursor.
 pose proof (machine_program_address_supported program index (round_core_next_issue core) Hp Hb) as Hpc.
 rewrite <- Hcursor in Hpc.
 unfold machine_round_prepare_issue; rewrite Hpc.
 cbn [machine_program_model round_core_model_image].
 destruct (machine_program_image program (round_core_fetch_pc core)) eqn:Himage.
 - destruct (machine_round_instruction (machine_program_model program parameters)
   (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))); [|discriminate].
   intro H; inversion H; subst; right; eexists; split; [reflexivity|]; split.
   + cbn [machine_round_issue_next_pc]. unfold machine_program_address in *; lia.
   + assert (index <> length (machine_program_code program)).
     { intro Heq; rewrite Hcursor, Heq, machine_program_exit_absent in Himage; discriminate. } lia.
 - intro H; inversion H; subst; left; split; [reflexivity|exact Hcursor].
Qed.

Lemma positioned_publication_count model core chosen issue first second third retirement :
 (match retirement with Some r => machine_round_retirement_event (machine_round_retired_event r) | None => True end) ->
 positioned_fetch_count (machine_round_prepared_events
 (machine_round_publish_preparation model core chosen issue first second third retirement)) =
 match machine_round_issue_occurrence issue with Some _ => 1 | None => 0 end.
Proof.
 destruct retirement as [[registers event]|]; [destruct event|]; simpl; try contradiction;
 destruct (machine_round_issue_occurrence issue); reflexivity.
Qed.
Theorem positioned_cursor_preserved program parameters state prepared :
 machine_program_admitted program = true -> positioned_cursor program state ->
 machine_prepare_round (machine_program_model program parameters) (positioned_core state) = RoundCoreSuccess prepared ->
 positioned_cursor program (positioned_publish state prepared).
Proof.
 intros Hp [Hb Hpc] Hprepare.
 destruct (machine_round_prepare_publication_valid _ _ _ Hprepare)
 as [chosen [issue [first [second [third [retirement [Hchosen [Hissue [Hpub Hretire]]]]]]]]].
 rewrite Hpub. unfold positioned_cursor, positioned_publish.
 cbn [positioned_source_index positioned_core].
 rewrite positioned_publication_count by exact Hretire.
 cbn [machine_round_publish_preparation machine_round_prepared_after round_core_fetch_pc].
 destruct chosen as [index|].
 - destruct (@positioned_issue_pc program parameters (positioned_core state) (positioned_source_index state) issue Hp Hb Hpc Hissue)
 as [[Hnone Hnext]|[occurrence [Hsome [Hnext Hbound]]]]; rewrite ?Hnone,?Hsome,Hnext.
   + rewrite Nat.add_0_r; auto.
   + replace (positioned_source_index state + 1) with (S (positioned_source_index state)) by lia; split; [lia|reflexivity].
 - inversion Hissue; subst; cbn; rewrite Nat.add_0_r; auto.
Qed.
Print Assumptions positioned_cursor_preserved.
Print Assumptions positioned_terminal_rename.
