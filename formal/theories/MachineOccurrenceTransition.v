(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Bool Arith ZArith.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineInstructions
 MachineRoundCore MachineRetirement MachineOccurrenceNames MachineOccurrenceArbitration.
Import ListNotations.
Set Implicit Arguments.

Lemma round_rename_read f occurrence file name :
 machine_read_concrete (Some (rename_occurrence f occurrence)) file name =
 machine_read_concrete (Some occurrence) file name.
Proof. unfold machine_read_concrete; now rewrite rename_preserves_pc. Qed.
Lemma round_rename_operand f occurrence file operand :
 machine_operand_concrete (Some (rename_occurrence f occurrence)) file operand =
 machine_operand_concrete (Some occurrence) file operand.
Proof. destruct operand; simpl; [apply round_rename_read|reflexivity]. Qed.
Theorem round_rename_eval f occurrence file instruction :
 machine_eval_concrete (Some (rename_occurrence f occurrence)) file instruction =
 machine_eval_concrete (Some occurrence) file instruction.
Proof. destruct instruction; simpl; now rewrite ?round_rename_read, ?round_rename_operand. Qed.
Definition round_rename_event f event := match event with
 | RoundFetchObservation occurrence hit => RoundFetchObservation (rename_occurrence f occurrence) hit
 | RoundRetireObservation occurrence pc cache => RoundRetireObservation (rename_occurrence f occurrence) pc cache end.
Definition round_rename_retirement f retirement := MachineRoundRetirement
 (machine_round_retired_registers retirement) (round_rename_event f (machine_round_retired_event retirement)).
Definition round_rename_output f output := MachineRoundSlotOutput
 (round_rename_slot f (machine_round_output_slot output))
 (option_map (round_rename_retirement f) (machine_round_output_retirement output)).
Definition round_rename_prepared f prepared := MachineRoundPrepared
 (round_rename_core f (machine_round_prepared_before prepared))
 (round_rename_core f (machine_round_prepared_after prepared))
 (machine_round_prepared_request prepared)
 (map (round_rename_event f) (machine_round_prepared_events prepared)).

Theorem round_rename_advance model f core chosen index slot :
 machine_round_advance_slot model (round_rename_core f core) chosen index (round_rename_slot f slot) =
 round_result_map (round_rename_output f) (machine_round_advance_slot model core chosen index slot).
Proof.
 destruct slot as [reuse|task]; [reflexivity|].
 unfold machine_round_advance_slot; cbn [round_rename_slot round_rename_task round_core_task_occurrence round_core_task_phase round_core_task_operands round_core_task_results round_core_task_cache round_core_task_sequential_pc].
 rewrite round_rename_instruction.
 destruct (machine_round_instruction model (round_core_task_occurrence task)); [|reflexivity].
 destruct (round_core_task_phase task).
 - reflexivity.
 - rewrite round_rename_dependencies.
   destruct (machine_round_chosen chosen index && machine_round_dependencies_clear model core m); [|reflexivity].
   unfold machine_round_task_decoded; cbn [round_rename_task round_core_task_occurrence]; rewrite round_rename_capture; reflexivity.
 - rewrite round_rename_eval.
   destruct (machine_eval_concrete (Some (round_core_task_occurrence task)) (round_core_task_operands task) m); reflexivity.
 - reflexivity.
Qed.

Theorem round_rename_retirements f first second third :
 machine_round_retirements (round_rename_output f first) (round_rename_output f second) (round_rename_output f third) =
 map (round_rename_retirement f) (machine_round_retirements first second third).
Proof.
 unfold machine_round_retirements; cbn [round_rename_output machine_round_output_retirement].
 destruct (machine_round_output_retirement first), (machine_round_output_retirement second),
 (machine_round_output_retirement third); reflexivity.
Qed.

Theorem round_rename_publish model f core chosen issue first second third retirement :
 f (S (round_core_next_issue core)) = S (f (round_core_next_issue core)) ->
 machine_round_publish_preparation model (round_rename_core f core) chosen
 (round_rename_issue f issue) (round_rename_output f first)
 (round_rename_output f second) (round_rename_output f third)
 (option_map (round_rename_retirement f) retirement) =
 round_rename_prepared f (machine_round_publish_preparation model core chosen issue first second third retirement).
Proof.
 intro Hfresh.
 unfold machine_round_publish_preparation, round_rename_prepared,
 round_rename_issue, round_rename_output, round_rename_retirement, round_rename_core;
 cbn; rewrite map_app.
 destruct (machine_round_issue_occurrence issue) as [occurrence|];
 destruct retirement as [retirement|]; cbn;
 destruct (machine_round_chosen chosen 0), (machine_round_chosen chosen 1),
 (machine_round_chosen chosen 2); cbn; try rewrite Hfresh; reflexivity.
Qed.

Theorem round_rename_prepare model f core :
 round_name_order f core ->
 f (S (round_core_next_issue core)) = S (f (round_core_next_issue core)) ->
 machine_round_prepare_valid model (round_rename_core f core) =
 round_result_map (round_rename_prepared f) (machine_round_prepare_valid model core).
Proof.
 intros Horder Hfresh.
 unfold machine_round_prepare_valid; cbn [round_rename_core round_core_slots].
 rewrite round_rename_decode by exact Horder.
 rewrite round_rename_reuse.
 rewrite round_rename_prepare_issue.
 cbn [round_rename_slots round_core_slot0 round_core_slot1 round_core_slot2].
 rewrite !round_rename_advance.
 destruct (machine_round_reuse_index (round_core_slots core)) as [index|];
 try destruct (machine_round_prepare_issue model core) as [issue|reason]; cbn [round_result_map]; try reflexivity.
 all: destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) 0 (round_core_slot0 (round_core_slots core))) as [first|reason0]; cbn [round_result_map]; try reflexivity.
 all: destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) 1 (round_core_slot1 (round_core_slots core))) as [second|reason1]; cbn [round_result_map]; try reflexivity.
 all: destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core)) 2 (round_core_slot2 (round_core_slots core))) as [third|reason2]; cbn [round_result_map]; try reflexivity.
 all: rewrite round_rename_retirements.
 all: destruct (machine_round_retirements first second third) as [|retired rest]; [|destruct rest]; cbn [map round_result_map]; try reflexivity.
 all: f_equal.
 all: first [exact (round_rename_publish model f core _ _ _ _ _ None Hfresh) | exact (round_rename_publish model f core _ _ _ _ _ (Some retired) Hfresh)].
Qed.
Print Assumptions round_rename_advance.
Print Assumptions round_rename_prepare.

Corollary round_extended_prepare model f core :
 round_name_order f core ->
 (forall n, In n (round_live_names core) -> (n < round_core_next_issue core)%nat) ->
 let extended := round_extend_names f (round_core_next_issue core) in
 machine_round_prepare_valid model (round_rename_core extended core) =
 round_result_map (round_rename_prepared extended) (machine_round_prepare_valid model core).
Proof.
 intros Horder Hbounded extended. apply round_rename_prepare.
 - intros i j Hi Hj Hlt. apply (round_extend_order Horder Hbounded); auto.
   + right; exact Hi.
   + right; exact Hj.
 - unfold extended. rewrite round_extend_fresh, round_extend_existing by apply Nat.le_refl.
   reflexivity.
Qed.
Print Assumptions round_extended_prepare.
