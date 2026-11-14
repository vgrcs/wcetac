(* SPDX-License-Identifier: BSD-3-Clause
   Live instructions retain supported source identity and the fetched PC operand.
   This invariant is derived from issue and update rules, not assumed from a producer. *)
From Stdlib Require Import List Bool ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound CfgOccurrenceOrigin CfgResourceSeparation CfgFreshness.
Import ListNotations.
Definition cfg_task_admitted program task :=
 (exists instruction,
 program (occurrence_address (round_core_task_occurrence task))=Some instruction /\
 comparison_round_fetch_supported instruction=true) /\
 occurrence_pc (Some (round_core_task_occurrence task))=PcOperand (round_core_task_sequential_pc task).
Definition cfg_slot_source_admitted program slot := match slot with
 | RoundReusable _=>True | RoundActive task=>cfg_task_admitted program task end.
Definition cfg_sources_admitted program core :=
 Forall (cfg_slot_source_admitted program) (machine_round_slot_list (round_core_slots core)).
Lemma cfg_other_saved_pc program model core decode index before output after :
 comparison_round_other_slot program model core decode index (RoundActive before)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after ->
 round_core_task_sequential_pc after=round_core_task_sequential_pc before.
Proof.
 unfold comparison_round_other_slot,comparison_round_base_stage,comparison_round_comparison_stage,machine_round_advance_slot.
 intro H. repeat match goal with
 | H : context [match ?x with _ => _ end] |- _ => destruct x eqn:?; simpl in H; try discriminate
 end; repeat match goal with E : RoundCoreSuccess _ = RoundCoreSuccess _ |- _ => inversion E; clear E; subst end;
 intro Ho; inversion Ho; subst; reflexivity.
Qed.
Lemma cfg_branch_saved_pc program state core decode index before output after :
 cfg_branch_stage program state core decode index before=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after ->
 round_core_task_sequential_pc after=round_core_task_sequential_pc before.
Proof.
 unfold cfg_branch_stage. intro H.
 repeat match goal with H : context [match ?x with _ => _ end] |- _ => destruct x eqn:?; simpl in H; try discriminate end;
 inversion H; subst; intro Ho; inversion Ho; subst; reflexivity.
Qed.
Lemma cfg_slot_saved_pc program model state core retiring retired index before output after :
 cfg_slot program model state core retiring retired index (RoundActive before)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after ->
 round_core_task_sequential_pc after=round_core_task_sequential_pc before.
Proof.
 unfold cfg_slot. destruct (machine_round_chosen retiring index); [intro H; inversion H; discriminate|].
 destruct (cfg_is_branch program before); [apply cfg_branch_saved_pc|apply cfg_other_saved_pc].
Qed.
Lemma cfg_slot_preserves_source program model state core retiring retired index slot output :
 cfg_slot_source_admitted program slot ->
 cfg_slot program model state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_slot_source_admitted program (machine_round_output_slot output).
Proof.
 intros Hadmit Hstep. destruct (machine_round_output_slot output) as [reuse|after] eqn:Ho; [exact I|].
 destruct (cfg_slot_active_shape _ _ _ _ _ _ _ _ _ _ Hstep Ho) as [before [Hslot [Hocc _]]]. subst slot.
 pose proof (cfg_slot_saved_pc _ _ _ _ _ _ _ _ _ _ Hstep Ho) as Hpc.
 unfold cfg_slot_source_admitted,cfg_task_admitted in *; rewrite Hocc,Hpc; exact Hadmit.
Qed.
Lemma cfg_issue_source_admitted program model core issue :
 comparison_round_issue program model core=RoundCoreSuccess issue ->
 cfg_slot_source_admitted program (machine_round_issue_slot issue).
Proof.
 unfold comparison_round_issue.
 destruct (program (round_core_fetch_pc core)) as [instruction|] eqn:Hlookup.
 - destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))) eqn:Hpc; try discriminate.
   destruct (comparison_round_fetch_supported instruction) eqn:Hs; try discriminate.
   intro H; inversion H; subst. split; [exists instruction; auto|exact Hpc].
 - intro H; inversion H; exact I.
Qed.
Theorem cfg_assemble_preserves_sources program model state core next retiring retired selected published prepared :
 cfg_sources_admitted program core ->
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 cfg_sources_admitted program (machine_round_prepared_after prepared).
Proof.
 intro Hadmit. apply cfg_assemble_slot_property; [exact I|apply cfg_issue_source_admitted|].
 intros index slot output Hin Hstep. eapply cfg_slot_preserves_source; [|exact Hstep].
 unfold cfg_sources_admitted in Hadmit; rewrite Forall_forall in Hadmit; apply Hadmit; exact Hin.
Qed.
Theorem cfg_prepare_preserves_sources program parameters state core published prepared :
 cfg_sources_admitted program core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_sources_admitted program (machine_round_prepared_after prepared).
Proof.
 intro Hadmit. unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
   apply cfg_assemble_preserves_sources; exact Hadmit.
 - apply cfg_assemble_preserves_sources; exact Hadmit.
Qed.
Theorem cfg_initial_sources program model file entry : cfg_sources_admitted program (machine_round_initial model file entry).
Proof. repeat constructor. Qed.
Theorem cfg_prefix_sources program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_sources_admitted program (snd before) -> cfg_sources_admitted program (snd after).
Proof.
 intro Hrun; induction Hrun.
 - intro Hadmit; destruct H as [prepared [Hstep Hafter]]; rewrite Hafter.
   eapply cfg_prepare_preserves_sources; eauto.
 - auto.
 - auto.
Qed.
Theorem cfg_live_source program core index task :
 cfg_sources_admitted program core ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 cfg_task_admitted program task.
Proof.
 unfold cfg_sources_admitted; rewrite Forall_forall; intros H Hslot.
 apply (H (RoundActive task)); eapply nth_error_In; exact Hslot.
Qed.
Lemma cfg_supported_comparison_regular base r k :
 comparison_round_fetch_supported (OrderBase base)=true -> order_comparison base=Some (r,k) -> loop_regular r=true.
Proof.
 unfold comparison_round_fetch_supported,comparison_round_keys; intro H.
 destruct (order_comparison base) as [[s n]|] eqn:Hcmp; [|discriminate].
 destruct (loop_regular s) eqn:Hr; try discriminate. intro E; inversion E; subst; exact Hr.
Qed.
