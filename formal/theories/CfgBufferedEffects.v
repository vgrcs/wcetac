(* SPDX-License-Identifier: BSD-3-Clause
   Numeric buffers are justified by execution on the saved operands. This
   invariant is distinct from operand provenance: agreement with the current
   architectural state still requires the scheduling/dependency invariant. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity MachineInstructions AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound.
Import ListNotations.
Definition cfg_numeric_buffer model slot := match slot with
 | RoundReusable _ => True
 | RoundActive task => forall instruction,
   round_core_task_phase task = RoundMEM ->
   machine_round_instruction model (round_core_task_occurrence task) = Some instruction ->
   machine_eval_concrete (Some (round_core_task_occurrence task))
     (round_core_task_operands task) instruction = Some (round_core_task_results task)
 end.
Lemma cfg_numeric_advance_buffer model core decode index slot output :
 machine_round_advance_slot model core decode index slot = RoundCoreSuccess output ->
 cfg_numeric_buffer model (machine_round_output_slot output).
Proof.
 destruct slot as [reuse|task]; [intro H; inversion H; exact I|].
 unfold machine_round_advance_slot.
 destruct (machine_round_instruction model (round_core_task_occurrence task)) as [ins|] eqn:Hi; try discriminate.
 destruct (round_core_task_phase task) eqn:Hp.
 - intro H; inversion H; intros instruction Hphase; discriminate.
 - destruct (machine_round_chosen decode index && machine_round_dependencies_clear model core ins);
   intro H; inversion H; unfold cfg_numeric_buffer; simpl;
   intros instruction Hphase; [discriminate|rewrite Hp in Hphase; discriminate].
 - destruct (machine_eval_concrete (Some (round_core_task_occurrence task))
     (round_core_task_operands task) ins) as [results|] eqn:He; try discriminate.
   intro H; inversion H; unfold cfg_numeric_buffer; simpl.
   intros instruction _ Hlookup. rewrite Hi in Hlookup. inversion Hlookup; subst. exact He.
 - intro H; inversion H; exact I.
Qed.
Lemma cfg_numeric_comparison_buffer program parameters core decode index task keys output base r k :
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 order_comparison base=Some (r,k) ->
 comparison_round_comparison_stage program core decode index task keys=RoundCoreSuccess output ->
 cfg_numeric_buffer (comparison_round_model program parameters) (machine_round_output_slot output).
Proof.
 intros Hlookup Hcompare. unfold comparison_round_comparison_stage.
 destruct (round_core_task_phase task) eqn:Hp; try discriminate.
 - intro H; inversion H; intros instruction Hphase; discriminate.
 - destruct (machine_round_chosen decode index && comparison_round_clear program core keys);
   intro H; inversion H; unfold cfg_numeric_buffer; simpl;
   intros instruction Hphase; [discriminate|rewrite Hp in Hphase; discriminate].
 - intro H; inversion H; unfold cfg_numeric_buffer; simpl. intros instruction _ Hi.
   unfold machine_round_instruction,comparison_round_model in Hi; simpl in Hi.
   unfold MachineRetirement.retirement_lookup in Hi.
   destruct (occurrence_pc (Some (round_core_task_occurrence task))); try discriminate.
   rewrite Hlookup in Hi. destruct base; simpl in Hcompare,Hi; try discriminate.
Qed.
Lemma cfg_numeric_base_buffer program parameters core decode index task base output :
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_base_stage program (comparison_round_model program parameters) core decode index task base=RoundCoreSuccess output ->
 cfg_numeric_buffer (comparison_round_model program parameters) (machine_round_output_slot output).
Proof.
 intro Hlookup. unfold comparison_round_base_stage.
 destruct (comparison_round_keys (OrderBase base)) as [keys|]; try discriminate.
 destruct (order_comparison base) as [[r k]|] eqn:Hcompare.
 - eapply cfg_numeric_comparison_buffer; eauto.
 - destruct (round_core_task_phase task) eqn:Hp;
   try apply cfg_numeric_advance_buffer.
   destruct (machine_round_chosen decode index && comparison_round_clear program core keys);
   intro H; inversion H; unfold cfg_numeric_buffer; simpl;
   intros instruction Hphase; [discriminate|rewrite Hp in Hphase; discriminate].
Qed.
Lemma cfg_branch_no_numeric program parameters task condition target :
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBranch condition target) ->
 machine_round_instruction (comparison_round_model program parameters) (round_core_task_occurrence task)=None.
Proof.
 intro H. unfold machine_round_instruction,comparison_round_model,MachineRetirement.retirement_lookup; cbn [round_core_model_image].
 destruct (occurrence_pc (Some (round_core_task_occurrence task))); try reflexivity.
 rewrite H; reflexivity.
Qed.
Lemma cfg_branch_buffer program parameters state core decode index task output condition target :
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBranch condition target) ->
 cfg_branch_stage program state core decode index task=RoundCoreSuccess output ->
 cfg_numeric_buffer (comparison_round_model program parameters) (machine_round_output_slot output).
Proof.
 intro Hlookup. pose proof (cfg_branch_no_numeric program parameters task condition target Hlookup) as Hnone.
 unfold cfg_branch_stage. destruct (round_core_task_phase task) eqn:Hp; try discriminate.
 - intro H; inversion H; intros instruction Hphase; discriminate.
 - destruct (machine_round_chosen decode index && BranchFlagDependencies.branch_machine_flags_clear program
    (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)).
   + destruct (BranchControlEffects.branch_decode_effect program (round_core_task_occurrence task) state) as [[captured next]|]; try discriminate.
     intro H; inversion H; intros instruction Hphase; discriminate.
   + intro H; inversion H; unfold cfg_numeric_buffer; simpl. intros instruction Hphase.
     rewrite Hp in Hphase; discriminate.
 - intro H; inversion H; unfold cfg_numeric_buffer; simpl. intros instruction _ Hi.
   rewrite Hnone in Hi; discriminate.
Qed.
Lemma cfg_other_buffer program parameters core decode index slot output :
 comparison_round_other_slot program (comparison_round_model program parameters) core decode index slot=RoundCoreSuccess output ->
 cfg_numeric_buffer (comparison_round_model program parameters) (machine_round_output_slot output).
Proof.
 destruct slot as [reuse|task]; [intro H; inversion H; exact I|].
 unfold comparison_round_other_slot.
 destruct (program (occurrence_address (round_core_task_occurrence task))) as [[base|condition target]|] eqn:Hp; try discriminate.
 - destruct (comparison_round_base_stage program (comparison_round_model program parameters) core decode index task base) as [out|reason] eqn:Ho; try discriminate.
   destruct (machine_round_output_retirement out); try discriminate.
   intro H; inversion H; subst. eapply cfg_numeric_base_buffer; eauto.
 - destruct (round_core_task_phase task) eqn:Hphase; try discriminate.
   + intro H; inversion H; intros instruction Hmem; discriminate.
   + destruct (BranchFlagDependencies.branch_machine_flags_clear program
      (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)); try discriminate.
     intro H; inversion H; unfold cfg_numeric_buffer; simpl. intros instruction Hmem.
     rewrite Hphase in Hmem; discriminate.
Qed.
Theorem cfg_slot_numeric_buffer program parameters state core retiring retired index slot output :
 cfg_slot program (comparison_round_model program parameters) state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_numeric_buffer (comparison_round_model program parameters) (machine_round_output_slot output).
Proof.
 unfold cfg_slot. destruct (machine_round_chosen retiring index); [intro H; inversion H; exact I|].
 destruct slot as [reuse|task]; [intro H; inversion H; exact I|].
 destruct (cfg_is_branch program task) eqn:Hbranch.
 - unfold cfg_is_branch,CollectingBranchBoundary.branch_supported in Hbranch.
   destruct (program (occurrence_address (round_core_task_occurrence task))) as [[base|condition target]|] eqn:Hp; try discriminate.
   eapply cfg_branch_buffer; eauto.
 - apply cfg_other_buffer.
Qed.
Definition cfg_numeric_buffers model core := Forall (cfg_numeric_buffer model)
 (machine_round_slot_list (round_core_slots core)).
Lemma cfg_issue_buffer program model core issue :
 comparison_round_issue program model core=RoundCoreSuccess issue ->
 cfg_numeric_buffer model (machine_round_issue_slot issue).
Proof.
 unfold comparison_round_issue.
 destruct (program (round_core_fetch_pc core)) as [ins|]; [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (comparison_round_fetch_supported ins); try discriminate.
 destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core));
 intro H; inversion H; intros instruction Hmem; discriminate.
Qed.
Lemma cfg_publish_buffers model core chosen issue first second third retired :
 cfg_numeric_buffer model (machine_round_issue_slot issue) ->
 cfg_numeric_buffer model (machine_round_output_slot first) ->
 cfg_numeric_buffer model (machine_round_output_slot second) ->
 cfg_numeric_buffer model (machine_round_output_slot third) ->
 cfg_numeric_buffers model (machine_round_prepared_after
 (machine_round_publish_preparation model core chosen issue first second third retired)).
Proof.
 intros Hi H0 H1 H2. unfold cfg_numeric_buffers.
 cbn [machine_round_publish_preparation machine_round_prepared_after round_core_slots
 machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2].
 constructor; [destruct (machine_round_chosen chosen 0); assumption|].
 constructor; [destruct (machine_round_chosen chosen 1); assumption|].
 constructor; [destruct (machine_round_chosen chosen 2); assumption|constructor].
Qed.
Lemma cfg_finish_buffers model selected retiring next prepared :
 cfg_numeric_buffers model (machine_round_prepared_after prepared) ->
 cfg_numeric_buffers model (machine_round_prepared_after (cfg_control_finish selected retiring next prepared)).
Proof.
 destruct selected as [index|]; [|auto]. unfold cfg_numeric_buffers,cfg_control_finish,cfg_flush_slots; simpl.
 intro H; inversion H as [|? ? H0 Htail]; subst.
 inversion Htail as [|? ? H1 Htail2]; subst. inversion Htail2 as [|? ? H2 Htail3]; subst.
 destruct (Nat.eqb index 0), (Nat.eqb index 1), (Nat.eqb index 2); repeat constructor; auto.
Qed.
Theorem cfg_assemble_establishes_numeric_buffers program parameters state core next retiring retired selected published prepared :
 cfg_assemble program (comparison_round_model program parameters) state core next retiring retired selected = RoundCoreSuccess (published,prepared) ->
 cfg_numeric_buffers (comparison_round_model program parameters) (machine_round_prepared_after prepared).
Proof.
 unfold cfg_assemble.
 remember (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program (comparison_round_model program parameters) core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as issued eqn:Hi.
 destruct issued as [issue|reason]; try discriminate.
 assert (Hissue:cfg_numeric_buffer (comparison_round_model program parameters) (machine_round_issue_slot issue)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
   try (inversion Hi; exact I). eapply cfg_issue_buffer; eauto. }
 destruct (cfg_slot program (comparison_round_model program parameters) state core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate.
 destruct (cfg_slot program (comparison_round_model program parameters) state core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate.
 destruct (cfg_slot program (comparison_round_model program parameters) state core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst prepared published.
 apply cfg_finish_buffers. apply cfg_publish_buffers; auto.
 all: eapply cfg_slot_numeric_buffer; eassumption.
Qed.
Theorem cfg_prepare_establishes_numeric_buffers program parameters state core published prepared :
 cfg_prepare program parameters state core = RoundCoreSuccess (published,prepared) ->
 cfg_numeric_buffers (comparison_round_model program parameters) (machine_round_prepared_after prepared).
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
  match nth_error (machine_round_slot_list (round_core_slots core)) index with
  | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
  | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
   apply cfg_assemble_establishes_numeric_buffers.
 - apply cfg_assemble_establishes_numeric_buffers.
Qed.
Theorem cfg_initial_numeric_buffers model initial_model file entry :
 cfg_numeric_buffers model (machine_round_initial initial_model file entry).
Proof. repeat constructor. Qed.
From Stdlib Require Import Relation_Operators.
From WcetProof Require Import CfgFreshness.
Theorem cfg_prefix_numeric_buffers program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_numeric_buffers (comparison_round_model program parameters) (snd before) ->
 cfg_numeric_buffers (comparison_round_model program parameters) (snd after).
Proof.
 intro Hrun; induction Hrun.
 - intros _. destruct H as [prepared [Hstep Hafter]]. rewrite Hafter.
   eapply cfg_prepare_establishes_numeric_buffers; eauto.
 - auto.
 - auto.
Qed.
