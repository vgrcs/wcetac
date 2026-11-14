(* SPDX-License-Identifier: BSD-3-Clause
   Existing numeric buffers remain justified when memory tasks share the slots.
   Memory effects are performed at retirement, not encoded as numeric ALU work. *)
From Stdlib Require Import List Bool ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRetirement
 AssemblyOrderSemantics AssemblyMemoryCFG MachineRoundCore ComparisonRound CfgRound CfgBufferedEffects
 MemoryPipelineRound MemoryPipelineAdmission MemoryPipelineOperands.
Import ListNotations.
Lemma memory_non_numeric p parameters task :
 (match memory_cfg_image p (occurrence_address(round_core_task_occurrence task)) with
 |Some(MemoryCfgOrder(OrderBase _))=>false | _=>true end)=true ->
 machine_round_instruction(comparison_round_model(memory_pipeline_order_image p)parameters)(round_core_task_occurrence task)=None.
Proof.
 intro H; unfold machine_round_instruction,comparison_round_model,retirement_lookup; cbn [round_core_model_image].
 destruct(occurrence_pc(Some(round_core_task_occurrence task))); try reflexivity.
 unfold memory_pipeline_order_image; destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence task))) as [[ins|ins]|]; try reflexivity.
 destruct ins; discriminate || reflexivity.
Qed.
Lemma memory_other_numeric_buffer p parameters state core index slot output :
 memory_pipeline_other_slot p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index slot=RoundCoreSuccess output ->
 cfg_numeric_buffer(comparison_round_model(memory_pipeline_order_image p)parameters)(machine_round_output_slot output).
Proof.
 destruct slot as [reuse|task]; [intro H; inversion H; exact I|].
 unfold memory_pipeline_other_slot.
 destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence task))) as [[ins|ins]|] eqn:Hi; try discriminate.
 - destruct ins as [base|condition target].
   + destruct(memory_pipeline_keys(MemoryCfgOrder(OrderBase base))) as [keys|]; try discriminate.
     destruct(round_core_task_phase task) eqn:Hp; try discriminate;
     try(eapply cfg_numeric_base_buffer; unfold memory_pipeline_order_image; rewrite Hi; reflexivity).
     destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index && memory_pipeline_clear p core keys);
     intro H; inversion H; unfold cfg_numeric_buffer; simpl; intros instruction Hphase; [discriminate|rewrite Hp in Hphase; discriminate].
   + assert(Hnone:machine_round_instruction(comparison_round_model(memory_pipeline_order_image p)parameters)(round_core_task_occurrence task)=None).
     { apply memory_non_numeric; rewrite Hi; reflexivity. }
     unfold memory_pipeline_branch; destruct(round_core_task_phase task) eqn:Hp; try discriminate.
     * intro H; inversion H; intros instruction Hphase; discriminate.
     * destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index && memory_pipeline_flags_clear p (occurrence_number(round_core_task_occurrence task)) core).
       -- destruct(BranchControlEffects.branch_decode_effect _ _ _) as [[captured next]|]; try discriminate.
          intro H; inversion H; intros instruction Hphase; discriminate.
       -- intro H; inversion H; unfold cfg_numeric_buffer; simpl; intros instruction Hphase; rewrite Hp in Hphase; discriminate.
     * intro H; inversion H; unfold cfg_numeric_buffer; simpl; intros instruction _ Hlookup; rewrite Hnone in Hlookup; discriminate.
 - assert(Hnone:machine_round_instruction(comparison_round_model(memory_pipeline_order_image p)parameters)(round_core_task_occurrence task)=None).
   { apply memory_non_numeric; rewrite Hi; reflexivity. }
   destruct(memory_pipeline_keys(MemoryCfgAccess ins)) as [keys|]; try discriminate.
   destruct(round_core_task_phase task) eqn:Hp; try discriminate.
   + intro H; inversion H; intros instruction Hphase; discriminate.
   + destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index && memory_pipeline_clear p core keys);
     intro H; inversion H; unfold cfg_numeric_buffer; simpl; intros instruction Hphase; [discriminate|rewrite Hp in Hphase; discriminate].
   + intro H; inversion H; unfold cfg_numeric_buffer; simpl; intros instruction _ Hlookup; rewrite Hnone in Hlookup; discriminate.
Qed.
Lemma memory_slot_numeric_buffer p parameters state core retiring retired index slot output :
 memory_pipeline_slot p (comparison_round_model(memory_pipeline_order_image p)parameters) state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_numeric_buffer(comparison_round_model(memory_pipeline_order_image p)parameters)(machine_round_output_slot output).
Proof.
 unfold memory_pipeline_slot; destruct(machine_round_chosen retiring index); [intro H; inversion H; exact I|].
 apply memory_other_numeric_buffer.
Qed.
Lemma memory_issue_numeric_buffer p model core issue :
 memory_pipeline_issue p model core=RoundCoreSuccess issue -> cfg_numeric_buffer model (machine_round_issue_slot issue).
Proof.
 unfold memory_pipeline_issue; destruct(memory_cfg_image p (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct(occurrence_pc(Some(InstructionOccurrence(round_core_next_issue core)(round_core_fetch_pc core)))); try discriminate.
 destruct(memory_pipeline_supported m); try discriminate.
 destruct(CacheLRU.cache_hit (round_core_cache core)(round_core_fetch_pc core)); intro H; inversion H; intros instruction Hmem; discriminate.
Qed.
Theorem memory_prepare_numeric_buffers p parameters state core published prepared :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 cfg_numeric_buffers(comparison_round_model(memory_pipeline_order_image p)parameters)(machine_round_prepared_after prepared).
Proof.
 intro H; unfold memory_pipeline_prepare in H.
 match type of H with context[if ?guard then _ else _]=>destruct guard end; try discriminate.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct(memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index) as [[next retired]|]; try discriminate.
   eapply memory_assemble_slot_property; [exact I|apply memory_issue_numeric_buffer| |exact H].
   intros; eapply memory_slot_numeric_buffer; eauto.
 - eapply memory_assemble_slot_property; [exact I|apply memory_issue_numeric_buffer| |exact H].
   intros; eapply memory_slot_numeric_buffer; eauto.
Qed.
Theorem memory_prefix_numeric_buffers p parameters before after :
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 cfg_numeric_buffers(comparison_round_model(memory_pipeline_order_image p)parameters)(snd before) ->
 cfg_numeric_buffers(comparison_round_model(memory_pipeline_order_image p)parameters)(snd after).
Proof.
 intro H; induction H; auto.
 intros _; destruct H as [prepared [Hstep Hafter]]; rewrite Hafter; eapply memory_prepare_numeric_buffers; eauto.
Qed.
