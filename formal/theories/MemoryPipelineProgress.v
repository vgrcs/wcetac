(* SPDX-License-Identifier: BSD-3-Clause
   Progress premises for the memory extension. Local progress does not obtain
   traversal bounds from invariant stabilization. Preservation of operand and
   ordering premises is a separate machine obligation. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRoundCore
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues AssemblyWordMemory AssemblyMemoryCFG
 MemoryPipelineEffects MemoryPipelineRound ComparisonRound MachineComparisonCommit
 CfgStageProgress CfgTaskAdmission CollectingBranchBoundary BranchControlEffects.
Import ListNotations.
Definition memory_pipeline_task_admitted p task :=
 (exists ins,memory_cfg_image p (occurrence_address(round_core_task_occurrence task))=Some ins /\
 memory_pipeline_supported ins=true) /\
 occurrence_pc(Some(round_core_task_occurrence task))=PcOperand(round_core_task_sequential_pc task).
Lemma memory_pipeline_operands_agree_complete ins snapshot state :
 memory_operand_agreement ins snapshot state -> memory_pipeline_operands_agree ins snapshot state=true.
Proof.
 intro H; unfold memory_pipeline_operands_agree; apply forallb_forall.
 intros r Hr; apply Z.eqb_eq; apply H; exact Hr.
Qed.
Theorem memory_access_retirement_progress p model a state core index task ins outputs :
 memory_cfg_admitted p a=true -> memory_cfg_gamma a state -> memory_cfg_outputs p a=Some outputs ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 order_pc(fst state)=occurrence_address(round_core_task_occurrence task) ->
 memory_cfg_image p (order_pc(fst state))=Some(MemoryCfgAccess ins) ->
 memory_operand_agreement ins (round_core_task_operands task)(fst state) ->
 exists next retired,memory_pipeline_retirement p model state core index=Some(next,retired).
Proof.
 intros Had Hg Ho Hslot Hphase Hold Hpc Hi Hagree.
 destruct(memory_cfg_outputs_progress _ _ _ _ Had Ho Hg) as [[Hmissing _]|[next Hnext]]; [congruence|].
 unfold memory_cfg_next in Hnext; rewrite Hi in Hnext.
 unfold memory_pipeline_retirement; rewrite Hslot,Hphase,Hold,<-Hpc,Z.eqb_refl; cbn [machine_round_phase_eqb andb].
 setoid_rewrite Hi. setoid_rewrite(memory_pipeline_operands_agree_complete _ _ _ Hagree).
 setoid_rewrite(memory_buffered_architectural _ _ _ _ _ Hagree). setoid_rewrite Hnext.
 destruct next as [s memory]; eexists; eexists; reflexivity.
Qed.
Theorem memory_pipeline_nonmem_progress p parameters state core index task :
 memory_pipeline_task_admitted p task -> round_core_task_phase task<>RoundMEM ->
 exists output,memory_pipeline_other_slot p (comparison_round_model(memory_pipeline_order_image p) parameters)
 state core index (RoundActive task)=RoundCoreSuccess output /\ machine_round_output_retirement output=None.
Proof.
 intros [[ins [Hi Had]] Hpc] Hphase.
 unfold memory_pipeline_other_slot; rewrite Hi.
 destruct ins as [[ordinary|condition target]|access].
 - cbn [memory_pipeline_keys].
   change(comparison_round_fetch_supported(OrderBase ordinary)=true) in Had.
   pose proof Had as Hkeys. unfold comparison_round_fetch_supported in Hkeys.
   destruct(comparison_round_keys(OrderBase ordinary)) as [keys|] eqn:Hk; try discriminate.
   destruct(round_core_task_phase task) eqn:Hph; try contradiction.
   + eapply cfg_base_nonmem_progress; eauto; try congruence.
     unfold memory_pipeline_order_image; rewrite Hi; reflexivity.
   + eexists; split; reflexivity.
   + eapply cfg_base_nonmem_progress; eauto; try congruence.
     unfold memory_pipeline_order_image; rewrite Hi; reflexivity.
 - unfold memory_pipeline_branch.
   destruct(round_core_task_phase task) eqn:Hph; try contradiction.
   + eexists; split; reflexivity.
   + destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index &&
     memory_pipeline_flags_clear p (occurrence_number(round_core_task_occurrence task)) core).
     * assert(Hsource:memory_pipeline_order_image p (occurrence_address(round_core_task_occurrence task))=Some(OrderBranch condition target)).
       { unfold memory_pipeline_order_image; rewrite Hi; reflexivity. }
       assert(Hfall:(0<=occurrence_address(round_core_task_occurrence task)+4)%Z).
       { eapply cfg_admitted_fallthrough with (program:=memory_pipeline_order_image p).
         split; [exists(OrderBranch condition target); split; [exact Hsource|exact Had]|exact Hpc]. }
       change(Z.leb 0 target=true) in Had; apply Z.leb_le in Had.
       destruct(@branch_decode_effect_progress (memory_pipeline_order_image p)(round_core_task_occurrence task) state condition target
         Hsource Hfall Had) as [captured [next Hnext]].
       rewrite Hnext; eexists; split; reflexivity.
     * eexists; split; reflexivity.
   + eexists; split; reflexivity.
 - cbn [memory_pipeline_keys]. change(word_memory_instruction_admitted access=true) in Had; rewrite Had.
   destruct(round_core_task_phase task); try contradiction; eexists; split; reflexivity.
Qed.
