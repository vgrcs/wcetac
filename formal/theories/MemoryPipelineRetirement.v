(* SPDX-License-Identifier: BSD-3-Clause
   Memory retirement readiness from preserved machine invariants and checked
   value/address coverage, without a supplied operand-agreement witness. *)
From Stdlib Require Import List ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyWordMemory AssemblyMemoryCFG MachineRoundCore ComparisonRound CfgPipelineOrder
 MemoryPipelineRound MemoryPipelineProgress MemoryPipelineOperands MemoryPipelineOrder MemoryPipelineSequential.
Import ListNotations.
Theorem memory_initialized_access_retirement_progress p parameters model file entry zero signed unsigned memory after index task ins a outputs :
 clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState(LoopState entry file zero)signed unsigned,memory),machine_round_initial model file entry) after ->
 memory_cfg_admitted p a=true -> memory_cfg_gamma a (fst after) -> memory_cfg_outputs p a=Some outputs ->
 nth_error(machine_round_slot_list(round_core_slots(snd after))) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence task))=Some(MemoryCfgAccess ins) ->
 word_memory_instruction_admitted ins=true ->
 exists next retired,memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters)
 (fst after)(snd after) index=Some(next,retired).
Proof.
 intros Hrun Had Hg Ho Hslot Hmem Hi Hsupported.
 assert(Hin:In(RoundActive task)(machine_round_slot_list(round_core_slots(snd after)))) by(eapply nth_error_In;exact Hslot).
 assert(Hpc:order_pc(fst(fst after))=occurrence_address(round_core_task_occurrence task)).
 { eapply memory_initialized_mem_pc; [reflexivity|exact Hrun|exact Hslot|exact Hmem]. }
 pose proof(memory_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)) as [_ [Horder [_ Hunique]]].
 eapply memory_access_retirement_progress; [exact Had|exact Hg|exact Ho|exact Hslot|exact Hmem| |exact Hpc| |].
 - eapply cfg_ordered_mem_oldest; eauto.
 - rewrite Hpc; exact Hi.
 - eapply memory_initialized_operand_agreement; [exact Hrun|exact Hin|right;exact Hmem|exact Hi|exact Hsupported].
Qed.
