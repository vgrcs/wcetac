(* SPDX-License-Identifier: BSD-3-Clause
   Sequential fetch and control flush establish address ownership for mixed
   memory programs. No loop bound or producer-origin assumption is used. *)
From Stdlib Require Import List Bool ZArith Lia Relation_Operators Sorting.Permutation.
From WcetProof Require Import RegisterIdentity AssemblyOrderSemantics AssemblyValueSemantics AssemblyMemoryCFG MachineRoundCore
 ComparisonRound CfgRound BranchFlagDependencies MachineComparisonCommit
 CfgFreshness CfgLiveAccounting CfgLiveUniqueness CfgMachineCursor CfgSequentialCursor
 CfgRetirementProgress CfgFetchAddresses MemoryPipelineRound MemoryPipelineLive
 MemoryPipelineUnique MemoryPipelineSequential MemoryPipelineFreshness MemoryPipelineOperands
 MemoryPipelineRoundProgress.
Import ListNotations.
Theorem memory_unselected_preserves_addresses p model state core next retiring retired published prepared :
 cfg_address_invariant core ->
 memory_pipeline_assemble p model state core next retiring retired None=RoundCoreSuccess (published,prepared) ->
 cfg_address_invariant (machine_round_prepared_after prepared).
Proof.
 intros [Hunique Hbefore] Hstep.
 destruct (memory_assemble_sequential_balance _ _ _ _ _ _ _ _ _ Hstep) as [fresh [Hfetch Hbalance]].
 assert (Horigin:forall o,In o (branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))) ->
 In o (branch_pending_occurrences (round_core_slots core)) \/ In o (cfg_occurrence_list fresh)).
 { intros o Ho; apply in_app_iff. eapply Permutation_in; [apply Permutation_sym; exact Hbalance|].
   apply in_app_iff; right; exact Ho. }
 destruct Hfetch as [[Hnone Hsame]|[Hfresh Hnext]].
 - subst fresh; split.
   + intros a b Ha Hb Heq. apply Hunique; auto;
     first [destruct (Horigin a Ha) as [H|H]; [exact H|contradiction]|
            destruct (Horigin b Hb) as [H|H]; [exact H|contradiction]].
   + intros o Ho; rewrite Hsame; apply Hbefore.
     destruct (Horigin o Ho) as [H|H]; [exact H|contradiction].
 - subst fresh; split.
   + intros a b Ha Hb Heq.
     destruct (Horigin a Ha) as [Ha0|[Ha0|[]]];
     destruct (Horigin b Hb) as [Hb0|[Hb0|[]]].
     * apply Hunique; assumption.
     * subst b; specialize (Hbefore a Ha0); simpl in Heq; lia.
     * subst a; specialize (Hbefore b Hb0); simpl in Heq; lia.
     * congruence.
   + intros o Ho; rewrite Hnext.
     destruct (Horigin o Ho) as [Hold|[Hnew|[]]].
     * specialize (Hbefore o Hold); lia.
     * subst o; simpl; lia.
Qed.
Lemma memory_selected_wait_fetch_unchanged p model state core next index retired published prepared :
 memory_pipeline_assemble p model state core next None retired (Some index)=RoundCoreSuccess (published,prepared) ->
 round_core_fetch_pc (machine_round_prepared_after prepared)=round_core_fetch_pc core.
Proof.
 unfold memory_pipeline_assemble.
 destruct (memory_pipeline_slot p model (fst state) core None retired 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core None retired 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core None retired 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; reflexivity.
Qed.
Theorem memory_prepare_preserves_addresses p parameters state core published prepared :
 cfg_live_unique core -> cfg_address_invariant core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_address_invariant (machine_round_prepared_after prepared).
Proof.
 intros Hlive Haddresses Hstep.
 destruct (cfg_selected_control (memory_pipeline_order_image p) (fst state) core) as [selected|] eqn:Hselected.
 - destruct (cfg_selected_control_source _ _ _ _ Hselected) as [task [Hslot [Hbranch Hpc]]].
   destruct (memory_prepare_live_exact _ _ _ _ _ _ Hstep) as [fresh [_ Haccount]].
   destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [retiring|] eqn:Hretiring.
   + assert (Heq:selected=retiring) by (eapply memory_selected_retirement_same_slot; eauto).
     subst retiring; rewrite Hselected in Haccount.
     assert (Hempty:branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))=[]).
     { eapply cfg_accounting_selected_retired_empty; [exists task; exact Hslot|exact Haccount]. }
     split; [intros a b Ha|intros a Ha]; rewrite Hempty in Ha; contradiction.
   + rewrite Hselected in Haccount.
     assert (Hsingle:branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))=[round_core_task_occurrence task]).
     { eapply cfg_accounting_selected_wait_single; eauto. }
     assert (Hfetch:round_core_fetch_pc (machine_round_prepared_after prepared)=round_core_fetch_pc core).
     { unfold memory_pipeline_prepare in Hstep; rewrite Hselected,Hslot in Hstep.
       destruct (comparison_retirement_oldest task (round_core_slots core)); try discriminate.
       rewrite Hretiring in Hstep; eapply memory_selected_wait_fetch_unchanged; exact Hstep. }
     split.
     * intros a b Ha Hb Heq; rewrite Hsingle in Ha,Hb; destruct Ha as [<-|[]]; destruct Hb as [<-|[]]; reflexivity.
     * intros a Ha; rewrite Hsingle in Ha; destruct Ha as [<-|[]]; rewrite Hfetch.
       apply (proj2 Haddresses); apply branch_pending_active; eapply nth_error_In; exact Hslot.
 - unfold memory_pipeline_prepare in Hstep; rewrite Hselected in Hstep.
   destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
   + destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|]; try discriminate.
     eapply memory_unselected_preserves_addresses; eauto.
   + eapply memory_unselected_preserves_addresses; eauto.
Qed.
Theorem memory_initial_addresses model file entry :
 cfg_address_invariant (machine_round_initial model file entry).
Proof. split; [intros a b Ha|intros a Ha]; contradiction. Qed.
Theorem memory_prefix_addresses p parameters before after :
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 cfg_fresh (snd before) /\ cfg_live_unique (snd before) /\ cfg_address_invariant (snd before) ->
 cfg_fresh (snd after) /\ cfg_live_unique (snd after) /\ cfg_address_invariant (snd after).
Proof.
 intro Hrun; induction Hrun.
 - intros [Hfresh [Hunique Haddr]]; destruct H as [prepared [Hstep Hafter]]; rewrite Hafter.
   repeat split; try (eapply memory_prepare_fresh; eauto);
   try (eapply memory_prepare_preserves_live_uniqueness; eauto).
   all: apply (memory_prepare_preserves_addresses _ _ _ _ _ _ Hunique Haddr Hstep).
 - auto.
 - auto.
Qed.

Theorem memory_initialized_selection_safe p parameters model file entry state after :
 order_pc(fst state)=entry ->
 clos_refl_trans _ (memory_successful_step p parameters)
 (state,machine_round_initial model file entry) after ->
 cfg_control_selection_safe (memory_pipeline_order_image p) (fst(fst after)) (snd after).
Proof.
 intros Hentry Hrun.
 pose proof (memory_prefix_addresses _ _ _ _ Hrun
 (conj (cfg_initial_freshness _ _ _) (conj (cfg_initial_live_unique _ _ _) (memory_initial_addresses _ _ _)))) as [_ [_ [Haddresses _]]].
 apply cfg_distinct_addresses_make_selection_safe; [|exact Haddresses].
 exact (proj2 (proj2 (memory_cursor_invariant_prefix _ _ _ _ Hrun (memory_cursor_invariant_initial _ _ _ _ _ Hentry)))).
Qed.


(* Loader-facing contract. It constrains the independent program, not the
   certificate, and says nothing about which source locations are reachable. *)
Definition memory_supported_source_image p := forall address instruction,
 memory_cfg_image p address=Some instruction -> memory_pipeline_supported instruction=true /\
 exists pc,occurrence_pc(Some(InstructionOccurrence 0 address))=PcOperand pc.
Lemma memory_supported_image_fetch p core :
 memory_supported_source_image p -> memory_fetch_admitted p core.
Proof.
 intros Himage instruction Hi.
 destruct(Himage _ _ Hi) as [Had [pc Hpc]]. split; [exact Had|exists pc;exact Hpc].
Qed.

Theorem memory_initialized_update_progress p parameters model file entry zero signed unsigned memory after a outputs :
 memory_supported_source_image p ->
 clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState(LoopState entry file zero)signed unsigned,memory),machine_round_initial model file entry) after ->
 memory_cfg_admitted p a=true -> memory_cfg_gamma a (fst after) -> memory_cfg_outputs p a=Some outputs ->
 exists next prepared,memory_pipeline_prepare p parameters (fst after)(snd after)=RoundCoreSuccess(next,prepared).
Proof.
 intros Himage Hrun Had Hg Ho.
 eapply memory_prepare_progress.
 - exact(memory_prefix_sources _ _ _ _ Hrun (MemoryPipelineAdmission.memory_initial_sources _ _ _ _)).
 - apply memory_supported_image_fetch; exact Himage.
 - exact(MemoryPipelineOrder.memory_prefix_pipeline_order _ _ _ _ Hrun (CfgPipelineOrder.cfg_initial_pipeline_order _ _ _)).
 - exact(proj1(proj2(memory_prefix_addresses _ _ _ _ Hrun
   (conj(cfg_initial_freshness _ _ _)(conj(cfg_initial_live_unique _ _ _)(memory_initial_addresses _ _ _)))))).
 - eapply memory_initialized_selection_safe; [reflexivity|exact Hrun].
 - intros index task Hslot Hmem; eapply memory_initialized_retirement_progress; eauto.
Qed.
