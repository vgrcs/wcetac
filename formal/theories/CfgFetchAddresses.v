(* SPDX-License-Identifier: BSD-3-Clause
   Address ownership derived from sequential fetching and control flushing. *)
From Stdlib Require Import List Bool ZArith Lia Relation_Operators Sorting.Permutation.
From WcetProof Require Import RegisterIdentity AssemblyOrderSemantics MachineRoundCore
 ComparisonRound CfgRound BranchFlagDependencies MachineComparisonCommit
 CfgFreshness CfgLiveAccounting CfgLiveUniqueness CfgMachineCursor CfgSequentialCursor
 CfgRetirementProgress.
Import ListNotations.
Definition cfg_addresses_before_fetch core := forall occurrence,
 In occurrence (branch_pending_occurrences (round_core_slots core)) ->
 (occurrence_address occurrence < round_core_fetch_pc core)%Z.
Definition cfg_address_invariant core :=
 cfg_pending_address_unique core /\ cfg_addresses_before_fetch core.

Theorem cfg_unselected_preserves_addresses program model state core next retiring retired published prepared :
 cfg_address_invariant core ->
 cfg_assemble program model state core next retiring retired None=RoundCoreSuccess (published,prepared) ->
 cfg_address_invariant (machine_round_prepared_after prepared).
Proof.
 intros [Hunique Hbefore] Hstep.
 destruct (cfg_assemble_sequential_balance _ _ _ _ _ _ _ _ _ Hstep) as [fresh [Hfetch Hbalance]].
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
Lemma cfg_selected_wait_fetch_unchanged program model state core next index retired published prepared :
 cfg_assemble program model state core next None retired (Some index)=RoundCoreSuccess (published,prepared) ->
 round_core_fetch_pc (machine_round_prepared_after prepared)=round_core_fetch_pc core.
Proof.
 unfold cfg_assemble.
 destruct (cfg_slot program model state core None retired 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core None retired 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core None retired 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; reflexivity.
Qed.
Theorem cfg_prepare_preserves_addresses program parameters state core published prepared :
 cfg_live_unique core -> cfg_address_invariant core ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_address_invariant (machine_round_prepared_after prepared).
Proof.
 intros Hlive Haddresses Hstep.
 destruct (cfg_selected_control program state core) as [selected|] eqn:Hselected.
 - destruct (cfg_selected_control_source _ _ _ _ Hselected) as [task [Hslot [Hbranch Hpc]]].
   destruct (cfg_prepare_live_exact _ _ _ _ _ _ Hstep) as [fresh [_ Haccount]].
   destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [retiring|] eqn:Hretiring.
   + assert (Heq:selected=retiring) by (eapply cfg_selected_retirement_same_slot; eauto).
     subst retiring; rewrite Hselected in Haccount.
     assert (Hempty:branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))=[]).
     { eapply cfg_accounting_selected_retired_empty; [exists task; exact Hslot|exact Haccount]. }
     split; [intros a b Ha|intros a Ha]; rewrite Hempty in Ha; contradiction.
   + rewrite Hselected in Haccount.
     assert (Hsingle:branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))=[round_core_task_occurrence task]).
     { eapply cfg_accounting_selected_wait_single; eauto. }
     assert (Hfetch:round_core_fetch_pc (machine_round_prepared_after prepared)=round_core_fetch_pc core).
     { unfold cfg_prepare in Hstep; rewrite Hselected,Hslot in Hstep.
       destruct (comparison_retirement_oldest task (round_core_slots core)); try discriminate.
       rewrite Hretiring in Hstep; eapply cfg_selected_wait_fetch_unchanged; exact Hstep. }
     split.
     * intros a b Ha Hb Heq; rewrite Hsingle in Ha,Hb; destruct Ha as [<-|[]]; destruct Hb as [<-|[]]; reflexivity.
     * intros a Ha; rewrite Hsingle in Ha; destruct Ha as [<-|[]]; rewrite Hfetch.
       apply (proj2 Haddresses); apply branch_pending_active; eapply nth_error_In; exact Hslot.
 - unfold cfg_prepare in Hstep; rewrite Hselected in Hstep.
   destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
   + destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
     eapply cfg_unselected_preserves_addresses; eauto.
   + eapply cfg_unselected_preserves_addresses; eauto.
Qed.
Theorem cfg_initial_addresses model file entry :
 cfg_address_invariant (machine_round_initial model file entry).
Proof. split; [intros a b Ha|intros a Ha]; contradiction. Qed.
Theorem cfg_prefix_addresses program parameters before after :
 clos_refl_trans _ (cfg_successful_step program parameters) before after ->
 cfg_fresh (snd before) /\ cfg_live_unique (snd before) /\ cfg_address_invariant (snd before) ->
 cfg_fresh (snd after) /\ cfg_live_unique (snd after) /\ cfg_address_invariant (snd after).
Proof.
 intro Hrun; induction Hrun.
 - intros [Hfresh [Hunique Haddr]]; destruct H as [prepared [Hstep Hafter]]; rewrite Hafter.
   repeat split; try (eapply cfg_prepare_preserves_freshness; eauto);
   try (eapply cfg_prepare_preserves_live_uniqueness; eauto).
   all: apply (cfg_prepare_preserves_addresses _ _ _ _ _ _ Hunique Haddr Hstep).
 - auto.
 - auto.
Qed.

Theorem cfg_initialized_selection_safe program parameters model file entry state after :
 order_pc state=entry ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (state,machine_round_initial model file entry) after ->
 cfg_control_selection_safe program (fst after) (snd after).
Proof.
 intros Hentry Hrun.
 pose proof (cfg_prefix_addresses _ _ _ _ Hrun
 (conj (cfg_initial_freshness _ _ _) (conj (cfg_initial_live_unique _ _ _) (cfg_initial_addresses _ _ _)))) as [_ [_ [Haddresses _]]].
 apply cfg_distinct_addresses_make_selection_safe; [|exact Haddresses].
 exact (proj2 (proj2 (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ Hentry)))).
Qed.

(* This is an independent source-image premise, to be discharged by loading
   validation. Missing instructions require no PC operand, including at exits. *)
Definition cfg_supported_source_image program := forall address instruction,
 program address=Some instruction -> comparison_round_fetch_supported instruction=true /\
 exists pc,occurrence_pc (Some (InstructionOccurrence 0 address))=PcOperand pc.
Lemma cfg_supported_image_fetch program core :
 cfg_supported_source_image program -> cfg_fetch_admitted program core.
Proof.
 intros Himage instruction Hlookup.
 destruct (Himage _ _ Hlookup) as [Hsupported [pc Hpc]]. split; [exact Hsupported|].
 exists pc; exact Hpc.
Qed.

From WcetProof Require Import AssemblyValueSemantics CfgTaskAdmission CfgResourceSeparation
 CfgBufferedEffects CfgPipelineOrder CfgBranchDecision.
Theorem cfg_initialized_update_progress program parameters model file entry zero signed unsigned after :
 cfg_supported_source_image program ->
 clos_refl_trans _ (cfg_successful_step program parameters)
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) after ->
 exists next prepared,cfg_prepare program parameters (fst after) (snd after)=RoundCoreSuccess (next,prepared).
Proof.
 intros Himage Hrun. apply cfg_prepare_progress.
 - eapply cfg_prefix_sources; [exact Hrun|apply cfg_initial_sources].
 - destruct after as [state core]; simpl in *.
   eapply cfg_prefix_base_operand_invariant; [exact Hrun|apply cfg_initialized_base_operand_invariant].
 - eapply cfg_prefix_numeric_buffers; [exact Hrun|apply cfg_initial_numeric_buffers].
 - eapply cfg_prefix_pipeline_order; [exact Hrun|apply cfg_initial_pipeline_order].
 - exact (proj2 (proj2 (cfg_cursor_invariant_prefix _ _ _ _ Hrun (cfg_cursor_invariant_initial _ _ _ _ _ eq_refl)))).
 - exact (proj2 (proj2 (cfg_prefix_branch_invariant _ _ _ _ Hrun (cfg_initialized_branch_invariant _ _ _ _ _ _ _)))).
 - exact (proj1 (proj2 (cfg_prefix_addresses _ _ _ _ Hrun
   (conj (cfg_initial_freshness _ _ _) (conj (cfg_initial_live_unique _ _ _) (cfg_initial_addresses _ _ _)))))).
 - apply cfg_supported_image_fetch; exact Himage.
 - eapply cfg_initialized_selection_safe; [reflexivity|exact Hrun].
Qed.
