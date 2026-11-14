(* SPDX-License-Identifier: BSD-3-Clause
   Branch targets remain tied to architectural flags across integrated rounds.
   Identity coherence and freshness are structural invariants, not schedules. *)
From Stdlib Require Import List Bool Arith ZArith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineComparisonCommit BranchControlEffects BranchFlagDependencies
 CollectingBranchBoundary ComparisonRound CfgRound CfgCollectingSound CfgOperandProtection
 CfgResourceSeparation CfgFreshness CfgOccurrenceOrigin CfgBranchDecision AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineResources
 MemoryPipelineAdmission MemoryPipelineFlags MemoryPipelineFreshness MemoryPipelineOperands.
Import ListNotations.
Definition memory_branch_decisions p state core := forall task,
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) ->
 cfg_is_branch (memory_pipeline_order_image p) task=true ->
 exists target, round_core_task_results task=[(R15,target)] /\
 branch_target_observation (memory_pipeline_order_image p) (round_core_task_occurrence task) state=Some target /\
 memory_pipeline_flags_clear p (occurrence_number (round_core_task_occurrence task)) core=true.
Lemma memory_slot_branch_decision p model state core retiring retired index slot output after :
 memory_branch_decisions p state core ->
 In slot (machine_round_slot_list (round_core_slots core)) ->
 memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after ->
 (round_core_task_phase after=RoundEX \/ round_core_task_phase after=RoundMEM) ->
 cfg_is_branch (memory_pipeline_order_image p) after=true ->
 In (round_core_task_occurrence after) (branch_pending_occurrences (round_core_slots core)) /\
 exists target, round_core_task_results after=[(R15,target)] /\
 branch_target_observation (memory_pipeline_order_image p) (round_core_task_occurrence after) state=Some target /\
 memory_pipeline_flags_clear p (occurrence_number (round_core_task_occurrence after)) core=true.
Proof.
 intros Hdecisions Hin Hstep Ho Hlate Hbranch.
 destruct (memory_slot_active_shape p model state core retiring retired index slot output after Hstep Ho)
 as [before [Hslot [Hocc _]]]. subst slot.
 split; [rewrite Hocc; apply branch_pending_active; exact Hin|].
 assert (Hb:cfg_is_branch (memory_pipeline_order_image p) before=true) by (unfold cfg_is_branch in *; now rewrite Hocc in Hbranch).
 unfold memory_pipeline_slot in Hstep. destruct (machine_round_chosen retiring index); [inversion Hstep; subst; discriminate|].
 unfold cfg_is_branch,branch_supported,memory_pipeline_order_image in Hb.
   destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence before))) as [[[base|condition target]|access]|] eqn:Hsource; try discriminate.
   unfold memory_pipeline_other_slot in Hstep; rewrite Hsource in Hstep; unfold memory_pipeline_branch in Hstep.
 destruct (round_core_task_phase before) eqn:Hphase.
 - inversion Hstep; subst output; simpl in Ho; inversion Ho; subst after. destruct Hlate; discriminate.
 - destruct (machine_round_chosen (machine_round_decode_index (round_core_slots core)) index &&
   memory_pipeline_flags_clear p (occurrence_number (round_core_task_occurrence before)) core) eqn:Hguard.
   + destruct (branch_decode_effect (memory_pipeline_order_image p) (round_core_task_occurrence before) state) as [[captured next]|] eqn:Heffect; try discriminate.
     inversion Hstep; subst output; simpl in Ho; inversion Ho; subst after.
     exists (order_pc next); split; [reflexivity|]. split.
     * eapply cfg_branch_decode_observation; exact Heffect.
     * apply andb_true_iff in Hguard as [_ Hclear]; exact Hclear.
   + inversion Hstep; subst output; simpl in Ho; inversion Ho; subst after. destruct Hlate; congruence.
 - inversion Hstep; subst output; simpl in Ho; inversion Ho; subst after.
   apply(Hdecisions before Hin (or_introl Hphase)). unfold cfg_is_branch,branch_supported,memory_pipeline_order_image; rewrite Hsource; reflexivity.
 - discriminate.
Qed.
Definition memory_branch_slot_valid p state core slot := match slot with
 | RoundReusable _=>True
 | RoundActive task=>
 (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) -> cfg_is_branch (memory_pipeline_order_image p) task=true ->
 exists target, round_core_task_results task=[(R15,target)] /\
 branch_target_observation (memory_pipeline_order_image p) (round_core_task_occurrence task) state=Some target /\
 memory_pipeline_flags_clear p (occurrence_number (round_core_task_occurrence task)) core=true end.
Lemma memory_issue_branch_valid p model core issue state after :
 memory_pipeline_issue p model core=RoundCoreSuccess issue ->
 memory_branch_slot_valid p state after (machine_round_issue_slot issue).
Proof.
 unfold memory_pipeline_issue.
 destruct (memory_cfg_image p (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (memory_pipeline_supported m); try discriminate.
 destruct (CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core));
 intro H; inversion H; intros [Hex|Hmem]; discriminate.
Qed.
Lemma memory_transfer_branch_slot p parameters state core published prepared retiring retired index slot output :
 cfg_fresh core -> cfg_identity_coherent core -> memory_branch_decisions p (fst state) core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 In slot (machine_round_slot_list (round_core_slots core)) ->
 memory_pipeline_slot p (comparison_round_model (memory_pipeline_order_image p) parameters) (fst state) core retiring retired index slot=RoundCoreSuccess output ->
 memory_branch_slot_valid p (fst published) (machine_round_prepared_after prepared) (machine_round_output_slot output).
Proof.
 intros Hfresh Hid Hdecisions Hstep Hin Hslot.
 destruct (machine_round_output_slot output) as [reuse|after] eqn:Ho; [exact I|].
 intros Hlate Hbranch.
 destruct (memory_slot_branch_decision p _ (fst state) core retiring retired index slot output after Hdecisions Hin Hslot Ho Hlate Hbranch)
 as [Hpending [target [Hresults [Htarget Hclear]]]].
 exists target; split; [exact Hresults|]. split.
 - rewrite <- Htarget. symmetry. apply branch_target_only_flags; [exact Hbranch|].
   eapply memory_prepare_preserves_branch_flags; eauto.
 - eapply memory_prepare_preserves_branch_gate; eauto using cfg_pending_fresh.
Qed.
Theorem memory_prepare_preserves_branch_decisions p parameters state core published prepared :
 cfg_fresh core -> cfg_identity_coherent core -> memory_branch_decisions p (fst state) core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 memory_branch_decisions p (fst published) (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hid Hdecisions Hfull.
 assert (Hslots:Forall (memory_branch_slot_valid p (fst published) (machine_round_prepared_after prepared))
 (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared)))).
 { pose proof Hfull as Hassemble. unfold memory_pipeline_prepare in Hassemble.
   destruct (match cfg_selected_control (memory_pipeline_order_image p) (fst state) core with None=>true | Some index=>
   match nth_error (machine_round_slot_list (round_core_slots core)) index with
   | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
   | _=>false end end); try discriminate.
   destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
   - destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
     eapply memory_assemble_slot_property; [exact I|intros; eapply memory_issue_branch_valid; eauto| |exact Hassemble].
     intros; eapply memory_transfer_branch_slot; eauto.
   - eapply memory_assemble_slot_property; [exact I|intros; eapply memory_issue_branch_valid; eauto| |exact Hassemble].
     intros; eapply memory_transfer_branch_slot; eauto. }
 intros task Hin. rewrite Forall_forall in Hslots. exact (Hslots _ Hin).
Qed.
Definition memory_branch_invariant p (s:memory_cfg_state * machine_round_core) :=
 cfg_fresh (snd s) /\ cfg_identity_coherent (snd s) /\ memory_branch_decisions p (fst(fst s)) (snd s).
Theorem memory_step_preserves_branch_invariant p parameters before after :
 memory_branch_invariant p before -> memory_successful_step p parameters before after ->
 memory_branch_invariant p after.
Proof.
 intros [Hfresh [Hid Hdecisions]] [prepared [Hstep Hafter]]. unfold memory_branch_invariant; rewrite Hafter.
 split; [eapply memory_prepare_fresh; eauto|]. split.
 - eapply memory_prepare_preserves_identity; eauto.
 - eapply memory_prepare_preserves_branch_decisions; eauto.
Qed.
Theorem memory_prefix_branch_invariant p parameters before after :
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 memory_branch_invariant p before -> memory_branch_invariant p after.
Proof.
 intro Hrun; induction Hrun.
 - intro Hinv; eapply memory_step_preserves_branch_invariant; eauto.
 - auto.
 - auto.
Qed.
Theorem memory_initialized_branch_invariant p model file entry zero signed unsigned memory :
 memory_branch_invariant p
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry).
Proof.
 split; [apply cfg_initial_freshness|]. split; [apply cfg_initial_identity|].
 intros task Hin; simpl in Hin; intuition discriminate.
Qed.
