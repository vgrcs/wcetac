(* SPDX-License-Identifier: BSD-3-Clause
   Mixed-round progress adapters. Fetch admission and retirement readiness are
   explicit obligations; these lemmas do not assert termination. *)
From Stdlib Require Import List Bool ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity AssemblyOrderSemantics AssemblyMemoryCFG
 MachineRoundCore ComparisonRound MachineComparisonCommit BranchControlEffects
 BranchFlagDependencies CollectingBranchBoundary CfgRound CfgBranchDecision CfgPipelineOrder CfgRetirementProgress
 MemoryPipelineRound MemoryPipelineProgress MemoryPipelineAdmission MemoryPipelineBranches MemoryPipelineOperands
 MemoryPipelineOrder MemoryPipelineSequential AssemblyValueSemantics
 CfgLocalRetirement CfgResourceSeparation CfgTaskAdmission CfgBufferedEffects MemoryPipelineResources MemoryPipelineBuffers.
Import ListNotations.

Theorem memory_branch_retirement_progress p model state core index task :
 memory_branch_decisions p (fst state) core ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM -> cfg_is_branch(memory_pipeline_order_image p) task=true ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 order_pc(fst state)=occurrence_address(round_core_task_occurrence task) ->
 exists next retired,memory_pipeline_retirement p model state core index=Some(next,retired).
Proof.
 intros Hdecisions Hslot Hphase Hbranch Hold Hpc.
 assert(Hin:In(RoundActive task)(machine_round_slot_list(round_core_slots core))) by(eapply nth_error_In;exact Hslot).
 destruct(Hdecisions task Hin (or_intror Hphase) Hbranch) as [target [Hresults [Htarget Hclear]]].
 unfold branch_target_observation in Htarget. rewrite(cfg_branch_capture_current _ _ Hpc) in Htarget.
 destruct(order_next(memory_pipeline_order_image p)(fst state)) as [next|] eqn:Hnext; try discriminate.
 inversion Htarget as [Htargetpc].
 unfold cfg_is_branch,branch_supported,memory_pipeline_order_image in Hbranch.
 destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence task))) as [[[base|condition destination]|access]|] eqn:Hi; try discriminate.
 unfold memory_pipeline_retirement; rewrite Hslot,Hphase,Hold,Hpc,Z.eqb_refl; simpl.
 rewrite Hi. unfold cfg_retirement; rewrite Hslot,Hphase,Hold,Hpc,Z.eqb_refl; simpl.
 assert(Hlookup:memory_pipeline_order_image p (occurrence_address(round_core_task_occurrence task))=Some(OrderBranch condition destination)).
 { unfold memory_pipeline_order_image; rewrite Hi; reflexivity. }
 rewrite Hlookup,Hnext,Hresults,Htargetpc,Z.eqb_refl. eexists; eexists; reflexivity.
Qed.

Definition memory_fetch_admitted p core := forall instruction,
 memory_cfg_image p (round_core_fetch_pc core)=Some instruction ->
 memory_pipeline_supported instruction=true /\
 exists pc,occurrence_pc(Some(InstructionOccurrence(round_core_next_issue core)(round_core_fetch_pc core)))=PcOperand pc.
Lemma memory_issue_progress p model core :
 memory_fetch_admitted p core ->
 exists issue,memory_pipeline_issue p model core=RoundCoreSuccess issue.
Proof.
 intro Hfetch; unfold memory_pipeline_issue.
 destruct(memory_cfg_image p (round_core_fetch_pc core)) as [ins|] eqn:Hi; [|eexists;reflexivity].
 destruct(Hfetch ins Hi) as [Had [pc Hpc]]. rewrite Hpc,Had.
 destruct(CacheLRU.cache_hit (round_core_cache core)(round_core_fetch_pc core)); eexists; reflexivity.
Qed.
Lemma memory_slot_progress_with_retirement p parameters state core retiring retired index slot :
 memory_sources p core ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some slot ->
 (forall task,slot=RoundActive task -> round_core_task_phase task=RoundMEM -> machine_round_chosen retiring index=true) ->
 exists output,memory_pipeline_slot p (comparison_round_model(memory_pipeline_order_image p)parameters)
 state core retiring retired index slot=RoundCoreSuccess output.
Proof.
 intros Hsources Hslot Hmem.
 destruct(machine_round_chosen retiring index) eqn:Hchosen.
 - unfold memory_pipeline_slot; rewrite Hchosen; eexists; reflexivity.
 - destruct slot as [reuse|task].
   + unfold memory_pipeline_slot,memory_pipeline_other_slot; rewrite Hchosen; eexists; reflexivity.
   + assert(Hnot:round_core_task_phase task<>RoundMEM) by(intro H;specialize(Hmem task eq_refl H);congruence).
     unfold memory_sources in Hsources; rewrite Forall_forall in Hsources.
     pose proof(Hsources _ (nth_error_In _ _ Hslot)) as Had.
     destruct(memory_pipeline_nonmem_progress p parameters state core index task Had Hnot) as [output [Ho _]].
     exists output; unfold memory_pipeline_slot; rewrite Hchosen; exact Ho.
Qed.
Theorem memory_assemble_progress p parameters state core next retiring retired selected :
 memory_sources p core -> memory_fetch_admitted p core ->
 (forall index task,nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM -> machine_round_chosen retiring index=true) ->
 exists prepared,memory_pipeline_assemble p (comparison_round_model(memory_pipeline_order_image p)parameters)
 state core next retiring retired selected=RoundCoreSuccess(next,prepared).
Proof.
 intros Hsources Hfetch Hmem.
 assert(Hslots:forall index slot,nth_error(machine_round_slot_list(round_core_slots core)) index=Some slot ->
 exists output,memory_pipeline_slot p (comparison_round_model(memory_pipeline_order_image p)parameters)
 (fst state) core retiring retired index slot=RoundCoreSuccess output).
 { intros index slot Hslot; eapply memory_slot_progress_with_retirement; eauto.
   intros task Heq Hp; subst slot; eapply Hmem; eauto. }
 destruct(Hslots 0%nat (round_core_slot0(round_core_slots core)) eq_refl) as [first Hfirst].
 destruct(Hslots 1%nat (round_core_slot1(round_core_slots core)) eq_refl) as [second Hsecond].
 destruct(Hslots 2%nat (round_core_slot2(round_core_slots core)) eq_refl) as [third Hthird].
 destruct(memory_issue_progress p (comparison_round_model(memory_pipeline_order_image p)parameters) core Hfetch) as [issue Hissue].
 unfold memory_pipeline_assemble; rewrite Hfirst,Hsecond,Hthird.
 destruct selected; destruct(machine_round_reuse_index(round_core_slots core)); try rewrite Hissue; eexists; reflexivity.
Qed.

(* Complete round existence separates reusable arbitration from instruction
   readiness. The latter must be discharged for each admitted instruction. *)
Theorem memory_prepare_progress p parameters state core :
 memory_sources p core -> memory_fetch_admitted p core ->
 cfg_pipeline_order_invariant core -> CfgLiveUniqueness.cfg_live_unique core ->
 cfg_control_selection_safe(memory_pipeline_order_image p)(fst state) core ->
 (forall index task,nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM -> exists next retired,
 memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters)
 state core index=Some(next,retired)) ->
 exists next prepared,memory_pipeline_prepare p parameters state core=RoundCoreSuccess(next,prepared).
Proof.
 intros Hsources Hfetch Horder Hunique Hcontrol Hready.
 assert(Hsafe:match cfg_selected_control(memory_pipeline_order_image p)(fst state) core with
 |None=>true |Some index=>match nth_error(machine_round_slot_list(round_core_slots core)) index with
 |Some(RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)|_=>false end end=true).
 { destruct(cfg_selected_control(memory_pipeline_order_image p)(fst state) core) as [index|] eqn:Hs; [|reflexivity].
   destruct(Hcontrol _ Hs) as [task [Hslot Hold]]. rewrite Hslot; exact Hold. }
 assert(Hcover:forall index task,nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 machine_round_chosen(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) index=true).
 { apply cfg_mem_selector_covers; [exact Hunique|exact(proj2(proj2(proj2 Horder)))]. }
 unfold memory_pipeline_prepare; rewrite Hsafe.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|] eqn:Hfind.
 - destruct(cfg_find_some _ _ _ _ Hfind) as [offset [slot [Heq [Hslot Hmem]]]].
   simpl in Heq; subst offset. destruct slot as [reuse|task]; [discriminate|].
   unfold cfg_mem in Hmem; destruct(round_core_task_phase task) eqn:Hp; try discriminate.
   destruct(Hready _ _ Hslot Hp) as [next [retired Hr]]. rewrite Hr.
   destruct(memory_assemble_progress p parameters state core next (Some index)(Some retired)
   (cfg_selected_control(memory_pipeline_order_image p)(fst state)core) Hsources Hfetch Hcover) as [prepared Hprepared].
   exists next,prepared; exact Hprepared.
 - destruct(memory_assemble_progress p parameters state core state None None
   (cfg_selected_control(memory_pipeline_order_image p)(fst state)core) Hsources Hfetch Hcover) as [prepared Hprepared].
   exists state,prepared; exact Hprepared.
Qed.

Theorem memory_initialized_branch_retirement_progress p parameters model file entry zero signed unsigned memory after index task :
 clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState(LoopState entry file zero)signed unsigned,memory),machine_round_initial model file entry) after ->
 nth_error(machine_round_slot_list(round_core_slots(snd after))) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM -> cfg_is_branch(memory_pipeline_order_image p) task=true ->
 exists next retired,memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters)
 (fst after)(snd after) index=Some(next,retired).
Proof.
 intros Hrun Hslot Hmem Hbranch.
 pose proof(memory_prefix_branch_invariant _ _ _ _ Hrun
 (memory_initialized_branch_invariant p model file entry zero signed unsigned memory)) as [_ [_ Hdecisions]].
 pose proof(memory_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)) as [_ [Horder [_ Hunique]]].
 eapply memory_branch_retirement_progress; [exact Hdecisions|exact Hslot|exact Hmem|exact Hbranch| |].
 - eapply cfg_ordered_mem_oldest; eauto. eapply nth_error_In; exact Hslot.
 - eapply memory_initialized_mem_pc; [reflexivity|exact Hrun|exact Hslot|exact Hmem].
Qed.

Lemma memory_base_operands p core :
 memory_operands_current p core -> cfg_base_operands_current(memory_pipeline_order_image p) core.
Proof.
 intros H task base keys Hin Hphase Hi Hkeys key Hkey Hgp.
 unfold memory_pipeline_order_image in Hi.
 destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence task))) as [[ins|access]|] eqn:Hs; try discriminate.
 inversion Hi; subst ins.
 eapply H; [exact Hin|exact Hphase|exact Hs|reflexivity|exact Hkeys|exact Hkey|exact Hgp].
Qed.
Lemma memory_ordinary_task_admitted p task ins :
 memory_pipeline_task_admitted p task ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence task))=Some(MemoryCfgOrder ins) ->
 cfg_task_admitted(memory_pipeline_order_image p) task.
Proof.
 intros [[instruction [Hi Had]] Hpc] Hsource. rewrite Hsource in Hi; inversion Hi; subst instruction.
 split; [exists ins; split; [unfold memory_pipeline_order_image; rewrite Hsource; reflexivity|exact Had]|exact Hpc].
Qed.
Theorem memory_ordinary_retirement_ready p parameters state core index task base :
 memory_pipeline_task_admitted p task -> memory_operand_invariant p (state,core) ->
 cfg_numeric_buffers(comparison_round_model(memory_pipeline_order_image p)parameters) core ->
 cfg_pipeline_order_invariant core -> CfgMachineCursor.cfg_machine_cursor(memory_pipeline_order_image p)(fst state)core ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence task))=Some(MemoryCfgOrder(OrderBase base)) ->
 exists next retired,memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters)
 state core index=Some(next,retired).
Proof.
 intros Had [Hcoherent [Hsep Hoperands]] Hbuffers Horder Hcursor Hslot Hmem Hi.
 pose proof(memory_ordinary_task_admitted _ _ _ Had Hi) as Htask.
 pose proof(memory_base_operands _ _ Hoperands) as Hbase.
 assert(Hlookup:memory_pipeline_order_image p (occurrence_address(round_core_task_occurrence task))=Some(OrderBase base)).
 { unfold memory_pipeline_order_image; rewrite Hi; reflexivity. }
 assert(Hretire:exists next retired,cfg_retirement(memory_pipeline_order_image p)
 (comparison_round_model(memory_pipeline_order_image p)parameters)(fst state)core index=Some(next,retired)).
 { destruct(order_comparison base) as [[r k]|] eqn:Hcmp.
   - eapply cfg_comparison_retirement_ready_local; eauto.
   - destruct Htask as [[ins [Hsource Hsupported]] Hsaved]. rewrite Hlookup in Hsource; inversion Hsource; subst ins.
     assert(Hnumeric:exists numeric,comparison_round_numeric(OrderBase base)=Some numeric).
     { unfold comparison_round_fetch_supported,comparison_round_keys in Hsupported; rewrite Hcmp in Hsupported.
       destruct(comparison_round_numeric(OrderBase base)); simpl in Hsupported; try discriminate; eauto. }
     destruct Hnumeric as [numeric Hnumeric]. eapply cfg_numeric_retirement_ready_local; eauto.
     split; [exists(OrderBase base); auto|exact Hsaved]. }
 destruct Hretire as [next [retired Hr]].
 assert(Hin:In(RoundActive task)(machine_round_slot_list(round_core_slots core))) by(eapply nth_error_In;exact Hslot).
 pose proof(CfgMachineCursor.cfg_cursor_mem_address _ _ _ _ Hcursor Horder Hin Hmem) as Hpc.
 destruct Horder as [_ [Hordered [_ Hunique]]].
 pose proof(cfg_ordered_mem_oldest _ _ Hordered Hunique Hin Hmem) as Hold.
 unfold memory_pipeline_retirement; rewrite Hslot,Hmem,Hold; cbn [machine_round_phase_eqb andb].
 setoid_rewrite Hpc. rewrite Z.eqb_refl. setoid_rewrite Hpc. rewrite Hi. setoid_rewrite Hr. eexists; eexists; reflexivity.
Qed.

Theorem memory_supported_retirement_ready p parameters a state core outputs index task :
 memory_cfg_admitted p a=true -> memory_cfg_gamma a state -> memory_cfg_outputs p a=Some outputs ->
 memory_sources p core -> memory_operand_invariant p (state,core) ->
 cfg_numeric_buffers(comparison_round_model(memory_pipeline_order_image p)parameters) core ->
 cfg_pipeline_order_invariant core -> CfgMachineCursor.cfg_machine_cursor(memory_pipeline_order_image p)(fst state)core ->
 memory_branch_decisions p (fst state) core ->
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 exists next retired,memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters)
 state core index=Some(next,retired).
Proof.
 intros Had Hg Ho Hsources Hoperands Hbuffers Horder Hcursor Hbranches Hslot Hmem.
 assert(Hin:In(RoundActive task)(machine_round_slot_list(round_core_slots core))) by(eapply nth_error_In;exact Hslot).
 unfold memory_sources in Hsources; rewrite Forall_forall in Hsources.
 pose proof(Hsources _ Hin) as Htask.
 destruct Htask as [[ins [Hi Hsupported]] Hsaved].
 assert(Htask:memory_pipeline_task_admitted p task) by(split;[exists ins;auto|exact Hsaved]).
 pose proof(CfgMachineCursor.cfg_cursor_mem_address _ _ _ _ Hcursor Horder Hin Hmem) as Hpc.
 assert(Hold:comparison_retirement_oldest task(round_core_slots core)=true).
 { destruct Horder as [_ [Hordered [_ Hunique]]]; eapply cfg_ordered_mem_oldest; eauto. }
 destruct ins as [[base|condition target]|access].
 - eapply memory_ordinary_retirement_ready; eauto.
 - eapply memory_branch_retirement_progress; eauto.
   unfold cfg_is_branch,branch_supported,memory_pipeline_order_image; rewrite Hi; reflexivity.
 - eapply memory_access_retirement_progress; [exact Had|exact Hg|exact Ho|exact Hslot|exact Hmem|exact Hold|exact Hpc| |].
   + rewrite Hpc; exact Hi.
   + eapply memory_operand_invariant_agreement; [exact Hoperands|exact Hin|right;exact Hmem|exact Hi|exact Hsupported].
Qed.

Theorem memory_supported_prepare_progress p parameters a state core outputs :
 memory_cfg_admitted p a=true -> memory_cfg_gamma a state -> memory_cfg_outputs p a=Some outputs ->
 memory_sources p core -> memory_operand_invariant p (state,core) ->
 cfg_numeric_buffers(comparison_round_model(memory_pipeline_order_image p)parameters) core ->
 cfg_pipeline_order_invariant core -> CfgMachineCursor.cfg_machine_cursor(memory_pipeline_order_image p)(fst state)core ->
 memory_branch_decisions p (fst state) core -> CfgLiveUniqueness.cfg_live_unique core ->
 memory_fetch_admitted p core -> cfg_control_selection_safe(memory_pipeline_order_image p)(fst state)core ->
 exists next prepared,memory_pipeline_prepare p parameters state core=RoundCoreSuccess(next,prepared).
Proof.
 intros Had Hg Ho Hsources Hoperands Hbuffers Horder Hcursor Hbranches Hunique Hfetch Hcontrol.
 eapply memory_prepare_progress; eauto.
 intros index task Hslot Hmem; eapply memory_supported_retirement_ready; eauto.
Qed.

Theorem memory_prefix_sources p parameters before after :
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 memory_sources p (snd before) -> memory_sources p (snd after).
Proof.
 intro Hrun; induction Hrun; auto.
 intro Hsources; destruct H as [prepared [Hstep Hafter]]; rewrite Hafter.
 eapply memory_prepare_preserves_sources; eauto.
Qed.

Theorem memory_initialized_retirement_progress p parameters model file entry zero signed unsigned memory after a outputs index task :
 clos_refl_trans _ (memory_successful_step p parameters)
 ((OrderState(LoopState entry file zero)signed unsigned,memory),machine_round_initial model file entry) after ->
 memory_cfg_admitted p a=true -> memory_cfg_gamma a (fst after) -> memory_cfg_outputs p a=Some outputs ->
 nth_error(machine_round_slot_list(round_core_slots(snd after))) index=Some(RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 exists next retired,memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters)
 (fst after)(snd after) index=Some(next,retired).
Proof.
 destruct after as [state core]; cbn [fst snd].
 intros Hrun Had Hg Ho Hslot Hmem.
 eapply memory_supported_retirement_ready; [exact Had|exact Hg|exact Ho| | | | | | |exact Hslot|exact Hmem].
 - exact(memory_prefix_sources _ _ _ _ Hrun (memory_initial_sources _ _ _ _)).
 - exact(memory_prefix_operand_invariant _ _ _ _ Hrun (memory_initial_operand_invariant _ _ _ _ _ _ _ _)).
 - exact(memory_prefix_numeric_buffers _ _ _ _ Hrun (cfg_initial_numeric_buffers _ _ _ _)).
 - exact(memory_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)).
 - exact(proj2(proj2(memory_cursor_invariant_prefix _ _ _ _ Hrun
   (memory_cursor_invariant_initial _ _ _ _ _ eq_refl)))).
 - exact(proj2(proj2(memory_prefix_branch_invariant _ _ _ _ Hrun
   (memory_initialized_branch_invariant _ _ _ _ _ _ _ _)))).
Qed.
