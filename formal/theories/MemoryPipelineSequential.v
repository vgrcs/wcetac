(* SPDX-License-Identifier: BSD-3-Clause
   Ordinary update accounting for the physical cursor relation. *)
From Stdlib Require Import List Bool Arith Lia ZArith Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import RegisterIdentity MachineRoundCore AssemblyOrderSemantics ComparisonRound CfgRound
 CfgCursorPath BranchFlagDependencies CfgMachineCursor CfgLiveAccounting CfgFreshness CfgOccurrenceOrigin CfgSequentialCursor AssemblyMemoryCFG AssemblyWordMemory
 MemoryPipelineRound MemoryPipelineLive MemoryPipelineCursor MemoryPipelineOperands MemoryPipelineUnique MemoryPipelineOrder MemoryPipelineFreshness.
Import ListNotations.
Local Open Scope nat_scope.
Lemma memory_retirement_sequential_cursor p parameters state core index next retired :
 memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index=Some(next,retired) ->
 CollectingBranchBoundary.branch_supported (memory_pipeline_order_image p)(order_pc(fst state))=false ->
 order_pc(fst next)=(order_pc(fst state)+4)%Z.
Proof.
 intros Hr Hb; pose proof(memory_pipeline_retirement_architectural _ _ _ _ _ _ _ Hr) as Hnext.
 unfold memory_pipeline_retirement in Hr.
 destruct(nth_error(machine_round_slot_list(round_core_slots core)) index) as [[reuse|task]|]; try discriminate.
 destruct(machine_round_phase_eqb(round_core_task_phase task) RoundMEM && MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb(order_pc(fst state))(occurrence_address(round_core_task_occurrence task))); try discriminate.
 destruct(memory_cfg_image p (order_pc(fst state))) as [[ins|ins]|] eqn:Hi; try discriminate.
 - destruct(cfg_retirement (memory_pipeline_order_image p)(comparison_round_model(memory_pipeline_order_image p)parameters)(fst state)core index) as [[after r]|] eqn:Hret; try discriminate.
   inversion Hr; subst; cbn [fst snd]; eapply cfg_retirement_sequential_cursor; eauto.
 - unfold memory_cfg_next in Hnext; setoid_rewrite Hi in Hnext.
   unfold word_memory_next in Hnext; destruct(word_memory_instruction_admitted ins); try discriminate.
   destruct(WordMemory.checked_word_index _ _ _); try discriminate.
   destruct(word_memory_effect_of ins); inversion Hnext; reflexivity.
Qed.
Theorem memory_assemble_sequential_balance p model state core next retiring retired published prepared :
 memory_pipeline_assemble p model state core next retiring retired None=RoundCoreSuccess (published,prepared) ->
 exists fresh,
 cfg_fresh_cursor_effect core (machine_round_prepared_after prepared) fresh /\
 Permutation (branch_pending_occurrences (round_core_slots core)++cfg_occurrence_list fresh)
 (cfg_removed_occurrences core retiring++branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))).
Proof.
 unfold memory_pipeline_assemble.
 destruct (match machine_round_reuse_index (round_core_slots core) with
 | Some _=>memory_pipeline_issue p model core
 | None=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason] eqn:Hi; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [a|reason] eqn:Ha; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [b|reason] eqn:Hb; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [c|reason] eqn:Hc; try discriminate.
 intro H; inversion H; subst.
 exists (cfg_live_occurrence (machine_round_issue_slot issue)); split.
 - unfold cfg_fresh_cursor_effect; cbn [cfg_control_finish machine_round_publish_preparation machine_round_prepared_after round_core_fetch_pc].
   destruct (machine_round_reuse_index (round_core_slots core)); [|inversion Hi; left; auto].
   unfold memory_pipeline_issue in Hi.
   destruct (memory_cfg_image p (round_core_fetch_pc core)); [|inversion Hi; left; auto].
   destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))) eqn:Hpc; try discriminate.
   assert (Hw:word=(round_core_fetch_pc core+4)%Z).
   { unfold occurrence_pc in Hpc; simpl in Hpc.
     destruct ((0 <=? round_core_fetch_pc core)%Z && (round_core_fetch_pc core <=? 4294967291)%Z &&
       (round_core_fetch_pc core mod 4 =? 0)%Z); inversion Hpc; reflexivity. }
   destruct (memory_pipeline_supported m); try discriminate.
   inversion Hi; right; split; [reflexivity|exact Hw].
 - apply cfg_unselected_live_balance.
   + unfold cfg_live_accounting. cbn [cfg_control_finish machine_round_publish_preparation machine_round_prepared_after round_core_slots
     machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 map].
     apply memory_slot_live_exact in Ha; apply memory_slot_live_exact in Hb; apply memory_slot_live_exact in Hc.
     unfold cfg_live_after.
     repeat match goal with |- context [if ?b then _ else _] => destruct b end;
     rewrite ?Ha,?Hb,?Hc; reflexivity.
   + intro Hnone; rewrite Hnone in Hi; inversion Hi; reflexivity.
Qed.

Theorem memory_assemble_no_retirement_cursor p model state core published prepared :
 cfg_fresh core -> cfg_machine_cursor (memory_pipeline_order_image p) (fst state) core ->
 memory_pipeline_assemble p model state core state None None None=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor (memory_pipeline_order_image p) (fst published) (machine_round_prepared_after prepared).
Proof.
 intros Hfresh [queue [Hperm [Hsorted Hcursor]]] Hstep.
 pose proof (@memory_pipeline_assemble_architecture _ _ _ _ _ _ _ _ _ _ Hstep) as E; subst published.
 destruct (memory_assemble_sequential_balance _ _ _ _ _ _ _ _ _ Hstep) as [fresh [Heffect Hbalance]].
 cbn [cfg_removed_occurrences app] in Hbalance.
 destruct Heffect as [[-> Hpc]|[-> Hpc]].
 - rewrite app_nil_r in Hbalance. exists queue; rewrite Hpc; split; [|auto].
   eapply Permutation_trans; [apply Permutation_sym; exact Hbalance|exact Hperm].
 - exists (queue++[InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)]).
   split.
   + eapply Permutation_trans; [apply Permutation_sym; exact Hbalance|]. apply Permutation_app_tail; exact Hperm.
   + split; [eapply cfg_sorted_fresh_append; eauto|]. rewrite Hpc; apply cfg_cursor_fetch_append; auto.
Qed.
Theorem memory_assemble_retirement_cursor p parameters state core next index retired published prepared :
 cfg_fresh core -> cfg_machine_cursor (memory_pipeline_order_image p) (fst state) core ->
 cfg_selected_control (memory_pipeline_order_image p) (fst state) core=None ->
 memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index=Some (next,retired) ->
 memory_pipeline_assemble p (comparison_round_model (memory_pipeline_order_image p) parameters) state core next (Some index) (Some retired) None=
 RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor (memory_pipeline_order_image p) (fst published) (machine_round_prepared_after prepared).
Proof.
 intros Hfresh [queue [Hperm [Hsorted Hcursor]]] Hselected Hretire Hstep.
 pose proof (@memory_pipeline_assemble_architecture _ _ _ _ _ _ _ _ _ _ Hstep) as E; subst published.
 destruct (memory_retirement_source _ _ _ _ _ _ _ Hretire) as [task [Hslot [Hphase Hpc]]].
 assert (Hin:In (RoundActive task) (machine_round_slot_list (round_core_slots core))) by (eapply nth_error_In; exact Hslot).
 pose proof (memory_retirement_oldest _ _ _ _ _ _ _ _ Hslot Hretire) as Hold.
 destruct (cfg_oldest_queue_head _ _ _ Hperm Hsorted Hin Hold) as [rest ->].
 assert (Hbranch:CollectingBranchBoundary.branch_supported (memory_pipeline_order_image p) (order_pc(fst state))=false).
 { eapply cfg_no_control_nonbranch; eauto. }
 pose proof (memory_retirement_sequential_cursor _ _ _ _ _ _ _ Hretire Hbranch) as Hnext.
 pose proof (cfg_cursor_sequential_retire _ _ _ _ _ Hcursor Hbranch) as Htailcursor.
 inversion Hsorted as [|? ? Htailsorted Hall]; subst.
 destruct (memory_assemble_sequential_balance _ _ _ _ _ _ _ _ _ Hstep) as [fresh [Heffect Hbalance]].
 unfold cfg_removed_occurrences in Hbalance; rewrite Hslot in Hbalance; cbn [cfg_live_occurrence cfg_occurrence_list app] in Hbalance.
 assert (Hafter:Permutation (branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared)))
 (rest++cfg_occurrence_list fresh)).
 { apply Permutation_cons_inv with (a:=round_core_task_occurrence task).
   eapply Permutation_trans; [apply Permutation_sym; exact Hbalance|].
   exact (Permutation_app_tail (cfg_occurrence_list fresh) Hperm). }
 destruct Heffect as [[-> Hfetch]|[-> Hfetch]].
 - cbn [cfg_occurrence_list] in Hafter; rewrite app_nil_r in Hafter.
   exists rest; split; [exact Hafter|]. split; [exact Htailsorted|]. setoid_rewrite Hnext; rewrite Hfetch; exact Htailcursor.
 - exists (rest++[InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)]).
   split; [exact Hafter|]. split.
   + pose proof (cfg_sorted_fresh_append _ _ _ Hfresh Hperm Hsorted eq_refl) as Happend.
     inversion Happend; assumption.
   + setoid_rewrite Hnext; rewrite Hfetch; apply cfg_cursor_fetch_append; auto.
Qed.
Theorem memory_prepare_unselected_cursor p parameters state core published prepared :
 cfg_fresh core -> cfg_machine_cursor (memory_pipeline_order_image p) (fst state) core ->
 cfg_selected_control (memory_pipeline_order_image p) (fst state) core=None ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor (memory_pipeline_order_image p) (fst published) (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hcursor Hselected. unfold memory_pipeline_prepare; rewrite Hselected.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
   eapply memory_assemble_retirement_cursor; eauto.
 - eapply memory_assemble_no_retirement_cursor; eauto.
Qed.
From Stdlib Require Import Relation_Operators.
From WcetProof Require Import CfgLiveUniqueness CfgPipelineOrder CfgBranchDecision.
Theorem memory_prepare_preserves_machine_cursor p parameters state core published prepared :
 cfg_fresh core -> cfg_live_unique core -> cfg_machine_cursor (memory_pipeline_order_image p) (fst state) core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor (memory_pipeline_order_image p) (fst published) (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hunique Hcursor Hstep.
 destruct (cfg_selected_control (memory_pipeline_order_image p) (fst state) core) as [index|] eqn:Hselected.
 - eapply memory_prepare_selected_control_cursor; eauto.
 - eapply memory_prepare_unselected_cursor; eauto.
Qed.
Definition memory_cursor_invariant p (pair:memory_cfg_state * machine_round_core) :=
 cfg_fresh (snd pair) /\ cfg_live_unique (snd pair) /\ cfg_machine_cursor (memory_pipeline_order_image p) (fst(fst pair)) (snd pair).
Theorem memory_cursor_invariant_step p parameters before after :
 memory_cursor_invariant p before -> memory_successful_step p parameters before after ->
 memory_cursor_invariant p after.
Proof.
 intros [Hfresh [Hunique Hcursor]] [prepared [Hstep Hafter]].
 unfold memory_cursor_invariant; rewrite Hafter.
 split; [eapply memory_prepare_fresh; eauto|]. split.
 - eapply memory_prepare_preserves_live_uniqueness; eauto.
 - eapply memory_prepare_preserves_machine_cursor; eauto.
Qed.
Theorem memory_cursor_invariant_prefix p parameters before after :
 clos_refl_trans _ (memory_successful_step p parameters) before after ->
 memory_cursor_invariant p before -> memory_cursor_invariant p after.
Proof.
 intro Hrun; induction Hrun.
 - intro Hinv; eapply memory_cursor_invariant_step; eauto.
 - auto.
 - auto.
Qed.
Theorem memory_cursor_invariant_initial p model file entry state :
 order_pc(fst state)=entry -> memory_cursor_invariant p (state,machine_round_initial model file entry).
Proof.
 intro Hpc; split; [apply cfg_initial_freshness|]. split; [apply cfg_initial_live_unique|].
 apply cfg_initial_machine_cursor; exact Hpc.
Qed.
Theorem memory_initialized_mem_pc p parameters model file entry state after index task :
 order_pc(fst state)=entry ->
 clos_refl_trans _ (memory_successful_step p parameters)
 (state,machine_round_initial model file entry) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) index=Some (RoundActive task) ->
 round_core_task_phase task=RoundMEM ->
 order_pc(fst(fst after))=occurrence_address (round_core_task_occurrence task).
Proof.
 intros Hentry Hrun Hslot Hmem.
 pose proof (memory_cursor_invariant_prefix _ _ _ _ Hrun
 (memory_cursor_invariant_initial _ _ _ _ _ Hentry)) as [_ [_ Hcursor]].
 pose proof (memory_prefix_pipeline_order _ _ _ _ Hrun (cfg_initial_pipeline_order _ _ _)) as Horder.
 eapply cfg_cursor_mem_address; eauto. eapply nth_error_In; exact Hslot.
Qed.
