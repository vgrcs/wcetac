(* SPDX-License-Identifier: BSD-3-Clause
   Unique physical ownership of live occurrences. No ghost scheduling input. *)
From Stdlib Require Import List Bool Arith Lia ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore CfgRound CfgFreshness
 CfgLiveAccounting CfgOccurrenceOrigin CfgBranchDecision MachineComparisonCommit.
From WcetProof Require Import CfgLiveUniqueness AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineLive MemoryPipelineOperands.
Import ListNotations.
Local Open Scope nat_scope.
Lemma memory_retirement_oldest p model state core index next retired task :
 nth_error(machine_round_slot_list(round_core_slots core)) index=Some(RoundActive task) ->
 memory_pipeline_retirement p model state core index=Some(next,retired) ->
 comparison_retirement_oldest task (round_core_slots core)=true.
Proof.
 intro Hslot; unfold memory_pipeline_retirement; rewrite Hslot.
 destruct(machine_round_phase_eqb(round_core_task_phase task) RoundMEM &&
 comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb(AssemblyOrderSemantics.order_pc(fst state))(occurrence_address(round_core_task_occurrence task))) eqn:Hg; try discriminate.
 intros _; apply andb_true_iff in Hg as [Hg _]; apply andb_true_iff in Hg; tauto.
Qed.
Theorem memory_prepare_preserves_live_uniqueness p parameters state core published prepared :
 cfg_fresh core -> cfg_live_unique core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_live_unique (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hunique Hstep i j first second Hi Hj Heq.
 destruct (memory_prepare_live_exact p parameters state core published prepared Hstep) as [fresh [Hfreshid Haccount]].
 destruct (cfg_accounting_at _ _ _ _ _ _ _ Haccount Hi) as [[HchosenI Hfi]|HoldI];
 destruct (cfg_accounting_at _ _ _ _ _ _ _ Haccount Hj) as [[HchosenJ Hfj]|HoldJ].
 - destruct (machine_round_reuse_index (round_core_slots core)); simpl in *; try discriminate.
   apply Nat.eqb_eq in HchosenI,HchosenJ; congruence.
 - destruct Hfreshid as [Hnone|Hnew]; [congruence|].
   rewrite Hnew in Hfi; injection Hfi as Hfi; subst first.
   pose proof (cfg_pending_fresh core second Hfresh (cfg_live_at_pending _ _ _ HoldJ)); simpl in Heq; lia.
 - destruct Hfreshid as [Hnone|Hnew]; [congruence|].
   rewrite Hnew in Hfj; injection Hfj as Hfj; subst second.
   pose proof (cfg_pending_fresh core first Hfresh (cfg_live_at_pending _ _ _ HoldI)); simpl in Heq; lia.
 - eapply Hunique; eauto.
Qed.
Theorem memory_selected_control_oldest p parameters state core published prepared index :
 cfg_selected_control (memory_pipeline_order_image p) (fst state) core=Some index ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 exists task, nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) /\
 comparison_retirement_oldest task (round_core_slots core)=true.
Proof.
 intros Hselected. unfold memory_pipeline_prepare; rewrite Hselected.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try discriminate.
 destruct (comparison_retirement_oldest task (round_core_slots core)) eqn:Hold; try discriminate.
 intros _; exists task; auto.
Qed.
Theorem memory_control_flush_only_younger p parameters state core published prepared index other_index other :
 cfg_live_unique core -> cfg_selected_control (memory_pipeline_order_image p) (fst state) core=Some index ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_live_at core other_index=Some (Some other) -> index<>other_index ->
 exists task, nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) /\
 occurrence_number (round_core_task_occurrence task)<occurrence_number other.
Proof.
 intros Hunique Hselected Hstep Hother Hneq.
 destruct (memory_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [task [Hslot Hold]].
 exists task; split; [exact Hslot|]. eapply cfg_oldest_strictly_before_others; eauto.
Qed.

Theorem memory_selected_retirement_same_slot p parameters state core published prepared selected retiring :
 cfg_live_unique core -> cfg_selected_control (memory_pipeline_order_image p) (fst state) core=Some selected ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=Some retiring ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) -> selected=retiring.
Proof.
 intros Hunique Hselected Hretiring Hstep.
 destruct (memory_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [first [Hfirst Holdfirst]].
 unfold memory_pipeline_prepare in Hstep. rewrite Hselected,Hfirst,Holdfirst,Hretiring in Hstep.
 destruct (memory_pipeline_retirement p (ComparisonRound.comparison_round_model (memory_pipeline_order_image p) parameters) state core retiring)
 as [[next retired]|] eqn:Hr; try discriminate.
 destruct (memory_retirement_source _ _ _ _ _ _ _ Hr) as [second [Hsecond _]].
 eapply cfg_two_oldest_same_slot; eauto. eapply memory_retirement_oldest; eauto.
Qed.
