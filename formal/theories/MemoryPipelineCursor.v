(* SPDX-License-Identifier: BSD-3-Clause
   Relating the architectural cursor to the actual live occurrences.
   The ordered list is a Prop witness, not producer-supplied scheduling data. *)
From Stdlib Require Import List Bool Arith Lia ZArith Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import RegisterIdentity MachineRoundCore AssemblyOrderSemantics
 CfgRound CfgCursorPath CfgLiveAccounting CfgLiveUniqueness CfgPipelineOrder
 BranchFlagDependencies MachineComparisonCommit CfgMachineCursor AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineLive MemoryPipelineUnique.
Import ListNotations.
Local Open Scope nat_scope.
Lemma memory_assemble_redirect_fetch p model state core next index retired published prepared :
 memory_pipeline_assemble p model state core next (Some index) retired (Some index)=RoundCoreSuccess (published,prepared) ->
 round_core_fetch_pc (machine_round_prepared_after prepared)=order_pc (fst published).
Proof.
 unfold memory_pipeline_assemble.
 destruct (memory_pipeline_slot p model (fst state) core (Some index) retired 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core (Some index) retired 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core (Some index) retired 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; subst.
 cbn [cfg_control_finish machine_round_prepared_after round_core_fetch_pc machine_round_chosen].
 rewrite Nat.eqb_refl; reflexivity.
Qed.
Theorem memory_prepare_control_retirement_cursor p parameters state core published prepared selected retiring :
 cfg_live_unique core -> cfg_selected_control (memory_pipeline_order_image p) (fst state) core=Some selected ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=Some retiring ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor (memory_pipeline_order_image p) (fst published) (machine_round_prepared_after prepared).
Proof.
 intros Hunique Hselected Hretiring Hstep.
 assert (E:selected=retiring) by (eapply memory_selected_retirement_same_slot; eauto). subst retiring.
 destruct (memory_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [task [Hslot Hold]].
 destruct (memory_prepare_live_exact _ _ _ _ _ _ Hstep) as [fresh [_ Haccount]].
 rewrite Hselected,Hretiring in Haccount.
 assert (Hempty:branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))=[]).
 { eapply cfg_accounting_selected_retired_empty; [exists task; exact Hslot|exact Haccount]. }
 assert (Hfetch:round_core_fetch_pc (machine_round_prepared_after prepared)=order_pc (fst published)).
 { unfold memory_pipeline_prepare in Hstep; rewrite Hselected,Hslot,Hold,Hretiring in Hstep.
   destruct (memory_pipeline_retirement p (ComparisonRound.comparison_round_model (memory_pipeline_order_image p) parameters) state core selected)
   as [[next retired]|]; try discriminate.
   eapply memory_assemble_redirect_fetch; exact Hstep. }
 exists []; rewrite Hempty,Hfetch; repeat split; constructor.
Qed.
Theorem memory_prepare_control_wait_cursor p parameters state core published prepared selected :
 cfg_selected_control (memory_pipeline_order_image p) (fst state) core=Some selected ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=None ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor (memory_pipeline_order_image p) (fst published) (machine_round_prepared_after prepared).
Proof.
 intros Hselected Hretiring Hstep.
 destruct (cfg_selected_control_source _ _ _ _ Hselected) as [task [Hslot [Hbranch Hpc]]].
 destruct (memory_prepare_live_exact _ _ _ _ _ _ Hstep) as [fresh [_ Haccount]].
 rewrite Hselected,Hretiring in Haccount.
 assert (Hsingle:branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))=[round_core_task_occurrence task]).
 { eapply cfg_accounting_selected_wait_single; eauto. }
 assert (Hpublished:published=state).
 { unfold memory_pipeline_prepare in Hstep; rewrite Hselected,Hslot in Hstep.
   destruct (comparison_retirement_oldest task (round_core_slots core)); try discriminate.
   rewrite Hretiring in Hstep. eapply memory_pipeline_assemble_architecture; exact Hstep. }
 subst published. exists [round_core_task_occurrence task]; rewrite Hsingle.
 split; [apply Permutation_refl|]. split; [repeat constructor|].
 apply CfgCursorBranch; [exact Hpc|]. unfold cfg_is_branch in Hbranch; rewrite Hpc in Hbranch; exact Hbranch.
Qed.
Theorem memory_prepare_selected_control_cursor p parameters state core published prepared selected :
 cfg_live_unique core -> cfg_selected_control (memory_pipeline_order_image p) (fst state) core=Some selected ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor (memory_pipeline_order_image p) (fst published) (machine_round_prepared_after prepared).
Proof.
 intros Hunique Hselected Hstep.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|] eqn:Hr.
 - eapply memory_prepare_control_retirement_cursor; eauto.
 - eapply memory_prepare_control_wait_cursor; eauto.
Qed.
