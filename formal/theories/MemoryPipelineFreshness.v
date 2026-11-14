(* SPDX-License-Identifier: BSD-3-Clause
   Freshness preservation for the integrated CFG rounds. This is a structural
   invariant, independent of traversal counts, timing charges and producer origin. *)
From Stdlib Require Import List Bool Arith ZArith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineOccurrenceNames
 AssemblyOrderSemantics ComparisonRound CfgRound CfgOccurrenceNames CollectingNormalized CfgFreshness AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineNames.
Import ListNotations.
Set Implicit Arguments.
Lemma memory_branch_below p state core decode index task output bound :
 cfg_slot_below bound (RoundActive task) ->
 memory_pipeline_branch p state core decode index task = RoundCoreSuccess output ->
 cfg_slot_below bound (machine_round_output_slot output).
Proof.
 intro Hb. unfold memory_pipeline_branch. destruct (round_core_task_phase task); try discriminate.
 - intro H; inversion H; exact Hb.
 - destruct (machine_round_chosen decode index && memory_pipeline_flags_clear p
   (occurrence_number (round_core_task_occurrence task)) core); [|intro H; inversion H; exact Hb].
   destruct (BranchControlEffects.branch_decode_effect (memory_pipeline_order_image p) (round_core_task_occurrence task) state) as [[captured next]|]; try discriminate.
   intro H; inversion H; exact Hb.
 - intro H; inversion H; exact Hb.
Qed.
Lemma memory_other_below p model state core index slot output bound :
 cfg_slot_below bound slot -> memory_pipeline_other_slot p model state core index slot=RoundCoreSuccess output ->
 cfg_slot_below bound(machine_round_output_slot output).
Proof.
 intros Hb; destruct slot as [reuse|task]; [intro H; inversion H; exact I|].
 unfold memory_pipeline_other_slot.
 destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence task))) as [[ins|ins]|]; try discriminate.
 - destruct ins as [ordinary|condition target]; [|eapply memory_branch_below; eauto].
   destruct(memory_pipeline_keys(MemoryCfgOrder(OrderBase ordinary))); try discriminate.
   destruct(round_core_task_phase task); try discriminate; try(eapply cfg_base_stage_below; eauto).
   destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index && memory_pipeline_clear p core l);
   intro H; inversion H; exact Hb.
 - destruct(memory_pipeline_keys(MemoryCfgAccess ins)); try discriminate.
   destruct(round_core_task_phase task); try discriminate.
   + intro H; inversion H; exact Hb.
   + destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index && memory_pipeline_clear p core l);
     intro H; inversion H; exact Hb.
   + intro H; inversion H; exact Hb.
Qed.
Lemma memory_slot_below p model state core retiring retired index slot output bound :
 cfg_slot_below bound slot -> memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_slot_below bound(machine_round_output_slot output).
Proof.
 intro Hb; unfold memory_pipeline_slot; destruct(machine_round_chosen retiring index); [intro H; inversion H; exact I|].
 eapply memory_other_below; eauto.
Qed.
Lemma memory_issue_fresh p model core issue :
 memory_pipeline_issue p model core = RoundCoreSuccess issue ->
 cfg_slot_below (cfg_issue_bound core issue) (machine_round_issue_slot issue).
Proof.
 unfold memory_pipeline_issue.
 destruct (memory_cfg_image p (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
 destruct (memory_pipeline_supported m); try discriminate.
 intro H; inversion H; subst. unfold cfg_slot_below,cfg_issue_bound; simpl. lia.
Qed.
Theorem memory_assemble_fresh p model state core next retiring retired selected published prepared :
 cfg_fresh core ->
 memory_pipeline_assemble p model state core next retiring retired selected = RoundCoreSuccess (published,prepared) ->
 cfg_fresh (machine_round_prepared_after prepared).
Proof.
 intros Hfresh. unfold cfg_fresh in Hfresh. rewrite Forall_forall in Hfresh. unfold memory_pipeline_assemble.
 remember (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as issued eqn:Hi.
 destruct issued as [issue|reason]; try discriminate.
 assert (Hissue:cfg_slot_below (cfg_issue_bound core issue) (machine_round_issue_slot issue)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
   try (inversion Hi; exact I). eapply memory_issue_fresh; eauto. }
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:H0; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:H1; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:H2; try discriminate.
 intro H; inversion H; subst prepared published.
 apply cfg_finish_fresh. apply cfg_publish_fresh; auto.
 all: eapply cfg_slot_below_mono; [apply cfg_issue_bound_ge|].
 all: eapply memory_slot_below; [|eassumption].
 all: apply Hfresh; unfold machine_round_slot_list; simpl; auto.
Qed.
Theorem memory_prepare_fresh p parameters state core published prepared :
 cfg_fresh core -> memory_pipeline_prepare p parameters state core = RoundCoreSuccess (published,prepared) ->
 cfg_fresh (machine_round_prepared_after prepared).
Proof.
 intro Hfresh. unfold memory_pipeline_prepare.
 destruct (match cfg_selected_control (memory_pipeline_order_image p) (fst state) core with None=>true | Some index=>
  match nth_error (machine_round_slot_list (round_core_slots core)) index with
  | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
  | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|]; try discriminate.
   eapply memory_assemble_fresh; eauto.
 - eapply memory_assemble_fresh; eauto.
Qed.
