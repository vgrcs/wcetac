(* SPDX-License-Identifier: BSD-3-Clause
   Exact live-occurrence accounting for the executable integrated update.
   This is proof observation only; no queue is added to the machine. *)
From Stdlib Require Import List Bool Arith.
From WcetProof Require Import RegisterIdentity MachineRoundCore ComparisonRound CfgRound.
Import ListNotations.
From WcetProof Require Import CfgCursorPath CfgLiveAccounting AssemblyMemoryCFG MemoryPipelineRound.
Theorem memory_slot_live_exact p model state core retiring retired index slot output :
 memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_live_occurrence(machine_round_output_slot output)=
 if machine_round_chosen retiring index then None else cfg_live_occurrence slot.
Proof.
 unfold memory_pipeline_slot; destruct(machine_round_chosen retiring index); [intro H; inversion H; reflexivity|].
 unfold memory_pipeline_other_slot,memory_pipeline_branch,comparison_round_base_stage,
 comparison_round_comparison_stage,machine_round_advance_slot.
 intro H; repeat match goal with
 | H:context[match ?x with _=>_ end] |- _=>destruct x eqn:?; simpl in H; try discriminate end;
 inversion H; subst; reflexivity.
Qed.
Theorem memory_assemble_live_exact p model state core next retiring retired selected published prepared :
 memory_pipeline_assemble p model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 exists fresh,
 (fresh=None \/ fresh=Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))) /\
 map cfg_live_occurrence (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) =
 [cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 0 (round_core_slot0 (round_core_slots core));
  cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 1 (round_core_slot1 (round_core_slots core));
  cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 2 (round_core_slot2 (round_core_slots core))].
Proof.
 unfold memory_pipeline_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>memory_pipeline_issue p model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason] eqn:Hi; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [a|reason] eqn:Ha; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [b|reason] eqn:Hb; try discriminate.
 destruct (memory_pipeline_slot p model (fst state) core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [c|reason] eqn:Hc; try discriminate.
 intro H; inversion H; subst.
 exists (cfg_live_occurrence (machine_round_issue_slot issue)).
 split.
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
   try (inversion Hi; left; reflexivity).
   unfold memory_pipeline_issue in Hi.
   destruct (memory_cfg_image p (round_core_fetch_pc core)); [|inversion Hi; left; reflexivity].
   destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
   destruct (memory_pipeline_supported m); try discriminate.
   inversion Hi; right; reflexivity. }
 apply memory_slot_live_exact in Ha. apply memory_slot_live_exact in Hb. apply memory_slot_live_exact in Hc.
 unfold cfg_live_after; destruct selected as [selected|];
 cbn [cfg_control_finish machine_round_publish_preparation machine_round_prepared_after round_core_slots
 cfg_flush_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 map cfg_live_after];
 repeat match goal with |- context [if ?b then _ else _] => destruct b end;
 simpl; rewrite ?Ha,?Hb,?Hc; reflexivity.
Qed.

Theorem memory_prepare_live_exact p parameters state core published prepared :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 exists fresh,
 (fresh=None \/ fresh=Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))) /\
 cfg_live_accounting core (cfg_selected_control (memory_pipeline_order_image p) (fst state) core)
 (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0)
 fresh (machine_round_prepared_after prepared).
Proof.
 unfold memory_pipeline_prepare.
 destruct (match cfg_selected_control (memory_pipeline_order_image p) (fst state) core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement p (comparison_round_model (memory_pipeline_order_image p) parameters) state core index) as [[next retired]|]; try discriminate.
   apply memory_assemble_live_exact.
 - apply memory_assemble_live_exact.
Qed.

Theorem memory_prepare_retains_live p parameters state core published prepared index task :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess (published,prepared) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 (cfg_selected_control (memory_pipeline_order_image p) (fst state) core=None \/
  machine_round_chosen (cfg_selected_control (memory_pipeline_order_image p) (fst state) core) index=true) ->
 machine_round_chosen (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) index=false ->
 nth_error (map cfg_live_occurrence (machine_round_slot_list
 (round_core_slots (machine_round_prepared_after prepared)))) index=
 Some (Some (round_core_task_occurrence task)).
Proof.
 intros Hstep Hslot Hkeep Hretire.
 destruct (memory_prepare_live_exact p parameters state core published prepared Hstep) as [fresh [_ Haccount]].
 unfold cfg_live_accounting in Haccount; rewrite Haccount.
 pose proof (cfg_live_after_survivor _ _ _ fresh _ _ Hslot Hkeep Hretire) as Hlive.
 destruct (round_core_slots core) as [a b c].
 destruct index as [|[|[|index]]]; simpl in Hslot |- *;
 try (destruct index; discriminate).
 all: inversion Hslot; subst; exact (f_equal (@Some (option instruction_occurrence)) Hlive).
Qed.
