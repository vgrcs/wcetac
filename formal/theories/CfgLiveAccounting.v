(* SPDX-License-Identifier: BSD-3-Clause
   Exact live-occurrence accounting for the executable integrated update.
   This is proof observation only; no queue is added to the machine. *)
From Stdlib Require Import List Bool Arith.
From WcetProof Require Import RegisterIdentity MachineRoundCore ComparisonRound CfgRound.
Import ListNotations.
From WcetProof Require Import CfgCursorPath.
Definition cfg_live_occurrence slot := match slot with
 | RoundReusable _ => None
 | RoundActive task => Some (round_core_task_occurrence task) end.

(* A non-retiring successful slot cannot silently lose its instruction. *)
Lemma cfg_other_live_exact program model core decode index slot output :
 comparison_round_other_slot program model core decode index slot=RoundCoreSuccess output ->
 cfg_live_occurrence (machine_round_output_slot output)=cfg_live_occurrence slot.
Proof.
 unfold comparison_round_other_slot, comparison_round_base_stage,
 comparison_round_comparison_stage, machine_round_advance_slot.
 destruct slot as [reuse|task].
 - intro H; inversion H; reflexivity.
 - intro H. repeat match goal with
   | H : context [match ?x with _ => _ end] |- _ => destruct x eqn:?; simpl in H; try discriminate
   end; repeat match goal with E : RoundCoreSuccess _ = RoundCoreSuccess _ |- _ => inversion E; clear E; subst end; try discriminate; reflexivity.
Qed.
Lemma cfg_branch_live_exact program state core decode index task output :
 cfg_branch_stage program state core decode index task=RoundCoreSuccess output ->
 cfg_live_occurrence (machine_round_output_slot output)=Some (round_core_task_occurrence task).
Proof.
 unfold cfg_branch_stage. intro H.
 repeat match goal with
 | H : context [match ?x with _ => _ end] |- _ => destruct x eqn:?; simpl in H; try discriminate
 end; repeat match goal with E : RoundCoreSuccess _ = RoundCoreSuccess _ |- _ => inversion E; clear E; subst end; try discriminate; reflexivity.
Qed.
Theorem cfg_slot_live_exact program model state core retiring retired index slot output :
 cfg_slot program model state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_live_occurrence (machine_round_output_slot output)=
 if machine_round_chosen retiring index then None else cfg_live_occurrence slot.
Proof.
 unfold cfg_slot. destruct (machine_round_chosen retiring index).
 - intro H; inversion H; reflexivity.
 - destruct slot as [reuse|task].
   + intro H; inversion H; reflexivity.
   + destruct (cfg_is_branch program task).
     * apply cfg_branch_live_exact.
     * apply cfg_other_live_exact.
Qed.

Definition cfg_live_after selected retiring chosen fresh index old :=
 if match selected with None=>true | Some _=>machine_round_chosen selected index end then
   if machine_round_chosen chosen index then fresh
   else if machine_round_chosen retiring index then None else cfg_live_occurrence old
 else None.

Theorem cfg_assemble_live_exact program model state core next retiring retired selected published prepared :
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 exists fresh,
 (fresh=None \/ fresh=Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))) /\
 map cfg_live_occurrence (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) =
 [cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 0 (round_core_slot0 (round_core_slots core));
  cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 1 (round_core_slot1 (round_core_slots core));
  cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 2 (round_core_slot2 (round_core_slots core))].
Proof.
 unfold cfg_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason] eqn:Hi; try discriminate.
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))) as [a|reason] eqn:Ha; try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))) as [b|reason] eqn:Hb; try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))) as [c|reason] eqn:Hc; try discriminate.
 intro H; inversion H; subst.
 exists (cfg_live_occurrence (machine_round_issue_slot issue)).
 split.
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core));
   try (inversion Hi; left; reflexivity).
   unfold comparison_round_issue in Hi.
   destruct (program (round_core_fetch_pc core)); [|inversion Hi; left; reflexivity].
   destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); try discriminate.
   destruct (comparison_round_fetch_supported o); try discriminate.
   inversion Hi; right; reflexivity. }
 apply cfg_slot_live_exact in Ha. apply cfg_slot_live_exact in Hb. apply cfg_slot_live_exact in Hc.
 unfold cfg_live_after; destruct selected as [selected|];
 cbn [cfg_control_finish machine_round_publish_preparation machine_round_prepared_after round_core_slots
 cfg_flush_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 map cfg_live_after];
 repeat match goal with |- context [if ?b then _ else _] => destruct b end;
 simpl; rewrite ?Ha,?Hb,?Hc; reflexivity.
Qed.

Definition cfg_live_accounting core selected retiring fresh after :=
 map cfg_live_occurrence (machine_round_slot_list (round_core_slots after)) =
 [cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 0 (round_core_slot0 (round_core_slots core));
  cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 1 (round_core_slot1 (round_core_slots core));
  cfg_live_after selected retiring (machine_round_reuse_index (round_core_slots core)) fresh 2 (round_core_slot2 (round_core_slots core))].
Theorem cfg_prepare_live_exact program parameters state core published prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 exists fresh,
 (fresh=None \/ fresh=Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))) /\
 cfg_live_accounting core (cfg_selected_control program state core)
 (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0)
 fresh (machine_round_prepared_after prepared).
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
   apply cfg_assemble_live_exact.
 - apply cfg_assemble_live_exact.
Qed.

(* Retaining a live slot never overwrites it with a fresh fetch. *)
From WcetProof Require Import MachineRoundStructure.
Theorem cfg_live_after_survivor slots selected retiring fresh index task :
 nth_error (machine_round_slot_list slots) index=Some (RoundActive task) ->
 (selected=None \/ machine_round_chosen selected index=true) ->
 machine_round_chosen retiring index=false ->
 cfg_live_after selected retiring (machine_round_reuse_index slots) fresh index (RoundActive task)=
 Some (round_core_task_occurrence task).
Proof.
 intros Hslot Hkeep Hretire.
 pose proof (machine_round_reuse_never_selects_active _ _ _ Hslot) as Hreuse.
 unfold cfg_live_after. rewrite Hreuse,Hretire.
 destruct Hkeep as [->|Hkeep]; [reflexivity|].
 destruct selected; simpl in *; rewrite ?Hkeep; reflexivity.
Qed.
Theorem cfg_prepare_retains_live program parameters state core published prepared index task :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 (cfg_selected_control program state core=None \/
  machine_round_chosen (cfg_selected_control program state core) index=true) ->
 machine_round_chosen (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) index=false ->
 nth_error (map cfg_live_occurrence (machine_round_slot_list
 (round_core_slots (machine_round_prepared_after prepared)))) index=
 Some (Some (round_core_task_occurrence task)).
Proof.
 intros Hstep Hslot Hkeep Hretire.
 destruct (cfg_prepare_live_exact program parameters state core published prepared Hstep) as [fresh [_ Haccount]].
 unfold cfg_live_accounting in Haccount; rewrite Haccount.
 pose proof (cfg_live_after_survivor _ _ _ fresh _ _ Hslot Hkeep Hretire) as Hlive.
 destruct (round_core_slots core) as [a b c].
 destruct index as [|[|[|index]]]; simpl in Hslot |- *;
 try (destruct index; discriminate).
 all: inversion Hslot; subst; exact (f_equal (@Some (option instruction_occurrence)) Hlive).
Qed.
