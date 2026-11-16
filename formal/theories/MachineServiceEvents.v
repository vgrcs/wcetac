(* SPDX-License-Identifier: BSD-3-Clause
   Service inputs from prepared executable rounds. The authoritative arrival
   is the external execution clock, not the inert legacy core service field.
   This projection does not yet prove global stream/history coherence. *)
From Stdlib Require Import QArith.
From WcetProof Require Import LRPendingEvents LRSemantics MachineRoundCore
 CollectingTimedRound LocalRoundTiming CfgRound CfgServiceRealization MemoryPipelineService.
Local Open Scope Q_scope.
Definition machine_service_request clock prepared : option lr_pending_request :=
 match machine_round_prepared_request prepared with
 | None => None
 | Some request => Some (LRPendingRequest (lr_pending_id request) (lr_pending_owner request)
    clock (lr_pending_size request))
 end.
Definition machine_service_event prepared :=
 match machine_round_prepared_request prepared with
 | None => LRServiceIdle
 | Some request => LRServiceRequest (lr_pending_size request)
 end.
Theorem machine_service_request_fields clock prepared request :
 machine_round_prepared_request prepared=Some request ->
 machine_service_request clock prepared=Some
 (LRPendingRequest (lr_pending_id request) (lr_pending_owner request) clock (lr_pending_size request)).
Proof. intro H; unfold machine_service_request; now rewrite H. Qed.
Theorem machine_service_miss_iff clock prepared :
 machine_local_prepared_label prepared=LocalCacheMiss <->
 exists request,machine_service_request clock prepared=Some request.
Proof.
 unfold machine_local_prepared_label,collecting_timing_label,machine_service_request.
 destruct (machine_round_prepared_request prepared) as [request|].
 - split; [intro H; eexists; reflexivity|intro H; reflexivity].
 - destruct (collecting_observes_fetch (machine_round_prepared_events prepared));
   split; [discriminate|intros [request H]; discriminate|discriminate|intros [request H]; discriminate].
Qed.
Theorem cfg_service_request_identity program parameters state core next prepared clock request :
 cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 machine_service_request clock prepared=Some request ->
 lr_pending_id request=round_core_next_request core /\ lr_pending_arrival request=clock.
Proof.
 intros Hp. unfold machine_service_request.
 destruct (machine_round_prepared_request prepared) as [emitted|] eqn:He; [|discriminate].
 intro H; inversion H; subst; simpl; split; [eapply cfg_prepare_request_identity; eauto|reflexivity].
Qed.
Theorem memory_service_request_identity program parameters state core next prepared clock request :
 MemoryPipelineRound.memory_pipeline_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 machine_service_request clock prepared=Some request ->
 lr_pending_id request=round_core_next_request core /\ lr_pending_arrival request=clock.
Proof.
 intros Hp. unfold machine_service_request.
 destruct (machine_round_prepared_request prepared) as [emitted|] eqn:He; [|discriminate].
 intro H; inversion H; subst; simpl; split; [eapply memory_pipeline_prepare_request_identity; eauto|reflexivity].
Qed.
Theorem machine_service_control_preserved clock selected retiring next prepared :
 machine_service_request clock (cfg_control_finish selected retiring next prepared)=
 machine_service_request clock prepared /\
 machine_service_event (cfg_control_finish selected retiring next prepared)=machine_service_event prepared.
Proof.
 unfold machine_service_request,machine_service_event.
 rewrite (proj1 (proj2 (cfg_control_finish_keeps_observations selected retiring next prepared))).
 split; reflexivity.
Qed.
Print Assumptions cfg_service_request_identity.
Print Assumptions memory_service_request_identity.
Print Assumptions machine_service_control_preserved.

From Stdlib Require Import List Arith Lia.
From WcetProof Require Import ComparisonRound MemoryPipelineRound.
Definition machine_service_counter core prepared :=
 round_core_next_request (machine_round_prepared_after prepared)=
 match machine_round_prepared_request prepared with
 | Some _=>S(round_core_next_request core) | None=>round_core_next_request core end.
Lemma machine_service_publication_counter model core chosen issue a b c retired :
 machine_service_counter core (machine_round_publish_preparation model core chosen issue a b c retired).
Proof.
 unfold machine_service_counter,machine_round_publish_preparation.
 destruct (machine_round_issue_occurrence issue); [destruct (machine_round_issue_hit issue)|]; reflexivity.
Qed.
Lemma machine_service_control_counter core selected retiring next prepared :
 machine_service_counter core prepared ->
 machine_service_counter core (cfg_control_finish selected retiring next prepared).
Proof. destruct selected; exact (fun H=>H). Qed.
Lemma cfg_assemble_service_counter program model state core next retiring retired selected published prepared :
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess(published,prepared) ->
 machine_service_counter core prepared.
Proof.
 unfold cfg_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 |None,Some _=>comparison_round_issue program model core
 |_,_=>RoundCoreSuccess(MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end); try discriminate.
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0(round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1(round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2(round_core_slots core))); try discriminate.
 intro H; inversion H; subst; apply machine_service_control_counter,machine_service_publication_counter.
Qed.
Theorem cfg_prepare_service_counter program parameters state core next prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_counter core prepared.
Proof.
 unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with
 |None=>true |Some index=>match nth_error (machine_round_slot_list(round_core_slots core)) index with
 |Some(RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[published retired]|]; try discriminate; apply cfg_assemble_service_counter.
 - apply cfg_assemble_service_counter.
Qed.
Lemma memory_assemble_service_counter program model state core next retiring retired selected published prepared :
 memory_pipeline_assemble program model state core next retiring retired selected=RoundCoreSuccess(published,prepared) ->
 machine_service_counter core prepared.
Proof.
 unfold memory_pipeline_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 |None,Some _=>memory_pipeline_issue program model core
 |_,_=>RoundCoreSuccess(MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end); try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring retired 0 (round_core_slot0(round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring retired 1 (round_core_slot1(round_core_slots core))); try discriminate.
 destruct (memory_pipeline_slot program model (fst state) core retiring retired 2 (round_core_slot2(round_core_slots core))); try discriminate.
 intro H; inversion H; subst; apply machine_service_control_counter,machine_service_publication_counter.
Qed.
Theorem memory_prepare_service_counter program parameters state core next prepared :
 memory_pipeline_prepare program parameters state core=RoundCoreSuccess(next,prepared) ->
 machine_service_counter core prepared.
Proof.
 unfold memory_pipeline_prepare.
 destruct (match cfg_selected_control (memory_pipeline_order_image program) (fst state) core with
 |None=>true |Some index=>match nth_error (machine_round_slot_list(round_core_slots core)) index with
 |Some(RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct (memory_pipeline_retirement program (comparison_round_model (memory_pipeline_order_image program) parameters) state core index) as [[published retired]|]; try discriminate; apply memory_assemble_service_counter.
 - apply memory_assemble_service_counter.
Qed.
Print Assumptions cfg_prepare_service_counter.
Print Assumptions memory_prepare_service_counter.
