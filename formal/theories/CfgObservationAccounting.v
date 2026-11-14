(* SPDX-License-Identifier: BSD-3-Clause
   Operational retirement observations cannot outnumber source visits.
   This bridge is independent of count evidence and timing maxima. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import AssemblyOrderSemantics MachineRoundCore ComparisonRound
 MachineComparisonCommit CfgRound CfgLocalTiming CfgSourceProjection.
Import ListNotations.
Definition cfg_retirement_observation event := match event with
 | RoundRetireObservation _ _ _=>true | _=>false end.
Definition cfg_retirement_count events := length (filter cfg_retirement_observation events).
Lemma cfg_retirement_count_app first second :
 cfg_retirement_count (first++second)=cfg_retirement_count first+cfg_retirement_count second.
Proof. unfold cfg_retirement_count; rewrite filter_app,app_length; reflexivity. Qed.

Lemma cfg_assemble_observation_bound program model state core next retiring retired selected published prepared :
 cfg_assemble program model state core next retiring retired selected=RoundCoreSuccess (published,prepared) ->
 (cfg_retirement_count (machine_round_prepared_events prepared)<=match retired with Some _=>1 | None=>0 end)%nat.
Proof.
 unfold cfg_assemble.
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason]; try discriminate.
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; subst prepared published.
 rewrite (proj1 (cfg_control_finish_keeps_observations _ _ _ _)).
 cbn [machine_round_publish_preparation machine_round_prepared_events].
 destruct (machine_round_issue_occurrence issue); destruct retired as [r|];
 unfold cfg_retirement_count; simpl; try lia;
 destruct (machine_round_retired_event r); simpl; lia.
Qed.

Theorem cfg_prepare_observation_bound program parameters state core published prepared :
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 (cfg_retirement_count (machine_round_prepared_events prepared)<=if cfg_commits core then 1 else 0)%nat.
Proof.
 unfold cfg_prepare,cfg_commits.
 destruct (match cfg_selected_control program state core with
 | None=>true | Some index=>match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; try discriminate.
   intro H; exact (cfg_assemble_observation_bound _ _ _ _ _ _ _ _ _ _ H).
 - intro H; exact (cfg_assemble_observation_bound _ _ _ _ _ _ _ _ _ _ H).
Qed.

Theorem cfg_completed_trace_observations_bounded_by_visits program parameters delay before clock labels events after finish :
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 exists visits,cfg_trace_visits program parameters delay before visits after /\
 (cfg_retirement_count events<=length visits)%nat.
Proof.
 intro H; induction H.
 - exists []; split; [constructor|reflexivity].
 - destruct IHcfg_completed_trace as [visits [Hvisit Hbound]].
   exists (if cfg_commits (snd before) then order_pc (fst before)::visits else visits).
   split; [econstructor; eauto|].
   assert (Hlocal:(cfg_retirement_count events<=if cfg_commits (snd before) then 1 else 0)%nat).
   { inversion H; subst; eapply cfg_prepare_observation_bound; eauto. }
   rewrite cfg_retirement_count_app.
   destruct (cfg_commits (snd before)); simpl in *; lia.
Qed.

Lemma cfg_observed_retirement_positive events occurrence pc cache :
 In (RoundRetireObservation occurrence pc cache) events -> (0<cfg_retirement_count events)%nat.
Proof.
 intro H; assert (Hin:In (RoundRetireObservation occurrence pc cache) (filter cfg_retirement_observation events)).
 { apply filter_In; split; [exact H|reflexivity]. }
 unfold cfg_retirement_count; destruct (filter cfg_retirement_observation events); simpl in *; [contradiction|lia].
Qed.
