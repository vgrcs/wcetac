(* SPDX-License-Identifier: BSD-3-Clause
   Count/progress evidence bounds all architectural retirements, including
   unselected instructions. This is not a pipeline-round or cycle bound. *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderTermination CfgLocalTiming CfgSourceProjection CfgTraversalAccounting.
Import ListNotations.
Open Scope Z_scope.

Theorem cfg_checked_progress_bounds_all_visits program parameters delay exit initial rows sites terms offsets upper ranks cap
 before visits after :
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst before) ->
 cfg_trace_visits program parameters delay before visits after ->
 (length visits<=Z.to_nat ((cap+1)*upper+cap))%nat.
Proof.
 intros Hcheck Hinitial Hvisits.
 eapply order_total_prefix_length; [exact Hcheck|exact Hinitial|].
 apply cfg_source_visits_counted; eapply cfg_trace_visits_source_sound; exact Hvisits.
Qed.

Theorem cfg_completed_trace_has_bounded_total_visits program parameters delay exit initial rows sites terms offsets upper ranks cap
 before clock labels events after finish :
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst before) ->
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 exists visits,cfg_trace_visits program parameters delay before visits after /\
 (length visits<=Z.to_nat ((cap+1)*upper+cap))%nat.
Proof.
 intros Hcheck Hinitial Htrace.
 destruct (cfg_completed_trace_has_visits _ _ _ _ _ _ _ _ _ Htrace) as [visits Hvisit].
 exists visits; split; [exact Hvisit|].
 eapply cfg_checked_progress_bounds_all_visits; eauto.
Qed.

(* No arbitrarily large retirement prefixes. This alone does not exclude an
   infinite round execution with finitely many retirements: local progress and
   exit handling must be composed separately. *)
Corollary cfg_checked_progress_excludes_unbounded_retirements program parameters delay exit initial rows sites terms offsets upper ranks cap before :
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst before) ->
 ~(forall n,exists visits after,cfg_trace_visits program parameters delay before visits after /\
 (n<=length visits)%nat).
Proof.
 intros Hcheck Hinitial Hall.
 destruct (Hall (S (Z.to_nat ((cap+1)*upper+cap)))) as [visits [after [Hvisit Hlength]]].
 pose proof (cfg_checked_progress_bounds_all_visits _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck Hinitial Hvisit).
 lia.
Qed.

From WcetProof Require Import CfgObservationAccounting.
Theorem cfg_checked_progress_bounds_retirement_observations program parameters delay exit initial rows sites terms offsets upper ranks cap
 before clock labels events after finish :
 order_total_check program exit initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst before) ->
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 (cfg_retirement_count events<=Z.to_nat ((cap+1)*upper+cap))%nat.
Proof.
 intros Hcheck Hinitial Htrace.
 destruct (cfg_completed_trace_observations_bounded_by_visits _ _ _ _ _ _ _ _ _ Htrace)
 as [visits [Hvisit Hcount]].
 pose proof (cfg_checked_progress_bounds_all_visits _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcheck Hinitial Hvisit).
 lia.
Qed.
