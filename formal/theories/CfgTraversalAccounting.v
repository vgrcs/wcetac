(* SPDX-License-Identifier: BSD-3-Clause
   Adapter only: pipeline source projection meets independently checked value
   and potential evidence here. Pipeline semantics do not import this module. *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderPotential AssemblyPotentialBase PotentialCount CfgLocalTiming CfgSourceProjection.
Import ListNotations.
Open Scope Z_scope.

Definition cfg_visit_count sites visits :=
 fold_right (fun pc total=>potential_charge sites pc+total) 0 visits.

Lemma cfg_counted_prepend program sites first next final count rounds :
 order_step program first next ->
 counted_path (order_step program) (order_increment sites) next final count rounds ->
 counted_path (order_step program) (order_increment sites) first final
 (order_increment sites first next+count) (S rounds).
Proof.
 intros Hfirst Hpath; induction Hpath.
 - replace (order_increment sites first s+0) with (0+order_increment sites first s) by lia.
   econstructor; [constructor|exact Hfirst].
 - replace (order_increment sites first s+(count+order_increment sites t u))
   with ((order_increment sites first s+count)+order_increment sites t u) by lia.
   econstructor; eauto.
Qed.

Theorem cfg_source_visits_counted program sites before visits after :
 cfg_source_visits program before visits after ->
 counted_path (order_step program) (order_increment sites) before after
 (cfg_visit_count sites visits) (length visits).
Proof.
 intro H; induction H.
 - constructor.
 - change (counted_path (order_step program) (order_increment sites) state final
   (order_increment sites state next+cfg_visit_count sites visits) (S (length visits))).
   eapply cfg_counted_prepend; eauto.
Qed.

Theorem cfg_checked_potential_bounds_pipeline_visits program parameters delay exit initial rows sites terms offsets upper
 before clock labels events after finish :
 order_potential_check program exit initial rows sites terms offsets upper=true ->
 order_gamma initial (fst before) ->
 cfg_completed_trace program parameters delay before clock labels events after finish ->
 exists visits,cfg_trace_visits program parameters delay before visits after /\
 0<=cfg_visit_count sites visits<=upper.
Proof.
 intros Hcheck Hinitial Htrace.
 destruct (cfg_completed_trace_has_visits _ _ _ _ _ _ _ _ _ Htrace) as [visits Hvisit].
 exists visits; split; [exact Hvisit|].
 eapply order_potential_prefix_bound; [exact Hcheck|exact Hinitial|].
 apply cfg_source_visits_counted; eapply cfg_trace_visits_source_sound; exact Hvisit.
Qed.
