(* SPDX-License-Identifier: BSD-3-Clause
   Semantic adapter to independently validated potential obligations. This is
   not an executable memory-potential checker or an inference algorithm. *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import AssemblyOrderSemantics AssemblyMemoryCFG PotentialCount
 MemoryPipelineTiming MemoryPipelineProjection.
Import ListNotations.
Open Scope Z_scope.
Definition memory_source_step p s t := memory_cfg_next p s=Some t.
Definition memory_source_increment (charge:Z->Z) (s t:memory_cfg_state) := charge(order_pc(fst s)).
Definition memory_visit_count (charge:Z->Z) visits := fold_right(fun pc n=>charge pc+n) 0 visits.

Lemma memory_counted_prepend p charge first next final count rounds :
 memory_source_step p first next ->
 counted_path (memory_source_step p)(memory_source_increment charge) next final count rounds ->
 counted_path (memory_source_step p)(memory_source_increment charge) first final
 (memory_source_increment charge first next+count)(S rounds).
Proof.
 intros Hfirst Hpath; induction Hpath.
 - replace(memory_source_increment charge first s+0) with (0+memory_source_increment charge first s) by lia.
   econstructor; [constructor|exact Hfirst].
 - replace(memory_source_increment charge first s+(count+memory_source_increment charge t u))
   with ((memory_source_increment charge first s+count)+memory_source_increment charge t u) by lia.
   econstructor; eauto.
Qed.
Theorem memory_source_visits_counted p charge before visits after :
 memory_source_visits p before visits after ->
 counted_path (memory_source_step p)(memory_source_increment charge) before after
 (memory_visit_count charge visits)(length visits).
Proof.
 intro H; induction H; [constructor|].
 change(counted_path(memory_source_step p)(memory_source_increment charge) state final
 (memory_source_increment charge state next+memory_visit_count charge visits)(S(length visits))).
 eapply memory_counted_prepend; eauto.
Qed.

Theorem memory_potential_bounds_pipeline_visits p parameters delay invariant potential charge upper
 before clock labels events after finish :
 count_invariant_closed(memory_source_step p) invariant ->
 potential_local(memory_source_step p)(memory_source_increment charge) invariant potential ->
 (forall s,invariant s -> 0<=potential s) ->
 invariant(fst before) -> potential(fst before)<=upper ->
 memory_completed_trace p parameters delay before clock labels events after finish ->
 exists visits,memory_trace_visits p parameters delay before visits after /\
 0<=memory_visit_count charge visits<=upper.
Proof.
 intros Hclosed Hlocal Hnonneg Hinitial Hupper Htrace.
 destruct(memory_completed_trace_has_visits _ _ _ _ _ _ _ _ _ Htrace) as [visits Hvisits].
 exists visits; split; [exact Hvisits|].
 eapply potential_prefix_bound; [exact Hclosed|exact Hlocal|exact Hnonneg|exact Hinitial|exact Hupper|].
 apply memory_source_visits_counted; eapply memory_trace_visits_source_sound; exact Hvisits.
Qed.

From WcetProof Require Import AssemblyMemoryPotential AssemblyPotentialBase.
Theorem memory_checked_potential_bounds_pipeline_visits p parameters delay evidence sites terms offsets upper
 before clock labels events after finish :
 memory_potential_check p evidence sites terms offsets upper=true ->
 memory_cfg_gamma(memory_cfg_entry p)(fst before) ->
 memory_completed_trace p parameters delay before clock labels events after finish ->
 exists visits,memory_trace_visits p parameters delay before visits after /\
 0<=memory_visit_count(potential_charge sites)visits<=upper.
Proof.
 intros Hcheck Hinitial Htrace.
 destruct(memory_completed_trace_has_visits _ _ _ _ _ _ _ _ _ Htrace) as [visits Hvisits].
 exists visits; split; [exact Hvisits|].
 eapply memory_checked_potential_prefix_bound; [exact Hcheck|exact Hinitial|].
 exact(memory_source_visits_counted p (potential_charge sites) _ _ _
 (memory_trace_visits_source_sound _ _ _ _ _ _ Hvisits)).
Qed.

From WcetProof Require Import AssemblyMemoryProgress MemoryPipelineAccounting CfgObservationAccounting.
Theorem memory_checked_total_bounds_retirements p parameters delay evidence sites terms offsets upper ranks cap
 before clock labels events after finish :
 memory_total_check p evidence sites terms offsets upper ranks cap=true ->
 memory_cfg_gamma(memory_cfg_entry p)(fst before) ->
 memory_completed_trace p parameters delay before clock labels events after finish ->
 (cfg_retirement_count events<=Z.to_nat((cap+1)*upper+cap))%nat.
Proof.
 intros Hcheck Hi Htrace.
 destruct(memory_completed_trace_observations_bounded_by_visits _ _ _ _ _ _ _ _ _ Htrace)
 as [visits [Hvisit Hcount]].
 pose proof(memory_source_visits_counted p (potential_charge sites) _ _ _
 (memory_trace_visits_source_sound _ _ _ _ _ _ Hvisit)) as Hpath.
 pose proof(memory_total_prefix_length _ _ _ _ _ _ _ _ _ _ _ _ Hcheck Hi Hpath).
 lia.
Qed.
