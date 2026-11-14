(* SPDX-License-Identifier: BSD-3-Clause
   Reuse the executable finite-cache and annotation inclusion results in the
   semantic interfaces. No supplied evidence or reachability hypothesis is
   substituted for these checked inclusion premises. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import SemanticHull CacheLRU CacheRepresentation CacheDomain
 CollectingCacheFinite PipelineCollectingDomain CollectingInvariant CollectingTimedRound
 CollectingSlots MachineRoundCore.
Import ListNotations.
Definition finite_cache_domain capacity entries :=
 cache_domain_embed capacity (fun x:Z=>x) (Some (collecting_finite_cache_gamma entries)).
Theorem finite_cache_domain_inclusion capacity lower upper :
 collecting_finite_cache_leb lower upper=true ->
 cache_domain_le capacity (fun x:Z=>x) (finite_cache_domain capacity lower) (finite_cache_domain capacity upper).
Proof.
 intro H; apply cache_domain_information_sound; now apply collecting_finite_cache_leb_information.
Qed.
Theorem finite_cache_domain_access capacity entries accessed :
 NoDup (map fst entries) ->
 cache_domain_le capacity (fun x:Z=>x)
 (cache_domain_alpha capacity (fun x:Z=>x)
   (cache_domain_post Z.eq_dec capacity (fun x:Z=>x) (collecting_finite_cache_gamma entries) accessed))
 (finite_cache_domain capacity (collecting_finite_cache_access capacity entries accessed)).
Proof.
 intro Hdup; apply cache_domain_adjunction; [apply cache_domain_post_bounded|].
 intros c [before [[Hw Hc] ->]]; split.
 - now apply cache_exact_access_preserves.
 - now apply collecting_finite_cache_access_contains.
Qed.
Theorem pipeline_annotation_domain_inclusion lower upper :
 collecting_annotation_leb lower upper=true ->
 pipeline_le (pipeline_embed [collecting_annotation_meaning lower])
   (pipeline_embed [collecting_annotation_meaning upper]).
Proof.
 intro H; apply pipeline_coverage_domain_sound; intros a [<-|[]].
 exists (collecting_annotation_meaning upper); split; [now left|].
 intros c Hg; exact (collecting_annotation_leb_contains lower upper c H Hg).
Qed.

Theorem pipeline_core_cache_domain capacity a c :
 collecting_core_gamma a c -> cache_exact_representation capacity (fun x:Z=>x) (round_core_cache c) ->
 cache_domain_gamma capacity (fun x:Z=>x)
   (cache_domain_embed capacity (fun x:Z=>x) (Some (collecting_cache a))) (round_core_cache c).
Proof. intros H Hwf; split; [exact Hwf|exact (collecting_core_cache_contains a c H)]. Qed.
Theorem pipeline_snapshot_cache_domain capacity a c :
 collecting_task_gamma a c -> cache_exact_representation capacity (fun x:Z=>x) (round_core_task_cache c) ->
 cache_domain_gamma capacity (fun x:Z=>x)
   (cache_domain_embed capacity (fun x:Z=>x) (Some (collecting_task_cache a))) (round_core_task_cache c).
Proof. intros H Hwf; split; [exact Hwf|exact (collecting_task_cache_contains a c H)]. Qed.
