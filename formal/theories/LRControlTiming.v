(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Control timing composition from a common segment entry. The selected stage
   and its remaining rounds are derived from the operational scheduler; the
   suffix counts need not be ordered between the two executions. Cache-derived
   classifications instead establish order of TOTAL completion rounds.

   Ordinary-prefix observations include every issued younger access. Control
   expansion discards its ownership, joins the selected snapshot, and retains
   actual service history. Reachable source task/resource and first-selection
   correspondence remain premises of the surrounding machine instantiation. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import PipelineSchedule PipelineControlTasks PipelineControlTiming
  LRArithmetic LRFetchSemantics LRFetchAlignment LRFetchSnapshots
  LRControlSnapshots LRControlWords LRPipelineTiming CacheLRU LRFetchLRU.
Import ListNotations.

Theorem lr_control_suffix_from_stage p t count selected :
  pipeline_round_trace p t count -> (selected < count)%nat ->
  lr_control_suffix_rounds t selected = control_stage_rank (pipeline_control_stage p t selected).
Proof.
  intros Htrace Hselected.
  pose proof (pipeline_control_total_rounds p t count selected Htrace Hselected) as Htotal.
  unfold pipeline_control_total, pipeline_control_base in Htotal.
  destruct selected; unfold lr_control_suffix_rounds; lia.
Qed.

(* Any admitted projected driver has the derived suffix length. The event
   interpretation does not select a convenient driver witness or add rounds
   after its stop condition. Source realization remains a separate premise. *)
Theorem lr_control_driver_suffix {Snapshot History : Type}
    (advance_metadata : control_stage -> nat -> History -> nat * History)
    (currentCache : Snapshot) p t count selected serial slots snapshot target history rounds final :
  pipeline_round_trace p t count -> (selected < count)%nat ->
  control_unique_layout serial
    (ControlPending (pipeline_control_stage p t selected) serial snapshot target history) slots ->
  control_driver advance_metadata currentCache serial (control_flush serial slots) rounds final ->
  rounds = lr_control_suffix_rounds t selected.
Proof.
  intros Htrace Hselected Hunique Hdriver.
  destruct (control_flushed_pending_completes advance_metadata currentCache serial slots
    (pipeline_control_stage p t selected) snapshot target history Hunique)
    as [canonical [Hcanonical _]].
  destruct (control_driver_deterministic _ _ _ _ _ _ _ _ Hdriver Hcanonical) as [Hrounds _].
  rewrite Hrounds. symmetry. eapply lr_control_suffix_from_stage; eauto.
Qed.

Section Composition.
Context {Address ConcreteCache MustCache : Type}.
Variable address : nat -> Address.
Variable cache_contains : MustCache -> ConcreteCache -> Prop.
Variable concrete_hit : ConcreteCache -> Address -> bool.
Variable must_hit : MustCache -> Address -> bool.
Variable concrete_access : ConcreteCache -> Address -> ConcreteCache.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.
Hypothesis must_hit_sound : forall must concrete a,
  cache_contains must concrete -> must_hit must a = true -> concrete_hit concrete a = true.
Hypothesis access_contains : forall must concrete a,
  cache_contains must concrete -> cache_contains (must_access must a) (concrete_access concrete a).
Hypothesis join_contains : forall must concrete extra,
  cache_contains must concrete -> cache_contains (must_join must extra) concrete.

(* This theorem's semantic premises are individual operational traces, event
   interpretation, classifications computed from the respective caches, and
   LR service. Neither a shared request list nor the conclusion's bound is a
   premise. The common snapshot operands, delay order and round inequality
   are derived in the proof. *)
Theorem lr_control_timing_sound theta rho requestSize upperSize charge
    p t q u count endpoint actual calculated actualEvents calculatedEvents
    actualLast calculatedLast before after shadow :
  (0 <= theta)%Q -> (0 < rho)%Q -> (1 <= charge)%Q ->
  (theta + upperSize/rho <= charge)%Q -> (requestSize <= upperSize)%Q ->
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  (forall j, (j <= endpoint)%nat -> pipeline_resources p j = pipeline_resources q j) ->
  lr_control_prefix_coherent address t count endpoint actual ->
  lr_control_prefix_coherent address u count endpoint calculated ->
  lr_control_expand must_access must_join address t endpoint actual
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) = Some (actualEvents,actualLast) ->
  lr_control_expand must_access must_join address u endpoint calculated
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) = Some (calculatedEvents,calculatedLast) ->
  lr_pipeline_classification p endpoint
    (lr_fetch_actual_hits concrete_hit concrete_access (lr_fetch_concrete_cache before) actualEvents) ->
  lr_pipeline_classification q endpoint
    (lr_fetch_must_hits must_hit must_access must_join (lr_fetch_shadow_cache shadow) calculatedEvents) ->
  lr_fetch_run concrete_hit concrete_access theta rho requestSize actualEvents before after ->
  lr_fetch_covers cache_contains theta rho shadow before ->
  lr_fetch_covers cache_contains theta rho
    (lr_fetch_shadow_run must_hit must_access must_join charge calculatedEvents shadow) after.
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Ht Hu Hresources Ha Hc
    Hactual Hcalculated Hp Hq Hrun Hinitial.
  destruct (lr_control_expanded_word must_access must_join address p t q u count endpoint actual calculated _ _ _ _ _
    Ht Hu Ha Hc Hactual Hcalculated) as [Hword Hlast].
  assert (Hretire : (pipeline_retire t endpoint <= pipeline_retire u endpoint)%nat).
  { eapply lr_pipeline_retirement_dominates; eauto.
    - exact (proj1 Ha).
    - exact (proj1 Hinitial). }
  eapply lr_fetch_retimed_run_sound; eauto.
  rewrite (lr_control_expanded_rounds must_access must_join address p t count endpoint actual _ _ _ Ht Ha Hactual),
    (lr_control_expanded_rounds must_access must_join address q u count endpoint calculated _ _ _ Hu Hc Hcalculated). lia.
Qed.
End Composition.

Print Assumptions lr_control_suffix_from_stage.
Print Assumptions lr_control_driver_suffix.
Print Assumptions lr_control_timing_sound.

Section LRUControl.
Context {Address Value : Type}.
Variable address_eq_dec : forall x y : Address, {x=y}+{x<>y}.
Variable value_eq_dec : forall x y : Value, {x=y}+{x<>y}.
Variable capacity : nat.
Variable instruction : Address -> Value.
Variable address : nat -> Address.
Local Notation access := (cache_must_access address_eq_dec capacity instruction).
Local Notation actual_access := (cache_concrete_access address_eq_dec capacity instruction).
Local Notation join := (cache_must_join value_eq_dec).

(* All cache transformer laws are discharged by the exact LRU/must model;
   no caller-supplied cache-soundness callbacks remain in this corollary. *)
Corollary lr_lru_control_rounded_timing_sound theta rho requestSize upperSize
    p t q u count endpoint actual calculated actualEvents calculatedEvents
    actualLast calculatedLast before after shadow :
  (0 <= theta)%Q -> (0 < rho)%Q -> (requestSize <= upperSize)%Q ->
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  (forall j, (j <= endpoint)%nat -> pipeline_resources p j = pipeline_resources q j) ->
  lr_control_prefix_coherent address t count endpoint actual ->
  lr_control_prefix_coherent address u count endpoint calculated ->
  lr_control_expand access join address t endpoint actual
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) = Some (actualEvents,actualLast) ->
  lr_control_expand access join address u endpoint calculated
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) = Some (calculatedEvents,calculatedLast) ->
  lr_pipeline_classification p endpoint
    (lr_fetch_actual_hits cache_hit actual_access (lr_fetch_concrete_cache before) actualEvents) ->
  lr_pipeline_classification q endpoint
    (lr_fetch_must_hits cache_hit access join (lr_fetch_shadow_cache shadow) calculatedEvents) ->
  lr_lru_run address_eq_dec capacity instruction theta rho requestSize actualEvents before after ->
  lr_lru_covers theta rho shadow before ->
  lr_lru_covers theta rho
    (lr_lru_shadow_run address_eq_dec value_eq_dec capacity instruction
      (inject_Z (lr_ceiling theta rho upperSize)) calculatedEvents shadow) after.
Proof.
  intros Htheta Hrate Hsize Ht Hu Hresources Ha Hc Hactual Hcalculated Hp Hq Hrun Hinitial.
  eapply lr_control_timing_sound with
    (address:=address) (concrete_hit:=cache_hit) (concrete_access:=actual_access)
    (requestSize:=requestSize) (upperSize:=upperSize)
    (p:=p) (t:=t) (q:=q) (u:=u) (count:=count) (endpoint:=endpoint)
    (actual:=actual) (calculated:=calculated) (actualEvents:=actualEvents)
    (actualLast:=actualLast) (calculatedLast:=calculatedLast) (before:=before); eauto.
  - exact cache_must_hit_sound.
  - exact (cache_must_access_contains address_eq_dec capacity instruction).
  - intros a c extra H. apply cache_join_contains_left, H.
  - apply lr_ceiling_at_least_one.
  - apply lr_ceiling_outward; assumption.
Qed.
End LRUControl.
Print Assumptions lr_lru_control_rounded_timing_sound.
