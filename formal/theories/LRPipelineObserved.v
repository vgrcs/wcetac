(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Local product of emitted occurrence events, saved cache snapshots and
   cache-derived fetch labels. The actual side uses LR service transitions;
   its must snapshots are proof bookkeeping and never decide real requests.
   Both products derive their event words and classification lists locally.
   They formalize ordinary logical observations, not the Haskell task vector. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEmission PipelineEmissionPrefix PipelineSnapshotAdmission
  LRArithmetic LRFetchSemantics LRFetchAlignment LRFetchSnapshots
  LRFetchClassification LRObservedCoverage LRPipelineTiming CacheLRU LRFetchLRU.
Import ListNotations.

Section ObservedRuns.
Context {Address ConcreteCache MustCache : Type}.
Variable concrete_hit : ConcreteCache -> Address -> bool.
Variable concrete_access : ConcreteCache -> Address -> ConcreteCache.
Variable must_hit : MustCache -> Address -> bool.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Inductive lr_observed_actual_run theta rho size : nat ->
    list (@lr_snapshot_event nat Address) ->
    @lr_snapshot_state nat MustCache -> @lr_fetch_concrete_state ConcreteCache ->
    @lr_snapshot_state nat MustCache -> @lr_fetch_concrete_state ConcreteCache ->
    list (@lr_classified_event Address MustCache) -> Prop :=
| lr_observed_actual_nil next snapshots state :
    lr_observed_actual_run theta rho size next [] snapshots state snapshots state []
| lr_observed_actual_cons next raw rest snapshots before updated middle final after event labels :
    lr_snapshot_step Nat.eq_dec must_access must_join raw snapshots = Some (event,updated) ->
    lr_fetch_step concrete_hit concrete_access theta rho size event before middle ->
    lr_observed_actual_run theta rho size (lr_classified_next next event)
      rest updated middle final after labels ->
    lr_observed_actual_run theta rho size next (raw::rest) snapshots before final after
      (lr_classify_one concrete_hit (lr_fetch_concrete_cache before) next event :: labels).

Inductive lr_observed_must_run charge : nat ->
    list (@lr_snapshot_event nat Address) ->
    @lr_snapshot_state nat MustCache -> @lr_fetch_shadow_state MustCache ->
    @lr_snapshot_state nat MustCache -> @lr_fetch_shadow_state MustCache ->
    list (@lr_classified_event Address MustCache) -> Prop :=
| lr_observed_must_nil next snapshots state :
    lr_observed_must_run charge next [] snapshots state snapshots state []
| lr_observed_must_cons next raw rest snapshots before updated final after event labels :
    lr_snapshot_step Nat.eq_dec must_access must_join raw snapshots = Some (event,updated) ->
    lr_observed_must_run charge (lr_classified_next next event) rest updated
      (lr_fetch_shadow_step must_hit must_access must_join charge event before) final after labels ->
    lr_observed_must_run charge next (raw::rest) snapshots before final after
      (lr_classify_one must_hit (lr_fetch_shadow_cache before) next event :: labels).

Theorem lr_observed_actual_projection theta rho size next raw snapshots before final after labels :
  lr_observed_actual_run theta rho size next raw snapshots before final after labels ->
  lr_snapshot_expand Nat.eq_dec must_access must_join raw snapshots =
    Some (lr_classified_erase_list labels,final) /\
  lr_classified_actual_run concrete_hit concrete_access theta rho size next labels before after.
Proof.
  intros Hrun. induction Hrun.
  - split; [reflexivity|constructor].
  - destruct IHHrun as [Hexpand Hclassified]. split.
    + simpl. rewrite H,Hexpand. unfold lr_classified_erase_list; simpl.
      rewrite lr_classify_one_erases. reflexivity.
    + econstructor; eauto.
Qed.

Theorem lr_observed_must_projection charge next raw snapshots before final after labels :
  lr_observed_must_run charge next raw snapshots before final after labels ->
  lr_snapshot_expand Nat.eq_dec must_access must_join raw snapshots =
    Some (lr_classified_erase_list labels,final) /\
  lr_classified_must_run must_hit must_access must_join charge next labels before after.
Proof.
  intros Hrun. induction Hrun.
  - split; [reflexivity|constructor].
  - destruct IHHrun as [Hexpand Hclassified]. split.
    + simpl. rewrite H,Hexpand. unfold lr_classified_erase_list; simpl.
      rewrite lr_classify_one_erases. reflexivity.
    + constructor; exact Hclassified.
Qed.

(* Every ordinary operational fetch run over a successful snapshot expansion
   has this locally observed form. The instrumentation does not discard an
   execution merely because its cache classifications differ from a shadow. *)
Theorem lr_observed_actual_exists theta rho size raw snapshots events final before after :
  lr_snapshot_expand Nat.eq_dec must_access must_join raw snapshots = Some (events,final) ->
  lr_fetch_run concrete_hit concrete_access theta rho size events before after ->
  forall next, exists labels,
    lr_observed_actual_run theta rho size next raw snapshots before final after labels /\
    lr_classified_erase_list labels = events.
Proof.
  revert snapshots events final before after.
  induction raw as [|item rest IH]; intros snapshots events final before after Hexpand Hrun next.
  - simpl in Hexpand. inversion Hexpand; subst. inversion Hrun; subst.
    exists []; split; [constructor|reflexivity].
  - simpl in Hexpand.
    destruct (lr_snapshot_step Nat.eq_dec must_access must_join item snapshots)
      as [[event updated]|] eqn:Hstep; [|discriminate].
    destruct (lr_snapshot_expand Nat.eq_dec must_access must_join rest updated)
      as [[tail finalState]|] eqn:Htail; [|discriminate].
    inversion Hexpand; subst.
    inversion Hrun as [|event0 rest0 before0 middle0 after0 Hfetch Htailrun]; subst.
    destruct (IH _ _ _ _ _ Htail Htailrun (lr_classified_next next event)) as [labels [Hlabels Herase]].
    exists (lr_classify_one concrete_hit (lr_fetch_concrete_cache before) next event :: labels).
    split; [econstructor; eauto|].
    unfold lr_classified_erase_list in *; simpl. rewrite lr_classify_one_erases,Herase. reflexivity.
Qed.

Theorem lr_observed_must_exists charge raw snapshots events final :
  lr_snapshot_expand Nat.eq_dec must_access must_join raw snapshots = Some (events,final) ->
  forall before next, exists labels,
    lr_observed_must_run charge next raw snapshots before final
      (lr_fetch_shadow_run must_hit must_access must_join charge events before) labels /\
    lr_classified_erase_list labels = events.
Proof.
  revert snapshots events final.
  induction raw as [|item rest IH]; intros snapshots events final Hexpand before next.
  - simpl in Hexpand. inversion Hexpand; subst. exists []; split; [constructor|reflexivity].
  - simpl in Hexpand.
    destruct (lr_snapshot_step Nat.eq_dec must_access must_join item snapshots)
      as [[event updated]|] eqn:Hstep; [|discriminate].
    destruct (lr_snapshot_expand Nat.eq_dec must_access must_join rest updated)
      as [[tail finalState]|] eqn:Htail; [|discriminate].
    inversion Hexpand; subst.
    destruct (IH _ _ _ Htail (lr_fetch_shadow_step must_hit must_access must_join charge event before)
      (lr_classified_next next event)) as [labels [Hlabels Herase]].
    exists (lr_classify_one must_hit (lr_fetch_shadow_cache before) next event :: labels).
    split; [econstructor; eauto|].
    unfold lr_classified_erase_list in *; simpl. rewrite lr_classify_one_erases,Herase. reflexivity.
Qed.
End ObservedRuns.

Section ObservationAdmission.
Context {Address ConcreteCache MustCache : Type}.
Variable address : nat -> Address.
Variable concrete_hit : ConcreteCache -> Address -> bool.
Variable concrete_access : ConcreteCache -> Address -> ConcreteCache.
Variable must_hit : MustCache -> Address -> bool.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

(* Snapshot instrumentation is total on ordinary operational lifetimes.
   Every actual service run of the resulting events has local labels; no
   proposed global classification or successful-expansion premise is needed. *)
Theorem lr_observed_actual_admission p t count endpoint rounds cache theta rho size :
  pipeline_round_trace p t count -> pipeline_emission t count endpoint rounds ->
  exists events final,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      (lr_pipeline_round_word_list address rounds) (lr_snapshot_empty cache) = Some (events,final) /\
    forall (before after : @lr_fetch_concrete_state ConcreteCache),
      lr_fetch_run concrete_hit concrete_access theta rho size events before after ->
      forall next, exists labels,
        lr_observed_actual_run concrete_hit concrete_access must_access must_join
          theta rho size next (lr_pipeline_round_word_list address rounds)
          (lr_snapshot_empty cache) before final after labels /\
        lr_classified_erase_list labels = events.
Proof.
  intros Htrace Hemission.
  destruct (pipeline_emission_snapshots_exist address must_access must_join
    p t count endpoint rounds cache Htrace Hemission) as [events [final [Hexpand Hlive]]].
  exists events,final. split; [exact Hexpand|]. intros before after Hrun next.
  eapply lr_observed_actual_exists; eauto.
Qed.

Theorem lr_observed_must_admission p t count endpoint rounds charge before next :
  pipeline_round_trace p t count -> pipeline_emission t count endpoint rounds ->
  exists final after labels,
    lr_observed_must_run must_hit must_access must_join charge next
      (lr_pipeline_round_word_list address rounds)
      (lr_snapshot_empty (lr_fetch_shadow_cache before)) before final after labels.
Proof.
  intros Htrace Hemission.
  destruct (pipeline_emission_snapshots_exist address must_access must_join
    p t count endpoint rounds (lr_fetch_shadow_cache before) Htrace Hemission)
    as [events [final [Hexpand Hlive]]].
  destruct (lr_observed_must_exists must_hit must_access must_join charge _ _ _ _ Hexpand before next)
    as [labels [Hrun Herase]]. eauto.
Qed.
End ObservationAdmission.

Section ObservedComposition.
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

(* Programs are derived from local cache decisions. Each trace supplies only
   its operational guards and per-round emissions. Global ordering, complete
   bit coverage, common snapshot operands and timing domination are derived.
   The trace stops at the issued prefix: no default labels beyond that prefix
   constrain future instructions. Resource and address meanings are still
   supplied instruction semantics. *)
Theorem lr_observed_pipeline_timing_sound theta rho requestSize upperSize charge
    resources t u count endpoint actual calculated actualLabels calculatedLabels
    actualLast calculatedLast before after shadow calculatedAfter :
  (0 <= theta)%Q -> (0 < rho)%Q -> (1 <= charge)%Q ->
  (theta + upperSize/rho <= charge)%Q -> (requestSize <= upperSize)%Q ->
  pipeline_round_trace (lr_classified_program resources actualLabels) t (pipeline_observed_count count endpoint) ->
  pipeline_round_trace (lr_classified_program resources calculatedLabels) u (pipeline_observed_count count endpoint) ->
  (endpoint < count)%nat ->
  pipeline_emission t (pipeline_observed_count count endpoint) endpoint actual ->
  pipeline_emission u (pipeline_observed_count count endpoint) endpoint calculated ->
  lr_observed_actual_run concrete_hit concrete_access must_access must_join
    theta rho requestSize 0 (lr_pipeline_round_word_list address actual)
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) before actualLast after actualLabels ->
  lr_observed_must_run must_hit must_access must_join charge 0
    (lr_pipeline_round_word_list address calculated)
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) shadow calculatedLast calculatedAfter calculatedLabels ->
  lr_fetch_covers cache_contains theta rho shadow before ->
  lr_fetch_covers cache_contains theta rho calculatedAfter after.
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Ht Hu Hend Ha Hc Hactual Hcalculated Hinitial.
  assert (Hprefix : (endpoint < pipeline_observed_count count endpoint)%nat) by
    (unfold pipeline_observed_count; lia).
  destruct (lr_observed_actual_projection concrete_hit concrete_access must_access must_join
    _ _ _ _ _ _ _ _ _ _ Hactual) as [HexpandA HclassA].
  destruct (lr_observed_must_projection must_hit must_access must_join
    _ _ _ _ _ _ _ _ Hcalculated) as [HexpandC HclassC].
  pose proof (lr_classified_must_erasure must_hit must_access must_join _ _ _ _ _ HclassC) as HeraseC.
  rewrite <- HeraseC.
  eapply lr_pipeline_ordinary_timing_sound with
    (address:=address) (concrete_hit:=concrete_hit) (concrete_access:=concrete_access)
    (requestSize:=requestSize) (upperSize:=upperSize)
    (p:=lr_classified_program resources actualLabels) (t:=t)
    (q:=lr_classified_program resources calculatedLabels) (u:=u)
    (count:=pipeline_observed_count count endpoint) (endpoint:=endpoint) (actual:=actual) (calculated:=calculated)
    (actualEvents:=lr_classified_erase_list actualLabels)
    (actualLast:=actualLast) (calculatedLast:=calculatedLast) (before:=before); eauto.
  - eapply pipeline_emission_coherent; eauto.
  - eapply pipeline_emission_coherent; eauto.
  - eapply lr_classified_actual_program; [exact HclassA|].
    eapply lr_observed_actual_endpoint_covered with
      (address:=address) (must_access:=must_access) (must_join:=must_join)
      (p:=lr_classified_program resources actualLabels) (t:=t) (rounds:=actual); eauto.
  - eapply lr_classified_must_program; [exact HclassC|].
    eapply lr_observed_must_endpoint_covered with
      (address:=address) (p:=lr_classified_program resources calculatedLabels)
      (t:=u) (rounds:=calculated); eauto.
  - eapply lr_classified_actual_erasure; exact HclassA.
Qed.
End ObservedComposition.

Print Assumptions lr_observed_actual_admission.
Print Assumptions lr_observed_must_admission.
Print Assumptions lr_observed_pipeline_timing_sound.

Section ObservedLRU.
Context {Address Value : Type}.
Variable address_eq_dec : forall x y : Address, {x=y}+{x<>y}.
Variable value_eq_dec : forall x y : Value, {x=y}+{x<>y}.
Variable capacity : nat.
Variable instruction : Address -> Value.
Variable address : nat -> Address.
Local Notation access := (cache_must_access address_eq_dec capacity instruction).
Local Notation actual_access := (cache_concrete_access address_eq_dec capacity instruction).
Local Notation join := (cache_must_join value_eq_dec).

Corollary lr_lru_observed_pipeline_timing_sound theta rho requestSize upperSize
    resources t u count endpoint actual calculated actualLabels calculatedLabels
    actualLast calculatedLast before after shadow calculatedAfter :
  (0 <= theta)%Q -> (0 < rho)%Q -> (requestSize <= upperSize)%Q ->
  pipeline_round_trace (lr_classified_program resources actualLabels) t (pipeline_observed_count count endpoint) ->
  pipeline_round_trace (lr_classified_program resources calculatedLabels) u (pipeline_observed_count count endpoint) ->
  (endpoint < count)%nat ->
  pipeline_emission t (pipeline_observed_count count endpoint) endpoint actual ->
  pipeline_emission u (pipeline_observed_count count endpoint) endpoint calculated ->
  lr_observed_actual_run cache_hit actual_access access join
    theta rho requestSize 0 (lr_pipeline_round_word_list address actual)
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) before actualLast after actualLabels ->
  lr_observed_must_run cache_hit access join (inject_Z (lr_ceiling theta rho upperSize)) 0
    (lr_pipeline_round_word_list address calculated)
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) shadow calculatedLast calculatedAfter calculatedLabels ->
  lr_lru_covers theta rho shadow before ->
  lr_lru_covers theta rho calculatedAfter after.
Proof.
  intros Htheta Hrate Hsize Ht Hu Hend Ha Hc Hactual Hcalculated Hinitial.
  eapply lr_observed_pipeline_timing_sound with
    (address:=address) (concrete_hit:=cache_hit) (concrete_access:=actual_access)
    (must_hit:=cache_hit) (must_access:=access) (must_join:=join)
    (requestSize:=requestSize) (upperSize:=upperSize)
    (resources:=resources) (t:=t) (u:=u) (count:=count) (endpoint:=endpoint)
    (actual:=actual) (calculated:=calculated)
    (actualLabels:=actualLabels) (calculatedLabels:=calculatedLabels)
    (actualLast:=actualLast) (calculatedLast:=calculatedLast) (before:=before); eauto.
  - exact cache_must_hit_sound.
  - exact (cache_must_access_contains address_eq_dec capacity instruction).
  - intros a c extra H. apply cache_join_contains_left, H.
  - apply lr_ceiling_at_least_one.
  - apply lr_ceiling_outward; assumption.
Qed.
End ObservedLRU.
Print Assumptions lr_lru_observed_pipeline_timing_sound.
