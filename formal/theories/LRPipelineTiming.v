(* SPDX-License-Identifier: BSD-3-Clause
   Ordinary-segment composition of scheduling, snapshot ownership, must-cache
   containment and LR service. Per-execution coherence identifies occurrence
   IDs and logical rounds with the operational timing observation. It does not
   assume common cache operands, miss order, round domination or a time bound.
   Three-slot representation/decoder correspondence and control selection are
   outside this finite ordinary-segment theorem. *)
From Stdlib Require Import List Bool Arith Lia QArith Lqa.
From WcetProof Require Import PipelineSchedule PipelinePrefix LRArithmetic
  LRFetchSemantics LRFetchAlignment LRFetchSnapshots CacheLRU LRFetchLRU.
Import ListNotations.

Record lr_pipeline_round := {
  lr_pipeline_issue_id : option nat;
  lr_pipeline_retired_ids : list nat
}.

Section RoundWords.
Context {Address : Type}.
Variable address : nat -> Address.
Definition lr_pipeline_tag (event : pipeline_event) : @lr_snapshot_event nat Address :=
  match event with PipelineFetch i => LRSnapshotIssue i (address i)
    | PipelineRetire i => LRSnapshotRetire i end.
Definition lr_pipeline_round_word round : list (@lr_snapshot_event nat Address) :=
  (match lr_pipeline_issue_id round with
   | Some i => LRSnapshotIssue i (address i) | None => LRSnapshotIdle end) ::
  map (@LRSnapshotRetire nat Address) (lr_pipeline_retired_ids round).
Definition lr_pipeline_round_word_list rounds := flat_map lr_pipeline_round_word rounds.

(* Each admitted scheduler round emits one access or idle, followed by its
   zero-time retirement/import observations. Source timing and occurrence
   interpretation is checked per execution; no two-execution relation is
   supplied here. *)
Record lr_pipeline_coherent t count endpoint rounds : Prop := {
  lr_pipeline_coherent_endpoint : (endpoint < count)%nat;
  lr_pipeline_coherent_rounds : List.length rounds = S (pipeline_retire t endpoint);
  lr_pipeline_coherent_word :
    lr_snapshot_resource_word (lr_pipeline_round_word_list rounds) =
    map lr_pipeline_tag (pipeline_completed_word t count endpoint)
}.
Lemma lr_pipeline_snapshot_count_append left right :
  @lr_snapshot_round_count nat Address (left ++ right) =
  (lr_snapshot_round_count left + lr_snapshot_round_count right)%nat.
Proof. induction left as [|event rest IH]; simpl; [reflexivity|]. destruct event; simpl; lia. Qed.
Lemma lr_pipeline_snapshot_retire_count indices :
  lr_snapshot_round_count (map (@LRSnapshotRetire nat Address) indices) = 0%nat.
Proof. induction indices; simpl; assumption || reflexivity. Qed.
Lemma lr_pipeline_one_round round :
  lr_snapshot_round_count (lr_pipeline_round_word round) = 1%nat.
Proof.
  unfold lr_pipeline_round_word. destruct (lr_pipeline_issue_id round); simpl;
    rewrite lr_pipeline_snapshot_retire_count; reflexivity.
Qed.
Theorem lr_pipeline_count_rounds rounds :
  lr_snapshot_round_count (lr_pipeline_round_word_list rounds) = List.length rounds.
Proof.
  induction rounds as [|round rest IH]; [reflexivity|].
  change (lr_snapshot_round_count (lr_pipeline_round_word round ++ lr_pipeline_round_word_list rest) = S (List.length rest)).
  rewrite lr_pipeline_snapshot_count_append, lr_pipeline_one_round, IH. reflexivity.
Qed.
Theorem lr_pipeline_coherent_common_word p t q u count endpoint actual calculated :
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  lr_pipeline_coherent t count endpoint actual ->
  lr_pipeline_coherent u count endpoint calculated ->
  lr_snapshot_resource_word (lr_pipeline_round_word_list actual) =
  lr_snapshot_resource_word (lr_pipeline_round_word_list calculated).
Proof.
  intros Ht Hu Ha Hc. rewrite (lr_pipeline_coherent_word _ _ _ _ Ha),
    (lr_pipeline_coherent_word _ _ _ _ Hc).
  apply pipeline_completed_observations_independent with (p:=p) (q:=q); try assumption.
  exact (lr_pipeline_coherent_endpoint _ _ _ _ Ha).
Qed.
End RoundWords.

Definition lr_pipeline_classification p endpoint (hits : list bool) : Prop :=
  (endpoint < List.length hits)%nat /\
  forall j, (j <= endpoint)%nat -> pipeline_fetch_extra p j = negb (nth j hits true).
Lemma lr_pipeline_classification_extra p endpoint hits j :
  lr_pipeline_classification p endpoint hits -> (j <= endpoint)%nat ->
  pipeline_extra p j = lr_fetch_miss_bit (nth j hits true).
Proof.
  intros [_ Hbits] Hj. unfold pipeline_extra. rewrite Hbits by assumption.
  unfold lr_fetch_miss_bit. destruct (nth j hits true); reflexivity.
Qed.
Lemma lr_pipeline_forall2_nth {A B : Type} (R : A -> B -> Prop) xs ys leftDefault rightDefault :
  Forall2 R xs ys -> R leftDefault rightDefault ->
  forall j, R (nth j xs leftDefault) (nth j ys rightDefault).
Proof.
  intros H Hdefault. induction H; intros j; destruct j; simpl; auto.
Qed.
Lemma lr_pipeline_trace_prefix p t count prefix :
  pipeline_round_trace p t count -> (prefix <= count)%nat -> pipeline_round_trace p t prefix.
Proof.
  intros H Hcount. destruct H as [Hi Hd Ht]. constructor; intros i Hbound;
    [apply Hi|apply Hd|apply Ht]; lia.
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

(* The stored snapshots are recomputed, not supplied as arbitrary join
   operands. The actual-side expansion tracks a must-cache shadow of its
   cache word; concrete retirements themselves retain the current cache. *)
Theorem lr_pipeline_expanded_word p t q u count endpoint actual calculated
    initial actualEvents actualLast calculatedEvents calculatedLast :
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  lr_pipeline_coherent address t count endpoint actual ->
  lr_pipeline_coherent address u count endpoint calculated ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address actual) initial = Some (actualEvents,actualLast) ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address calculated) initial = Some (calculatedEvents,calculatedLast) ->
  lr_fetch_resource_word actualEvents = lr_fetch_resource_word calculatedEvents /\
  actualLast = calculatedLast.
Proof.
  intros Ht Hu Ha Hc Hactual Hcalculated.
  eapply lr_snapshot_common_word_expansion; [|exact Hactual|exact Hcalculated].
  exact (lr_pipeline_coherent_common_word address p t q u count endpoint actual calculated Ht Hu Ha Hc).
Qed.

Theorem lr_pipeline_retirement_dominates p t q u count endpoint actualEvents calculatedEvents must concrete :
  pipeline_round_trace p t count -> pipeline_round_trace q u count -> (endpoint < count)%nat ->
  (forall j, (j <= endpoint)%nat -> pipeline_resources p j = pipeline_resources q j) ->
  cache_contains must concrete ->
  lr_fetch_resource_word actualEvents = lr_fetch_resource_word calculatedEvents ->
  lr_pipeline_classification p endpoint (lr_fetch_actual_hits concrete_hit concrete_access concrete actualEvents) ->
  lr_pipeline_classification q endpoint (lr_fetch_must_hits must_hit must_access must_join must calculatedEvents) ->
  (pipeline_retire t endpoint <= pipeline_retire u endpoint)%nat.
Proof.
  intros Ht Hu Hend Hresources Hcontains Hword Hp Hq.
  pose proof (lr_fetch_each_retimed_delay_covered cache_contains concrete_hit must_hit
    concrete_access must_access must_join must_hit_sound access_contains join_contains
    actualEvents calculatedEvents must concrete Hcontains Hword) as Hbits.
  assert (Hmore : forall j, (j < S endpoint)%nat -> pipeline_extra p j <= pipeline_extra q j).
  { intros j Hj. rewrite (lr_pipeline_classification_extra p endpoint _ j Hp ltac:(lia)),
      (lr_pipeline_classification_extra q endpoint _ j Hq ltac:(lia)).
    exact (lr_pipeline_forall2_nth (fun a b => (lr_fetch_miss_bit a <= lr_fetch_miss_bit b)%nat)
      _ _ true true Hbits (Nat.le_refl 0) j). }
  pose proof (pipeline_same_resources_monotone p q t u (S endpoint)
    (lr_pipeline_trace_prefix p t count (S endpoint) Ht ltac:(lia))
    (lr_pipeline_trace_prefix q u count (S endpoint) Hu ltac:(lia))
    (fun j Hj => Hresources j ltac:(lia)) Hmore endpoint ltac:(lia)) as [_ [_ Hretire]].
  exact Hretire.
Qed.

Theorem lr_pipeline_expanded_rounds t count endpoint rounds initial events last :
  lr_pipeline_coherent address t count endpoint rounds ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address rounds) initial = Some (events,last) ->
  lr_fetch_round_count events = S (pipeline_retire t endpoint).
Proof.
  intros Hcoherent Hexpand.
  rewrite (lr_snapshot_expanded_round_count Nat.eq_dec must_access must_join _ _ _ _ Hexpand).
  rewrite lr_pipeline_count_rounds. exact (lr_pipeline_coherent_rounds address _ _ _ _ Hcoherent).
Qed.

(* This theorem's semantic premises are individual operational traces, event
   interpretation, classifications computed from the respective caches, and
   LR service. Neither a shared request list nor the conclusion's bound is a
   premise. The common snapshot operands, delay order and round inequality
   are derived in the proof. *)
Theorem lr_pipeline_ordinary_timing_sound theta rho requestSize upperSize charge
    p t q u count endpoint actual calculated actualEvents calculatedEvents
    actualLast calculatedLast before after shadow :
  (0 <= theta)%Q -> (0 < rho)%Q -> (1 <= charge)%Q ->
  (theta + upperSize/rho <= charge)%Q -> (requestSize <= upperSize)%Q ->
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  (forall j, (j <= endpoint)%nat -> pipeline_resources p j = pipeline_resources q j) ->
  lr_pipeline_coherent address t count endpoint actual ->
  lr_pipeline_coherent address u count endpoint calculated ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address actual)
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) = Some (actualEvents,actualLast) ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address calculated)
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
  destruct (lr_pipeline_expanded_word p t q u count endpoint actual calculated _ _ _ _ _
    Ht Hu Ha Hc Hactual Hcalculated) as [Hword Hlast].
  assert (Hretire : (pipeline_retire t endpoint <= pipeline_retire u endpoint)%nat).
  { eapply lr_pipeline_retirement_dominates; eauto.
    - exact (lr_pipeline_coherent_endpoint address _ _ _ _ Ha).
    - exact (proj1 Hinitial). }
  eapply lr_fetch_retimed_run_sound; eauto.
  rewrite (lr_pipeline_expanded_rounds _ _ _ _ _ _ _ Ha Hactual),
    (lr_pipeline_expanded_rounds _ _ _ _ _ _ _ Hc Hcalculated). lia.
Qed.
End Composition.

Print Assumptions lr_pipeline_coherent_common_word.
Print Assumptions lr_pipeline_retirement_dominates.
Print Assumptions lr_pipeline_ordinary_timing_sound.

Section LRUPipeline.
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
Corollary lr_lru_pipeline_rounded_timing_sound theta rho requestSize upperSize
    p t q u count endpoint actual calculated actualEvents calculatedEvents
    actualLast calculatedLast before after shadow :
  (0 <= theta)%Q -> (0 < rho)%Q -> (requestSize <= upperSize)%Q ->
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  (forall j, (j <= endpoint)%nat -> pipeline_resources p j = pipeline_resources q j) ->
  lr_pipeline_coherent address t count endpoint actual ->
  lr_pipeline_coherent address u count endpoint calculated ->
  lr_snapshot_expand Nat.eq_dec access join
    (lr_pipeline_round_word_list address actual)
    (lr_snapshot_empty (lr_fetch_shadow_cache shadow)) = Some (actualEvents,actualLast) ->
  lr_snapshot_expand Nat.eq_dec access join
    (lr_pipeline_round_word_list address calculated)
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
  eapply lr_pipeline_ordinary_timing_sound with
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
End LRUPipeline.
Print Assumptions lr_lru_pipeline_rounded_timing_sound.
