(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Compare two fetch schedules by their ordered cache/resource events, not by
   equal LR request lists or equal primitive pipeline stages.  Idle rounds
   neither change cache facts nor reset service history.  The scheduling
   semantics must establish the common resource word and the round inequality;
   these premises are deliberately visible in the composition theorem. *)
From Stdlib Require Import QArith ZArith List Lqa Lia.
From WcetProof Require Import LRArithmetic LRClock LRSemantics LRFetchSemantics.
Import ListNotations.
Local Open Scope Q_scope.

Section ResourceWord.
Context {Address MustCache : Type}.
Variable must_hit : MustCache -> Address -> bool.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Fixpoint lr_fetch_resource_word (events : list (@lr_fetch_event Address MustCache)) :=
  match events with
  | [] => []
  | LRFetchIdle :: rest => lr_fetch_resource_word rest
  | event :: rest => event :: lr_fetch_resource_word rest
  end.

Lemma lr_fetch_resource_word_idempotent events :
  lr_fetch_resource_word (lr_fetch_resource_word events) = lr_fetch_resource_word events.
Proof.
  induction events as [|event rest IH]; simpl; [reflexivity|].
  destruct event; simpl; rewrite IH; reflexivity.
Qed.

Lemma lr_fetch_resource_word_append left right :
  lr_fetch_resource_word (left ++ right) =
    lr_fetch_resource_word left ++ lr_fetch_resource_word right.
Proof.
  induction left as [|event rest IH]; simpl; [reflexivity|].
  destruct event; simpl; rewrite IH; reflexivity.
Qed.

Fixpoint lr_fetch_cache_fold must (events : list (@lr_fetch_event Address MustCache)) :=
  match events with
  | [] => must
  | LRFetch address :: rest => lr_fetch_cache_fold (must_access must address) rest
  | LRFetchIdle :: rest => lr_fetch_cache_fold must rest
  | LRFetchRetire extra :: rest | LRFetchControl extra :: rest =>
      lr_fetch_cache_fold (must_join must extra) rest
  end.

Lemma lr_fetch_shadow_cache_fold charge events shadow :
  lr_fetch_shadow_cache
    (lr_fetch_shadow_run must_hit must_access must_join charge events shadow) =
  lr_fetch_cache_fold (lr_fetch_shadow_cache shadow) events.
Proof.
  revert shadow. induction events as [|event rest IH]; intros shadow; simpl; [reflexivity|].
  rewrite IH. destruct event; reflexivity.
Qed.

Lemma lr_fetch_cache_erase_idle must events :
  lr_fetch_cache_fold must (lr_fetch_resource_word events) = lr_fetch_cache_fold must events.
Proof.
  revert must. induction events as [|event rest IH]; intros must; simpl; [reflexivity|].
  destruct event; simpl; apply IH.
Qed.

Lemma lr_fetch_misses_erase_idle must events :
  lr_fetch_shadow_misses must_hit must_access must_join must (lr_fetch_resource_word events) =
  lr_fetch_shadow_misses must_hit must_access must_join must events.
Proof.
  revert must. induction events as [|event rest IH]; intros must; simpl; [reflexivity|].
  destruct event; simpl; rewrite IH; reflexivity.
Qed.

Theorem lr_fetch_common_word_cache charge actual calculated shadow :
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  lr_fetch_shadow_cache
    (lr_fetch_shadow_run must_hit must_access must_join charge actual shadow) =
  lr_fetch_shadow_cache
    (lr_fetch_shadow_run must_hit must_access must_join charge calculated shadow).
Proof.
  intros Hword. rewrite !lr_fetch_shadow_cache_fold.
  rewrite <- (lr_fetch_cache_erase_idle _ actual),
          <- (lr_fetch_cache_erase_idle _ calculated), Hword. reflexivity.
Qed.

Theorem lr_fetch_common_word_misses must actual calculated :
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  lr_fetch_shadow_misses must_hit must_access must_join must actual =
  lr_fetch_shadow_misses must_hit must_access must_join must calculated.
Proof.
  intros Hword. rewrite <- (lr_fetch_misses_erase_idle _ actual),
    <- (lr_fetch_misses_erase_idle _ calculated), Hword. reflexivity.
Qed.

Theorem lr_fetch_common_word_clock charge actual calculated shadow :
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  (lr_fetch_round_count actual <= lr_fetch_round_count calculated)%nat ->
  lr_fetch_upper_clock
    (lr_fetch_shadow_run must_hit must_access must_join charge actual shadow) <=
  lr_fetch_upper_clock
    (lr_fetch_shadow_run must_hit must_access must_join charge calculated shadow).
Proof.
  intros Hword Hrounds. rewrite !lr_fetch_shadow_clock_exact.
  rewrite (lr_fetch_common_word_misses _ _ _ Hword).
  assert (Hcount : lr_natQ (lr_fetch_round_count actual) <=
                   lr_natQ (lr_fetch_round_count calculated)).
  { unfold lr_natQ, Qle; simpl. lia. }
  lra.
Qed.

(* Keep every occurrence's hit classification, including repeated addresses.
   A count inequality alone would not establish the scheduler's pointwise
   fetch-readiness premise. *)
Fixpoint lr_fetch_must_hits must (events : list (@lr_fetch_event Address MustCache)) :=
  match events with
  | [] => []
  | LRFetch address :: rest =>
      must_hit must address :: lr_fetch_must_hits (must_access must address) rest
  | LRFetchIdle :: rest => lr_fetch_must_hits must rest
  | LRFetchRetire extra :: rest | LRFetchControl extra :: rest =>
      lr_fetch_must_hits (must_join must extra) rest
  end.
Lemma lr_fetch_must_hits_erase_idle must events :
  lr_fetch_must_hits must (lr_fetch_resource_word events) = lr_fetch_must_hits must events.
Proof.
  revert must. induction events as [|event rest IH]; intros must; simpl; [reflexivity|].
  destruct event; simpl; rewrite IH; reflexivity.
Qed.
Theorem lr_fetch_common_word_must_hits must actual calculated :
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  lr_fetch_must_hits must actual = lr_fetch_must_hits must calculated.
Proof.
  intros Hword. rewrite <- (lr_fetch_must_hits_erase_idle _ actual),
    <- (lr_fetch_must_hits_erase_idle _ calculated), Hword. reflexivity.
Qed.
End ResourceWord.

Section TimingComposition.
Context {Address ConcreteCache MustCache : Type}.
Variable cache_contains : MustCache -> ConcreteCache -> Prop.
Variable concrete_hit : ConcreteCache -> Address -> bool.
Variable must_hit : MustCache -> Address -> bool.
Variable concrete_access : ConcreteCache -> Address -> ConcreteCache.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.
Hypothesis fetch_must_hit_sound : forall must concrete address,
  cache_contains must concrete -> must_hit must address = true ->
  concrete_hit concrete address = true.
Hypothesis fetch_access_contains : forall must concrete address,
  cache_contains must concrete ->
  cache_contains (must_access must address) (concrete_access concrete address).
Hypothesis fetch_join_contains : forall must concrete extra,
  cache_contains must concrete -> cache_contains (must_join must extra) concrete.

Fixpoint lr_fetch_actual_hits concrete (events : list (@lr_fetch_event Address MustCache)) :=
  match events with
  | [] => []
  | LRFetch address :: rest =>
      concrete_hit concrete address :: lr_fetch_actual_hits (concrete_access concrete address) rest
  | LRFetchIdle :: rest | LRFetchRetire _ :: rest | LRFetchControl _ :: rest =>
      lr_fetch_actual_hits concrete rest
  end.
Definition lr_fetch_hit_covered (actual must : bool) := must = true -> actual = true.

Theorem lr_fetch_each_hit_covered events must concrete :
  cache_contains must concrete ->
  Forall2 lr_fetch_hit_covered (lr_fetch_actual_hits concrete events)
    (lr_fetch_must_hits must_hit must_access must_join must events).
Proof.
  revert must concrete. induction events as [|event rest IH]; intros must concrete Hcontains;
    simpl; [constructor|].
  destruct event; simpl.
  - constructor.
    + unfold lr_fetch_hit_covered. apply fetch_must_hit_sound, Hcontains.
    + apply IH, fetch_access_contains, Hcontains.
  - apply IH, Hcontains.
  - apply IH, fetch_join_contains, Hcontains.
  - apply IH, fetch_join_contains, Hcontains.
Qed.

Theorem lr_fetch_each_retimed_hit_covered actual calculated must concrete :
  cache_contains must concrete ->
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  Forall2 lr_fetch_hit_covered (lr_fetch_actual_hits concrete actual)
    (lr_fetch_must_hits must_hit must_access must_join must calculated).
Proof.
  intros Hcontains Hword.
  rewrite <- (lr_fetch_common_word_must_hits must_hit must_access must_join
    must actual calculated Hword).
  apply lr_fetch_each_hit_covered, Hcontains.
Qed.

Definition lr_fetch_miss_bit (hit : bool) : nat := if hit then 0%nat else 1%nat.
Theorem lr_fetch_hit_covered_delay actual must :
  lr_fetch_hit_covered actual must ->
  (lr_fetch_miss_bit actual <= lr_fetch_miss_bit must)%nat.
Proof.
  unfold lr_fetch_hit_covered, lr_fetch_miss_bit.
  destruct actual, must; intros H; simpl; try lia; discriminate (H eq_refl).
Qed.

Theorem lr_fetch_each_retimed_delay_covered actual calculated must concrete :
  cache_contains must concrete ->
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  Forall2 (fun actualHit mustHit =>
    (lr_fetch_miss_bit actualHit <= lr_fetch_miss_bit mustHit)%nat)
    (lr_fetch_actual_hits concrete actual)
    (lr_fetch_must_hits must_hit must_access must_join must calculated).
Proof.
  intros Hcontains Hword.
  pose proof (lr_fetch_each_retimed_hit_covered _ _ _ _ Hcontains Hword) as Hcovered.
  induction Hcovered; constructor; auto using lr_fetch_hit_covered_delay.
Qed.

(* No equality between actual and calculated hit classifications, requests,
   service completions, or stage vectors is required.  In particular the
   shadow may charge a request for a concrete hit. *)
Theorem lr_fetch_retimed_run_sound theta rho requestSize upperSize charge
    actual calculated before after shadow :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize ->
  lr_fetch_run concrete_hit concrete_access theta rho requestSize actual before after ->
  lr_fetch_covers cache_contains theta rho shadow before ->
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  (lr_fetch_round_count actual <= lr_fetch_round_count calculated)%nat ->
  lr_fetch_covers cache_contains theta rho
    (lr_fetch_shadow_run must_hit must_access must_join charge calculated shadow) after.
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Hrun Hinitial Hword Hrounds.
  destruct (lr_fetch_run_sound cache_contains concrete_hit must_hit concrete_access
    must_access must_join fetch_must_hit_sound fetch_access_contains fetch_join_contains
    theta rho requestSize upperSize charge actual before after shadow
    Htheta Hrate Hcharge Hcapacity Hsize Hrun Hinitial) as [Hcache [Hclock Henvelope]].
  pose proof (lr_fetch_common_word_cache must_hit must_access must_join
    charge actual calculated shadow Hword) as Hcacheeq.
  pose proof (lr_fetch_common_word_clock must_hit must_access must_join
    charge actual calculated shadow Hword Hrounds) as Htime.
  unfold lr_fetch_covers. rewrite Hcacheeq in Hcache. split; [exact Hcache|].
  split; eapply Qle_trans; eauto.
Qed.

Corollary lr_fetch_rounded_retimed_run_sound theta rho requestSize upperSize
    actual calculated before after shadow :
  0 <= theta -> 0 < rho -> requestSize <= upperSize ->
  lr_fetch_run concrete_hit concrete_access theta rho requestSize actual before after ->
  lr_fetch_covers cache_contains theta rho shadow before ->
  lr_fetch_resource_word actual = lr_fetch_resource_word calculated ->
  (lr_fetch_round_count actual <= lr_fetch_round_count calculated)%nat ->
  lr_fetch_covers cache_contains theta rho
    (lr_fetch_shadow_run must_hit must_access must_join
      (inject_Z (lr_ceiling theta rho upperSize)) calculated shadow) after.
Proof.
  intros Htheta Hrate Hsize Hrun Hinitial Hword Hrounds.
  eapply lr_fetch_retimed_run_sound; eauto.
  - apply lr_ceiling_at_least_one.
  - apply lr_ceiling_outward.
Qed.
End TimingComposition.

Print Assumptions lr_fetch_retimed_run_sound.
Print Assumptions lr_fetch_rounded_retimed_run_sound.
