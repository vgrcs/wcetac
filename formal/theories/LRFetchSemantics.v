(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Operational product of concrete cache accesses and LR service, with a
   coordinated shadow cache and upper clock along the ACTUAL event word.
   Hit/miss decisions are computed separately from the two caches.  A missing
   must fact may conservatively charge a concrete hit; no common hit/miss
   classification is a premise.  This is not an assertion that primitive
   concrete and abstract pipeline stages agree after each update.

   Retirement/control events represent zero-time resource synchronization,
   retaining all issued accesses and the actual service history.  All rounds
   spent executing control or draining a pipeline must appear as explicit
   fetch/idle events.  The later scheduler argument compares differing round
   counts at corresponding completion observations; this module does not
   supply that event alignment or a pipeline implementation correspondence.

   Cache containment is a semantic interface instantiated separately by the
   exact LRU/must operations.  Real misses use LRSemantics service witnesses,
   never an assumed finish bound or uniform individual response bound. *)
From Stdlib Require Import QArith Qminmax List Lqa Arith.
From WcetProof Require Import LRArithmetic LRService LRClock LRSemantics.
Import ListNotations.
Local Open Scope Q_scope.

Section FetchProduct.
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

Record lr_fetch_concrete_state := {
  lr_fetch_concrete_cache : ConcreteCache;
  lr_fetch_service : lr_service_state
}.
Record lr_fetch_shadow_state := {
  lr_fetch_shadow_cache : MustCache;
  lr_fetch_upper_clock : Q
}.
Inductive lr_fetch_event :=
| LRFetch (address : Address)
| LRFetchIdle
| LRFetchRetire (extra : MustCache)
| LRFetchControl (extra : MustCache).

Definition lr_fetch_ordinary_service state : lr_service_state :=
  {| lr_service_clock := lr_service_clock state + 1;
     lr_service_block := lr_service_block state |}.

Inductive lr_fetch_step theta rho requestSize :
    lr_fetch_event -> lr_fetch_concrete_state -> lr_fetch_concrete_state -> Prop :=
| lr_fetch_hit_step state address :
    concrete_hit (lr_fetch_concrete_cache state) address = true ->
    lr_fetch_step theta rho requestSize (LRFetch address) state
      {| lr_fetch_concrete_cache := concrete_access (lr_fetch_concrete_cache state) address;
         lr_fetch_service := lr_fetch_ordinary_service (lr_fetch_service state) |}
| lr_fetch_miss_step state address afterService :
    concrete_hit (lr_fetch_concrete_cache state) address = false ->
    lr_service_step theta rho (LRServiceRequest requestSize)
      (lr_fetch_service state) afterService ->
    lr_fetch_step theta rho requestSize (LRFetch address) state
      {| lr_fetch_concrete_cache := concrete_access (lr_fetch_concrete_cache state) address;
         lr_fetch_service := afterService |}
| lr_fetch_idle_step state :
    lr_fetch_step theta rho requestSize LRFetchIdle state
      {| lr_fetch_concrete_cache := lr_fetch_concrete_cache state;
         lr_fetch_service := lr_fetch_ordinary_service (lr_fetch_service state) |}
| lr_fetch_retire_step state extra :
    lr_fetch_step theta rho requestSize (LRFetchRetire extra) state state
| lr_fetch_control_step state extra :
    lr_fetch_step theta rho requestSize (LRFetchControl extra) state state.

Definition lr_fetch_shadow_step charge event shadow : lr_fetch_shadow_state :=
  match event with
  | LRFetch address =>
      {| lr_fetch_shadow_cache := must_access (lr_fetch_shadow_cache shadow) address;
         lr_fetch_upper_clock := lr_fetch_upper_clock shadow +
           (if must_hit (lr_fetch_shadow_cache shadow) address then 1 else charge) |}
  | LRFetchIdle =>
      {| lr_fetch_shadow_cache := lr_fetch_shadow_cache shadow;
         lr_fetch_upper_clock := lr_fetch_upper_clock shadow + 1 |}
  | LRFetchRetire extra | LRFetchControl extra =>
      {| lr_fetch_shadow_cache := must_join (lr_fetch_shadow_cache shadow) extra;
         lr_fetch_upper_clock := lr_fetch_upper_clock shadow |}
  end.

Definition lr_fetch_covers theta rho shadow concrete :=
  cache_contains (lr_fetch_shadow_cache shadow) (lr_fetch_concrete_cache concrete) /\
  lr_service_clock (lr_fetch_service concrete) <= lr_fetch_upper_clock shadow /\
  lr_service_envelope theta rho (lr_fetch_service concrete) <= lr_fetch_upper_clock shadow.

Lemma lr_fetch_service_charge theta rho requestSize upperSize charge before after U :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize ->
  lr_service_step theta rho (LRServiceRequest requestSize) before after ->
  lr_service_clock before <= U -> lr_service_envelope theta rho before <= U ->
  lr_service_clock after <= U + charge /\
  lr_service_envelope theta rho after <= U + charge.
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Hstep Hclock Henvelope.
  destruct (lr_service_step_observation theta rho (LRServiceRequest requestSize)
    before after U U Htheta Hrate Hstep Hclock Henvelope) as [Hclock' Henvelope'].
  assert (Hfinish : lr_finish theta rho U U requestSize <= U + charge).
  { eapply lr_finish_bounded; eauto; apply Qle_refl. }
  simpl in Hclock', Henvelope'. split; [|lra].
  eapply Qle_trans; [exact Hclock'|]. apply lr_qmax_upper; lra.
Qed.

Theorem lr_fetch_step_sound theta rho requestSize upperSize charge event before after shadow :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize ->
  lr_fetch_step theta rho requestSize event before after ->
  lr_fetch_covers theta rho shadow before ->
  lr_fetch_covers theta rho (lr_fetch_shadow_step charge event shadow) after.
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Hstep [Hcache [Hclock Henvelope]].
  inversion Hstep; subst; unfold lr_fetch_covers, lr_fetch_shadow_step;
    simpl; try (split; [apply fetch_join_contains; exact Hcache|split; assumption]).
  - split; [apply fetch_access_contains; exact Hcache|].
    unfold lr_fetch_ordinary_service, lr_service_envelope in *; simpl in *.
    destruct (must_hit (lr_fetch_shadow_cache shadow) address); split; lra.
  - split; [apply fetch_access_contains; exact Hcache|].
    destruct (must_hit (lr_fetch_shadow_cache shadow) address) eqn:Hmust.
    + pose proof (fetch_must_hit_sound _ _ _ Hcache Hmust). congruence.
    + eapply lr_fetch_service_charge; eauto.
  - split; [exact Hcache|].
    unfold lr_fetch_ordinary_service, lr_service_envelope in *; simpl in *.
    split; lra.
Qed.

Theorem lr_fetch_control_keeps_service theta rho requestSize before after extra :
  lr_fetch_step theta rho requestSize (LRFetchControl extra) before after ->
  lr_fetch_service after = lr_fetch_service before /\
  lr_fetch_concrete_cache after = lr_fetch_concrete_cache before.
Proof. intros Hstep. inversion Hstep; subst; split; reflexivity. Qed.
Theorem lr_fetch_retire_keeps_service theta rho requestSize before after extra :
  lr_fetch_step theta rho requestSize (LRFetchRetire extra) before after ->
  lr_fetch_service after = lr_fetch_service before /\
  lr_fetch_concrete_cache after = lr_fetch_concrete_cache before.
Proof. intros Hstep. inversion Hstep; subst; split; reflexivity. Qed.

Inductive lr_fetch_run theta rho requestSize :
    list lr_fetch_event -> lr_fetch_concrete_state -> lr_fetch_concrete_state -> Prop :=
| lr_fetch_run_nil state : lr_fetch_run theta rho requestSize [] state state
| lr_fetch_run_cons event rest before middle after :
    lr_fetch_step theta rho requestSize event before middle ->
    lr_fetch_run theta rho requestSize rest middle after ->
    lr_fetch_run theta rho requestSize (event :: rest) before after.
Fixpoint lr_fetch_shadow_run charge events shadow :=
  match events with [] => shadow | event :: rest =>
    lr_fetch_shadow_run charge rest (lr_fetch_shadow_step charge event shadow)
  end.

Theorem lr_fetch_run_sound theta rho requestSize upperSize charge events before after shadow :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize ->
  lr_fetch_run theta rho requestSize events before after ->
  lr_fetch_covers theta rho shadow before ->
  lr_fetch_covers theta rho (lr_fetch_shadow_run charge events shadow) after.
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Hrun.
  revert shadow. induction Hrun; intros shadow Hcovers; simpl; [exact Hcovers|].
  apply IHHrun. eapply lr_fetch_step_sound; eauto.
Qed.

Definition lr_fetch_initial theta concrete : lr_fetch_concrete_state :=
  {| lr_fetch_concrete_cache := concrete; lr_fetch_service := lr_service_initial theta |}.
Definition lr_fetch_initial_shadow must : lr_fetch_shadow_state :=
  {| lr_fetch_shadow_cache := must; lr_fetch_upper_clock := 0 |}.
Theorem lr_fetch_initial_covers theta rho must concrete :
  cache_contains must concrete ->
  lr_fetch_covers theta rho (lr_fetch_initial_shadow must) (lr_fetch_initial theta concrete).
Proof.
  intros Hcache. unfold lr_fetch_covers, lr_fetch_initial_shadow, lr_fetch_initial; simpl.
  split; [exact Hcache|]. split; [apply Qle_refl|].
  rewrite (proj2 (lr_service_initial_observation theta rho)). apply Qle_refl.
Qed.

Fixpoint lr_fetch_round_count (events : list lr_fetch_event) : nat :=
  match events with
  | [] => O
  | LRFetch _ :: rest | LRFetchIdle :: rest => S (lr_fetch_round_count rest)
  | LRFetchRetire _ :: rest | LRFetchControl _ :: rest => lr_fetch_round_count rest
  end.
Fixpoint lr_fetch_shadow_misses must (events : list lr_fetch_event) : nat :=
  match events with
  | [] => O
  | LRFetch address :: rest =>
      (if must_hit must address then O else 1)%nat +
      lr_fetch_shadow_misses (must_access must address) rest
  | LRFetchIdle :: rest => lr_fetch_shadow_misses must rest
  | LRFetchRetire extra :: rest | LRFetchControl extra :: rest =>
      lr_fetch_shadow_misses (must_join must extra) rest
  end.
Theorem lr_fetch_shadow_clock_exact charge events shadow :
  lr_fetch_upper_clock (lr_fetch_shadow_run charge events shadow) ==
    lr_fetch_upper_clock shadow + lr_natQ (lr_fetch_round_count events) +
    (charge - 1) * lr_natQ (lr_fetch_shadow_misses (lr_fetch_shadow_cache shadow) events).
Proof.
  revert shadow. induction events as [|event rest IH]; intros shadow; simpl.
  - unfold lr_natQ; simpl; ring.
  - rewrite IH. destruct event; simpl.
    + destruct (must_hit (lr_fetch_shadow_cache shadow) address); simpl;
        rewrite !lr_natQ_successor; ring.
    + rewrite lr_natQ_successor; ring.
    + reflexivity.
    + reflexivity.
Qed.

Corollary lr_fetch_counted_bound theta rho requestSize upperSize charge events before after shadow :
  0 <= theta -> 0 < rho -> 1 <= charge -> theta + upperSize/rho <= charge ->
  requestSize <= upperSize ->
  lr_fetch_run theta rho requestSize events before after ->
  lr_fetch_covers theta rho shadow before ->
  lr_service_clock (lr_fetch_service after) <=
    lr_fetch_upper_clock shadow + lr_natQ (lr_fetch_round_count events) +
    (charge - 1) * lr_natQ (lr_fetch_shadow_misses (lr_fetch_shadow_cache shadow) events) /\
  lr_service_envelope theta rho (lr_fetch_service after) <=
    lr_fetch_upper_clock shadow + lr_natQ (lr_fetch_round_count events) +
    (charge - 1) * lr_natQ (lr_fetch_shadow_misses (lr_fetch_shadow_cache shadow) events).
Proof.
  intros Htheta Hrate Hcharge Hcapacity Hsize Hrun Hinitial.
  destruct (lr_fetch_run_sound theta rho requestSize upperSize charge events before after shadow
    Htheta Hrate Hcharge Hcapacity Hsize Hrun Hinitial) as [_ [Hclock Henvelope]].
  rewrite lr_fetch_shadow_clock_exact in Hclock, Henvelope. split; assumption.
Qed.

Corollary lr_fetch_rounded_run_sound theta rho requestSize upperSize events before after shadow :
  0 <= theta -> 0 < rho -> requestSize <= upperSize ->
  lr_fetch_run theta rho requestSize events before after ->
  lr_fetch_covers theta rho shadow before ->
  lr_fetch_covers theta rho
    (lr_fetch_shadow_run (inject_Z (lr_ceiling theta rho upperSize)) events shadow) after.
Proof.
  intros Htheta Hrate Hsize Hrun Hcovers. eapply lr_fetch_run_sound; eauto.
  - apply lr_ceiling_at_least_one.
  - apply lr_ceiling_outward.
Qed.
(* Erase cache/resource bookkeeping by COMPUTING service events from the
   actual cache at each access.  Resource boundaries do not reset history. *)
Fixpoint lr_fetch_service_events requestSize concrete (events : list lr_fetch_event) :=
  match events with
  | [] => []
  | LRFetch address :: rest =>
      (if concrete_hit concrete address then LRServiceIdle else LRServiceRequest requestSize) ::
      lr_fetch_service_events requestSize (concrete_access concrete address) rest
  | LRFetchIdle :: rest => LRServiceIdle :: lr_fetch_service_events requestSize concrete rest
  | LRFetchRetire _ :: rest | LRFetchControl _ :: rest =>
      lr_fetch_service_events requestSize concrete rest
  end.
Theorem lr_fetch_run_service_projection theta rho requestSize events before after :
  lr_fetch_run theta rho requestSize events before after ->
  lr_service_run theta rho
    (lr_fetch_service_events requestSize (lr_fetch_concrete_cache before) events)
    (lr_fetch_service before) (lr_fetch_service after).
Proof.
  intros Hrun. induction Hrun as [state|event rest before middle after Hstep Hrun IH].
  - constructor.
  - inversion Hstep; subst; simpl in *.
    + rewrite H. econstructor; [constructor|exact IH].
    + rewrite H. econstructor; eauto.
    + econstructor; [constructor|exact IH].
    + exact IH.
    + exact IH.
Qed.
Theorem lr_fetch_run_preserves_work theta rho requestSize events before after :
  lr_fetch_run theta rho requestSize events before after ->
  lr_service_work_nonnegative (lr_fetch_service before) ->
  lr_service_work_nonnegative (lr_fetch_service after).
Proof.
  intros Hrun Hwork. eapply lr_service_run_preserves_work; [|exact Hwork].
  exact (lr_fetch_run_service_projection theta rho requestSize events before after Hrun).
Qed.
Fixpoint lr_fetch_request_count (events : list lr_service_event) : nat :=
  match events with
  | [] => O
  | LRServiceIdle :: rest => lr_fetch_request_count rest
  | LRServiceRequest _ :: rest => S (lr_fetch_request_count rest)
  end.
Fixpoint lr_fetch_actual_misses concrete (events : list lr_fetch_event) : nat :=
  match events with
  | [] => O
  | LRFetch address :: rest =>
      (if concrete_hit concrete address then O else 1)%nat +
      lr_fetch_actual_misses (concrete_access concrete address) rest
  | LRFetchIdle :: rest | LRFetchRetire _ :: rest | LRFetchControl _ :: rest =>
      lr_fetch_actual_misses concrete rest
  end.
Theorem lr_fetch_service_request_count requestSize concrete events :
  lr_fetch_request_count (lr_fetch_service_events requestSize concrete events) =
    lr_fetch_actual_misses concrete events.
Proof.
  revert concrete. induction events as [|event rest IH]; intros concrete; simpl; [reflexivity|].
  destruct event; simpl; try apply IH.
  destruct (concrete_hit concrete address); simpl; rewrite IH; reflexivity.
Qed.
End FetchProduct.


Print Assumptions lr_fetch_step_sound.
Print Assumptions lr_fetch_run_sound.
Print Assumptions lr_fetch_shadow_clock_exact.
Print Assumptions lr_fetch_rounded_run_sound.
Print Assumptions lr_fetch_run_service_projection.
Print Assumptions lr_fetch_service_request_count.
