(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Local cache decisions label each fetch with its occurrence and computed
   miss bit.  Actual labels accompany existing service/cache transitions;
   calculated labels accompany the deterministic must-cache shadow update.
   Each side allocates occurrence IDs locally in issue order.  Neither side
   receives a supplied global hit list, and no cross-run class order is a
   premise.  The scheduler program's fetch bits are derived from these labels.

   The module supplies cache classification and erasure, not the slot-machine
   emission theorem connecting these occurrences to timed issue/retire rounds.
   Resource lists remain externally fixed instruction semantics. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import PipelineSchedule LRFetchSemantics LRFetchAlignment LRPipelineTiming.
Import ListNotations.

Section Labels.
Context {Address MustCache : Type}.
Inductive lr_classified_event :=
| LRClassifiedFetch (occurrence : nat) (address : Address) (miss : bool)
| LRClassifiedIdle
| LRClassifiedRetire (extra : MustCache)
| LRClassifiedControl (extra : MustCache).
Definition lr_classified_erase label : @lr_fetch_event Address MustCache :=
  match label with
  | LRClassifiedFetch _ address _ => LRFetch address
  | LRClassifiedIdle => LRFetchIdle
  | LRClassifiedRetire extra => LRFetchRetire extra
  | LRClassifiedControl extra => LRFetchControl extra
  end.
Definition lr_classified_erase_list labels := map lr_classified_erase labels.
Fixpoint lr_classified_misses labels : list bool :=
  match labels with
  | [] => []
  | LRClassifiedFetch _ _ miss :: rest => miss :: lr_classified_misses rest
  | _ :: rest => lr_classified_misses rest
  end.
Fixpoint lr_classified_ids labels : list nat :=
  match labels with
  | [] => []
  | LRClassifiedFetch occurrence _ _ :: rest => occurrence :: lr_classified_ids rest
  | _ :: rest => lr_classified_ids rest
  end.
Definition lr_classified_next next (event : @lr_fetch_event Address MustCache) :=
  match event with LRFetch _ => S next | _ => next end.
Definition lr_classify_one {Cache : Type} (hit : Cache -> Address -> bool) cache next event :=
  match event with
  | LRFetch address => LRClassifiedFetch next address (negb (hit cache address))
  | LRFetchIdle => LRClassifiedIdle
  | LRFetchRetire extra => LRClassifiedRetire extra
  | LRFetchControl extra => LRClassifiedControl extra
  end.
Lemma lr_classify_one_erases {Cache : Type} hit (cache : Cache) next event :
  lr_classified_erase (lr_classify_one hit cache next event) = event.
Proof. destruct event; reflexivity. Qed.
Definition lr_classified_program resources labels :=
  PipelineProgram (fun index => nth index (lr_classified_misses labels) false) resources.
Lemma lr_classified_program_from_hits resources labels hits endpoint :
  lr_classified_misses labels = map negb hits -> (endpoint < length hits)%nat ->
  lr_pipeline_classification (lr_classified_program resources labels) endpoint hits.
Proof.
  intros Hbits Hbound. split; [exact Hbound|]. intros j Hj.
  unfold lr_classified_program; simpl. rewrite Hbits.
  exact (map_nth negb hits true j).
Qed.
End Labels.

Section ActualClassification.
Context {Address ConcreteCache MustCache : Type}.
Variable concrete_hit : ConcreteCache -> Address -> bool.
Variable concrete_access : ConcreteCache -> Address -> ConcreteCache.

(* The constructor computes the label from the incoming concrete cache.
   The operational step independently decides whether LR service is needed. *)
Inductive lr_classified_actual_run theta rho requestSize : nat ->
    list (@lr_classified_event Address MustCache) ->
    @lr_fetch_concrete_state ConcreteCache -> @lr_fetch_concrete_state ConcreteCache -> Prop :=
| lr_classified_actual_nil next state :
    lr_classified_actual_run theta rho requestSize next [] state state
| lr_classified_actual_cons next event before middle rest after :
    lr_fetch_step concrete_hit concrete_access theta rho requestSize event before middle ->
    lr_classified_actual_run theta rho requestSize (lr_classified_next next event) rest middle after ->
    lr_classified_actual_run theta rho requestSize next
      (lr_classify_one concrete_hit (lr_fetch_concrete_cache before) next event :: rest) before after.

Theorem lr_classified_actual_erasure theta rho requestSize next labels before after :
  lr_classified_actual_run theta rho requestSize next labels before after ->
  lr_fetch_run concrete_hit concrete_access theta rho requestSize
    (lr_classified_erase_list labels) before after.
Proof.
  intros Hrun. induction Hrun; [constructor|].
  change (lr_fetch_run concrete_hit concrete_access theta rho requestSize
    (lr_classified_erase (lr_classify_one concrete_hit (lr_fetch_concrete_cache before) next event) ::
      lr_classified_erase_list rest) before after).
  rewrite lr_classify_one_erases. econstructor; eauto.
Qed.
Theorem lr_classified_actual_hits theta rho requestSize next labels before after :
  lr_classified_actual_run theta rho requestSize next labels before after ->
  lr_classified_misses labels =
    map negb (lr_fetch_actual_hits concrete_hit concrete_access
      (lr_fetch_concrete_cache before) (lr_classified_erase_list labels)).
Proof.
  intros Hrun. induction Hrun; [reflexivity|].
  unfold lr_classified_erase_list in *; simpl. rewrite lr_classify_one_erases.
  inversion H; subst; simpl in *; rewrite IHHrun; reflexivity.
Qed.
Theorem lr_classified_actual_ids theta rho requestSize next labels before after :
  lr_classified_actual_run theta rho requestSize next labels before after ->
  lr_classified_ids labels = seq next (length (lr_classified_misses labels)).
Proof.
  intros Hrun. induction Hrun; [reflexivity|].
  destruct event; simpl in *; rewrite IHHrun; reflexivity.
Qed.
Theorem lr_classified_actual_program theta rho requestSize labels before after resources endpoint :
  lr_classified_actual_run theta rho requestSize 0 labels before after ->
  (endpoint < length (lr_fetch_actual_hits concrete_hit concrete_access
    (lr_fetch_concrete_cache before) (lr_classified_erase_list labels)))%nat ->
  lr_pipeline_classification (lr_classified_program resources labels) endpoint
    (lr_fetch_actual_hits concrete_hit concrete_access (lr_fetch_concrete_cache before)
      (lr_classified_erase_list labels)).
Proof.
  intros Hrun Hbound. apply lr_classified_program_from_hits; [|exact Hbound].
  eapply lr_classified_actual_hits; exact Hrun.
Qed.

(* Every existing actual run admits these derived labels. No extra semantic
   acceptance premise is introduced by the local labeling relation. *)
Theorem lr_classified_actual_exists theta rho requestSize events before after :
  lr_fetch_run concrete_hit concrete_access theta rho requestSize events before after ->
  forall next, exists labels,
    lr_classified_actual_run theta rho requestSize next labels before after /\
    lr_classified_erase_list labels = events.
Proof.
  intros Hrun. induction Hrun; intros next.
  - exists []; split; [constructor|reflexivity].
  - destruct (IHHrun (lr_classified_next next event)) as [labels [Hlabels Herase]].
    exists (lr_classify_one concrete_hit (lr_fetch_concrete_cache before) next event :: labels).
    split; [econstructor; eauto|].
    unfold lr_classified_erase_list in *; simpl. rewrite lr_classify_one_erases, Herase. reflexivity.
Qed.
End ActualClassification.

Section MustClassification.
Context {Address MustCache : Type}.
Variable must_hit : MustCache -> Address -> bool.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Inductive lr_classified_must_run charge : nat ->
    list (@lr_classified_event Address MustCache) ->
    @lr_fetch_shadow_state MustCache -> @lr_fetch_shadow_state MustCache -> Prop :=
| lr_classified_must_nil next state : lr_classified_must_run charge next [] state state
| lr_classified_must_cons next event before rest after :
    lr_classified_must_run charge (lr_classified_next next event) rest
      (lr_fetch_shadow_step must_hit must_access must_join charge event before) after ->
    lr_classified_must_run charge next
      (lr_classify_one must_hit (lr_fetch_shadow_cache before) next event :: rest) before after.

Theorem lr_classified_must_erasure charge next labels before after :
  lr_classified_must_run charge next labels before after ->
  lr_fetch_shadow_run must_hit must_access must_join charge
    (lr_classified_erase_list labels) before = after.
Proof.
  intros Hrun. induction Hrun; [reflexivity|].
  unfold lr_classified_erase_list in *; simpl. rewrite lr_classify_one_erases. exact IHHrun.
Qed.
Theorem lr_classified_must_hits charge next labels before after :
  lr_classified_must_run charge next labels before after ->
  lr_classified_misses labels =
    map negb (lr_fetch_must_hits must_hit must_access must_join
      (lr_fetch_shadow_cache before) (lr_classified_erase_list labels)).
Proof.
  intros Hrun. induction Hrun; [reflexivity|].
  unfold lr_classified_erase_list in *; simpl. rewrite lr_classify_one_erases.
  destruct event; simpl in *; rewrite IHHrun; reflexivity.
Qed.
Theorem lr_classified_must_ids charge next labels before after :
  lr_classified_must_run charge next labels before after ->
  lr_classified_ids labels = seq next (length (lr_classified_misses labels)).
Proof.
  intros Hrun. induction Hrun; [reflexivity|].
  destruct event; simpl in *; rewrite IHHrun; reflexivity.
Qed.
Theorem lr_classified_must_program charge labels before after resources endpoint :
  lr_classified_must_run charge 0 labels before after ->
  (endpoint < length (lr_fetch_must_hits must_hit must_access must_join
    (lr_fetch_shadow_cache before) (lr_classified_erase_list labels)))%nat ->
  lr_pipeline_classification (lr_classified_program resources labels) endpoint
    (lr_fetch_must_hits must_hit must_access must_join (lr_fetch_shadow_cache before)
      (lr_classified_erase_list labels)).
Proof.
  intros Hrun Hbound. apply lr_classified_program_from_hits; [|exact Hbound].
  eapply lr_classified_must_hits; exact Hrun.
Qed.
Theorem lr_classified_must_exists charge events before next :
  exists labels,
    lr_classified_must_run charge next labels before
      (lr_fetch_shadow_run must_hit must_access must_join charge events before) /\
    lr_classified_erase_list labels = events.
Proof.
  revert before next. induction events as [|event rest IH]; intros before next.
  - exists []; split; [constructor|reflexivity].
  - destruct (IH (lr_fetch_shadow_step must_hit must_access must_join charge event before)
      (lr_classified_next next event)) as [labels [Hlabels Herase]].
    exists (lr_classify_one must_hit (lr_fetch_shadow_cache before) next event :: labels).
    split; [constructor; exact Hlabels|].
    unfold lr_classified_erase_list in *; simpl. rewrite lr_classify_one_erases, Herase. reflexivity.
Qed.
End MustClassification.

Print Assumptions lr_classified_actual_erasure.
Print Assumptions lr_classified_actual_program.
Print Assumptions lr_classified_actual_ids.
Print Assumptions lr_classified_actual_exists.
Print Assumptions lr_classified_must_program.
Print Assumptions lr_classified_must_exists.
