(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Causal calculated cache/scheduler product.  Fetch classification is read
   from the current must cache; issue saves the post-access cache and precedes
   same-round retirement.  Successful expansion and exact ownership follow
   from finite observed counts, without a complete ordinary schedule or
   assumed future completion for younger instructions.  This semantic
   construction is not a consumer loop or an extracted array refinement. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import PipelineObserved LRFetchSemantics LRFetchSnapshots LRFetchAlignment.
Import ListNotations.
Open Scope nat_scope.

Section Product.
Context {Address Cache : Type}.
Variable address : nat -> Address.
Variable must_hit : Cache -> Address -> bool.
Variable must_access : Cache -> Address -> Cache.
Variable must_join : Cache -> Cache -> Cache.

Definition lr_prefix_support low high (state : @lr_snapshot_state nat Cache) :=
  forall i, (exists cache, lr_snapshot_saved state i = Some cache) <-> low <= i < high.
Definition lr_observed_support prefix :=
  lr_prefix_support (observed_retired prefix) (observed_issued prefix).

Lemma lr_prefix_fresh low high state : lr_prefix_support low high state ->
  lr_snapshot_saved state high = None.
Proof.
  intros H. destruct (lr_snapshot_saved state high) as [cache|] eqn:He; auto.
  assert (exists c, lr_snapshot_saved state high = Some c) as Hex by (exists cache; auto).
  apply H in Hex. lia.
Qed.
Lemma lr_prefix_issue low high state : lr_prefix_support low high state -> low <= high ->
  exists after, lr_snapshot_step Nat.eq_dec must_access must_join
    (LRSnapshotIssue high (address high)) state = Some (LRFetch (address high),after) /\
    lr_prefix_support low (S high) after.
Proof.
  intros H Hle. pose proof (lr_prefix_fresh low high state H) as Hfresh.
  eexists. split; [simpl; now rewrite Hfresh|].
  intros i. simpl. destruct (Nat.eq_dec i high) as [He|Hne].
  - subst i. rewrite lr_snapshot_write_same. split; [intros; lia|].
    intros. eexists. reflexivity.
  - rewrite lr_snapshot_write_other by assumption. rewrite (H i). lia.
Qed.
Lemma lr_prefix_retire low high state : lr_prefix_support low high state -> low < high ->
  exists snapshot after, lr_snapshot_step Nat.eq_dec must_access must_join
    (LRSnapshotRetire low) state = Some (LRFetchRetire snapshot,after) /\
    lr_prefix_support (S low) high after.
Proof.
  intros H Hlt. assert (exists cache, lr_snapshot_saved state low = Some cache) as Hex by
    (apply H; lia). destruct Hex as [snapshot Hsaved].
  exists snapshot. eexists. split; [simpl; now rewrite Hsaved|].
  intros i. simpl. destruct (Nat.eq_dec i low) as [He|Hne].
  - subst i. rewrite lr_snapshot_write_same. split; [intros [c Hbad]; discriminate|]. lia.
  - rewrite lr_snapshot_write_other by assumption. rewrite (H i). lia.
Qed.

Definition lr_prefix_issue_event permit prefix : @lr_snapshot_event nat Address :=
  if permit && observed_issue_enabled prefix
  then LRSnapshotIssue (observed_issued prefix) (address (observed_issued prefix))
  else LRSnapshotIdle.
Definition lr_prefix_round_word permit prefix :=
  lr_prefix_issue_event permit prefix ::
  if observed_retire_enabled prefix then [LRSnapshotRetire (observed_retired prefix)] else [].
Definition lr_prefix_issue_count permit prefix :=
  if permit && observed_issue_enabled prefix then S (observed_issued prefix) else observed_issued prefix.
Definition lr_prefix_retire_count prefix :=
  if observed_retire_enabled prefix then S (observed_retired prefix) else observed_retired prefix.

Theorem lr_prefix_round_expand permit prefix state :
  observed_count_wf prefix -> lr_observed_support prefix state ->
  exists events after,
    lr_snapshot_expand Nat.eq_dec must_access must_join (lr_prefix_round_word permit prefix) state =
      Some (events,after) /\
    lr_prefix_support (lr_prefix_retire_count prefix) (lr_prefix_issue_count permit prefix) after.
Proof.
  intros Hcount Hsupport. destruct Hcount as [Hrd [Hdi Hir]].
  assert (Hissue : exists event middle,
    lr_snapshot_step Nat.eq_dec must_access must_join (lr_prefix_issue_event permit prefix) state =
      Some (event,middle) /\
    lr_prefix_support (observed_retired prefix) (lr_prefix_issue_count permit prefix) middle).
  { unfold lr_prefix_issue_event,lr_prefix_issue_count.
    destruct (permit && observed_issue_enabled prefix).
    - destruct (lr_prefix_issue _ _ state Hsupport ltac:(lia)) as [after [Hstep Hafter]]. eauto.
    - exists LRFetchIdle,state. split; auto. }
  destruct Hissue as [event [middle [Hstep Hmiddle]]].
  unfold lr_prefix_round_word. simpl. rewrite Hstep.
  unfold lr_prefix_retire_count. destruct (observed_retire_enabled prefix) eqn:Hretire.
  - pose proof (observed_retire_has_decode prefix Hretire) as Hpast.
    assert (Hlt : observed_retired prefix < lr_prefix_issue_count permit prefix).
    { unfold lr_prefix_issue_count. destruct (permit && observed_issue_enabled prefix); lia. }
    destruct (lr_prefix_retire _ _ middle Hmiddle Hlt) as [snapshot [after [Hret Hafter]]].
    cbn [lr_snapshot_expand]. rewrite Hret. exists [event;LRFetchRetire snapshot],after. auto.
  - exists [event],middle. auto.
Qed.

Definition lr_prefix_classification prefix (state : @lr_snapshot_state nat Cache) :=
  negb (must_hit (lr_snapshot_cache state) (address (observed_issued prefix))).
Definition lr_prefix_next resources (permit : bool) prefix state :=
  observed_step resources
    (if permit then Some (lr_prefix_classification prefix state) else None) prefix.
Definition lr_prefix_product_step resources permit prefix state :=
  match lr_snapshot_expand Nat.eq_dec must_access must_join (lr_prefix_round_word permit prefix) state with
  | None => None
  | Some (events,after) => Some (lr_prefix_next resources permit prefix state,events,after)
  end.

Lemma lr_prefix_next_issued resources permit prefix state :
  observed_issued (lr_prefix_next resources permit prefix state) = lr_prefix_issue_count permit prefix.
Proof.
  unfold lr_prefix_next,observed_step,observed_issued,lr_prefix_issue_count.
  destruct permit; destruct (observed_issue_enabled prefix); simpl; auto.
  rewrite length_app. unfold observed_issued. simpl. lia.
Qed.
Lemma lr_prefix_next_retired resources permit prefix state :
  observed_retired (lr_prefix_next resources permit prefix state) = lr_prefix_retire_count prefix.
Proof.
  unfold lr_prefix_next,observed_step,observed_retired,lr_prefix_retire_count; simpl.
  destruct (observed_retire_enabled prefix); simpl; auto.
  rewrite length_app. unfold observed_retired. simpl. lia.
Qed.
Theorem lr_prefix_product_step_admitted resources permit prefix state :
  observed_wf prefix -> lr_observed_support prefix state ->
  exists next events after,
    lr_prefix_product_step resources permit prefix state = Some (next,events,after) /\
    observed_wf next /\ lr_observed_support next after.
Proof.
  intros Hwf Hsupport.
  destruct (lr_prefix_round_expand permit prefix state (proj1 Hwf) Hsupport)
    as [events [after [Hex Hafter]]].
  exists (lr_prefix_next resources permit prefix state),events,after.
  unfold lr_prefix_product_step. rewrite Hex. split; [reflexivity|]. split.
  - apply observed_step_wf. exact Hwf.
  - unfold lr_observed_support. rewrite lr_prefix_next_issued,lr_prefix_next_retired. exact Hafter.
Qed.
Theorem lr_prefix_empty_support cache : lr_observed_support observed_empty (lr_snapshot_empty cache).
Proof. intros i. simpl. split; [intros [c H]; discriminate|]. unfold observed_retired,observed_issued; simpl. lia. Qed.
Theorem lr_prefix_classification_from_current_cache prefix state :
  lr_prefix_classification prefix state = false <->
  must_hit (lr_snapshot_cache state) (address (observed_issued prefix)) = true.
Proof. unfold lr_prefix_classification. apply negb_false_iff. Qed.
Theorem lr_prefix_gate_no_issue prefix :
  lr_prefix_issue_event false prefix = LRSnapshotIdle.
Proof. reflexivity. Qed.
Theorem lr_prefix_round_one_clock_step permit prefix :
  lr_snapshot_round_count (lr_prefix_round_word permit prefix) = 1.
Proof.
  unfold lr_prefix_round_word,lr_prefix_issue_event.
  destruct (permit && observed_issue_enabled prefix), (observed_retire_enabled prefix); reflexivity.
Qed.
Theorem lr_prefix_step_accounting resources permit prefix state next events after :
  lr_prefix_product_step resources permit prefix state = Some (next,events,after) ->
  observed_round next = S (observed_round prefix) /\
  lr_fetch_round_count events = 1 /\
  lr_fetch_cache_fold must_access must_join (lr_snapshot_cache state) events = lr_snapshot_cache after.
Proof.
  unfold lr_prefix_product_step. destruct (lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_prefix_round_word permit prefix) state) as [[output final]|] eqn:Hexpand; try discriminate.
  intros H; inversion H; subst. split; [reflexivity|]. split.
  - rewrite (lr_snapshot_expanded_round_count Nat.eq_dec must_access must_join _ _ _ _ Hexpand).
    apply lr_prefix_round_one_clock_step.
  - eapply lr_snapshot_expanded_cache. exact Hexpand.
Qed.

Lemma lr_prefix_product_step_prefix resources permit prefix state next events after :
  lr_prefix_product_step resources permit prefix state = Some (next,events,after) ->
  next = lr_prefix_next resources permit prefix state.
Proof.
  unfold lr_prefix_product_step. destruct (lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_prefix_round_word permit prefix) state) as [[output final]|]; try discriminate.
  intros H; inversion H; reflexivity.
Qed.
(* Structural well-formedness alone allows an overdue pending tail. This
   additional invariant is preserved separately and is derived for fresh
   generated runs, rather than silently strengthening admission above. *)
Theorem lr_prefix_product_step_tail_pending resources permit prefix state next events after :
  observed_ordered prefix -> observed_tail_pending prefix ->
  lr_prefix_product_step resources permit prefix state = Some (next,events,after) ->
  observed_tail_pending next.
Proof.
  intros Horder Hpending Hstep.
  rewrite (lr_prefix_product_step_prefix _ _ _ _ _ _ _ Hstep).
  apply observed_step_tail_pending; assumption.
Qed.

(* An executable finite semantic run generates labels from its own cache at
   every issue. No separate cache-compatible schedule is an input. *)
Fixpoint lr_prefix_product_run resources permits prefix state :=
  match permits with
  | [] => Some (prefix,[],state)
  | permit :: rest =>
      match lr_prefix_product_step resources permit prefix state with
      | None => None
      | Some (next,events,middle) =>
          match lr_prefix_product_run resources rest next middle with
          | None => None
          | Some (final,later,after) => Some (final,events++later,after)
          end
      end
  end.
Theorem lr_prefix_product_run_admitted resources permits prefix state :
  observed_wf prefix -> lr_observed_support prefix state ->
  exists final events after,
    lr_prefix_product_run resources permits prefix state = Some (final,events,after) /\
    observed_wf final /\ lr_observed_support final after.
Proof.
  revert prefix state. induction permits as [|permit rest IH]; intros prefix state Hwf Hsupport.
  - exists prefix,[],state. simpl. auto.
  - destruct (lr_prefix_product_step_admitted resources permit prefix state Hwf Hsupport)
      as [next [events [middle [Hstep [Hnext Hmiddle]]]]].
    destruct (IH next middle Hnext Hmiddle) as [final [later [after [Hrest Hfinal]]]].
    exists final,(events++later),after. simpl. rewrite Hstep,Hrest. auto.
Qed.
Theorem lr_prefix_product_run_fresh resources permits cache :
  exists final events after,
    lr_prefix_product_run resources permits observed_empty (lr_snapshot_empty cache) = Some (final,events,after) /\
    observed_wf final /\ lr_observed_support final after.
Proof. apply lr_prefix_product_run_admitted; [apply observed_empty_wf|apply lr_prefix_empty_support]. Qed.

Theorem lr_prefix_product_run_tail_pending resources permits prefix state final events after :
  observed_wf prefix -> observed_tail_pending prefix ->
  lr_prefix_product_run resources permits prefix state = Some (final,events,after) ->
  observed_tail_pending final.
Proof.
  revert prefix state final events after. induction permits as [|permit rest IH];
    intros prefix state final events after Hwf Htail Hrun; simpl in Hrun.
  - inversion Hrun; subst. assumption.
  - destruct (lr_prefix_product_step resources permit prefix state) as [[[next first] middle]|] eqn:Hstep;
      try discriminate.
    destruct (lr_prefix_product_run resources rest next middle) as [[[last later] finalState]|] eqn:Hrest;
      try discriminate.
    inversion Hrun; subst. eapply IH; [| |exact Hrest].
    + rewrite (lr_prefix_product_step_prefix _ _ _ _ _ _ _ Hstep).
      apply observed_step_wf; assumption.
    + eapply lr_prefix_product_step_tail_pending; [|exact Htail|exact Hstep].
      exact (proj1 (proj2 (proj2 Hwf))).
Qed.
Theorem lr_prefix_product_fresh_tail_pending resources permits cache final events after :
  lr_prefix_product_run resources permits observed_empty (lr_snapshot_empty cache) = Some (final,events,after) ->
  observed_tail_pending final.
Proof.
  eapply lr_prefix_product_run_tail_pending; [apply observed_empty_wf|apply observed_empty_tail_pending].
Qed.
Theorem lr_prefix_product_run_fresh_with_pending resources permits cache :
  exists final events after,
    lr_prefix_product_run resources permits observed_empty (lr_snapshot_empty cache) = Some (final,events,after) /\
    observed_wf final /\ lr_observed_support final after /\ observed_tail_pending final.
Proof.
  destruct (lr_prefix_product_run_fresh resources permits cache)
    as [final [events [after [Hrun [Hwf Hsupport]]]]].
  exists final,events,after. split; [exact Hrun|]. split; [exact Hwf|]. split; [exact Hsupport|].
  eapply lr_prefix_product_fresh_tail_pending; exact Hrun.
Qed.

Lemma lr_prefix_fetch_rounds_app (first second : list (@lr_fetch_event Address Cache)) :
  lr_fetch_round_count (first++second) = lr_fetch_round_count first+lr_fetch_round_count second.
Proof. induction first as [|event rest IH]; simpl; auto. destruct event; simpl; lia. Qed.
Theorem lr_prefix_run_accounting resources permits prefix state final events after :
  lr_prefix_product_run resources permits prefix state = Some (final,events,after) ->
  observed_round final = observed_round prefix + length permits /\
  lr_fetch_round_count events = length permits.
Proof.
  revert prefix state final events after. induction permits as [|permit rest IH];
    intros prefix state final events after Hrun; simpl in Hrun.
  - inversion Hrun; subst. simpl. auto.
  - destruct (lr_prefix_product_step resources permit prefix state) as [[[next first] middle]|] eqn:Hstep;
      try discriminate.
    destruct (lr_prefix_product_run resources rest next middle) as [[[last later] finalState]|] eqn:Hrest;
      try discriminate.
    inversion Hrun; subst.
    destruct (lr_prefix_step_accounting _ _ _ _ _ _ _ Hstep) as [Hround [Hcount Hcache]].
    destruct (IH _ _ _ _ _ Hrest) as [Hr Hc].
    rewrite lr_prefix_fetch_rounds_app. simpl. lia.
Qed.

End Product.

Print Assumptions lr_prefix_product_run_fresh.
Print Assumptions lr_prefix_product_step_tail_pending.
Print Assumptions lr_prefix_product_run_tail_pending.
Print Assumptions lr_prefix_product_run_fresh_with_pending.
