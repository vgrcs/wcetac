(* SPDX-License-Identifier: BSD-3-Clause
   Causal scheduling observations. A finite history records only events that
   have happened: an issued occurrence need not have a decode or retirement
   timestamp. Control may discard such an occurrence without supplying any
   hypothetical ordinary continuation.

   The executable round below is a semantic scheduler, not the extracted
   consumer's array implementation. Lists make its proof interface explicit;
   no constant-time indexing or consumer complexity claim is made here. Its
   resource function is an immutable semantic input. The supported ISA and
   three-slot task representation must establish that input and realize the
   guards. No producer, certificate, or precomputed completion time is read. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Sorted.
From WcetProof Require Import PipelineSchedule.
Import ListNotations.
Open Scope nat_scope.

Record observed_issue := ObservedIssue {
  observed_issue_round : nat;
  observed_issue_extra : bool
}.
Record observed_prefix := ObservedPrefix {
  observed_round : nat;
  observed_issues : list observed_issue;
  observed_decodes : list nat;
  observed_retires : list nat
}.
Definition observed_empty := ObservedPrefix 0 [] [] [].
Definition observed_issued h := length (observed_issues h).
Definition observed_decoded h := length (observed_decodes h).
Definition observed_retired h := length (observed_retires h).
Definition observed_live h := observed_issued h - observed_retired h.
Definition observed_ready issue :=
  observed_issue_round issue + 1 + if observed_issue_extra issue then 1 else 0.
Definition observed_conflict (resources : nat -> list nat) j i :=
  existsb (fun resource => existsb (Nat.eqb resource) (resources i)) (resources j).
Definition observed_reservations_free resources h :=
  forallb (fun j => negb (observed_conflict resources j (observed_decoded h)))
    (seq (observed_retired h) (observed_decoded h - observed_retired h)).
Definition observed_decode_enabled resources h :=
  match nth_error (observed_issues h) (observed_decoded h) with
  | None => false
  | Some issue => (observed_ready issue <=? observed_round h) &&
      observed_reservations_free resources h
  end.
Definition observed_retire_enabled h :=
  match nth_error (observed_decodes h) (observed_retired h) with
  | None => false
  | Some d => d + 2 =? observed_round h
  end.
Definition observed_issue_enabled h := observed_issued h <? observed_retired h + 3.

(* None is source exhaustion or an explicit control issue gate. Some extra
   supplies the current fetch's cache classification, never a future label.
   All three decisions read the incoming state, before simultaneous updates. *)
Definition observed_step resources (fetch : option bool) h :=
  let issues := match fetch with
    | Some extra => if observed_issue_enabled h then
        observed_issues h ++ [ObservedIssue (observed_round h) extra]
      else observed_issues h
    | None => observed_issues h end in
  let decodes := if observed_decode_enabled resources h then
      observed_decodes h ++ [observed_round h] else observed_decodes h in
  let retires := if observed_retire_enabled h then
      observed_retires h ++ [observed_round h] else observed_retires h in
  ObservedPrefix (S (observed_round h)) issues decodes retires.

Inductive observed_run (resources : nat -> list nat) :
    observed_prefix -> list (option bool) -> observed_prefix -> Prop :=
| observed_run_nil h : observed_run resources h [] h
| observed_run_cons h fetch rest final :
    observed_run resources (observed_step resources fetch h) rest final ->
    observed_run resources h (fetch :: rest) final.
Fixpoint observed_execute resources inputs initial :=
  match inputs with
  | [] => initial
  | fetch :: rest => observed_execute resources rest (observed_step resources fetch initial)
  end.
Theorem observed_execute_run resources inputs initial :
  observed_run resources initial inputs (observed_execute resources inputs initial).
Proof. revert initial. induction inputs; intros initial; simpl; constructor; auto. Qed.
Theorem observed_run_result resources initial inputs final :
  observed_run resources initial inputs final -> final = observed_execute resources inputs initial.
Proof. intros H; induction H; simpl; auto. Qed.

Definition observed_count_wf h :=
  observed_retired h <= observed_decoded h /\
  observed_decoded h <= observed_issued h /\ observed_issued h <= observed_retired h + 3.
Definition observed_past h :=
  Forall (fun issue => observed_issue_round issue < observed_round h) (observed_issues h) /\
  Forall (fun d => d < observed_round h) (observed_decodes h) /\
  Forall (fun w => w < observed_round h) (observed_retires h).
Definition observed_ordered h :=
  StronglySorted (fun a b => observed_issue_round a < observed_issue_round b) (observed_issues h) /\
  StronglySorted Nat.lt (observed_decodes h) /\ StronglySorted Nat.lt (observed_retires h).
Definition observed_phases h :=
  (forall i d, nth_error (observed_decodes h) i = Some d ->
    exists issue, nth_error (observed_issues h) i = Some issue /\ observed_ready issue <= d) /\
  (forall i w, nth_error (observed_retires h) i = Some w ->
    exists d, nth_error (observed_decodes h) i = Some d /\ w = d + 2).
Definition observed_wf h :=
  observed_count_wf h /\ observed_past h /\ observed_ordered h /\ observed_phases h.

Lemma observed_nth_bound {A : Type} (xs : list A) i x :
  nth_error xs i = Some x -> i < length xs.
Proof. intros H. apply nth_error_Some. rewrite H. discriminate. Qed.
Lemma observed_nth_append {A : Type} (xs : list A) i x y :
  nth_error xs i = Some x -> nth_error (xs ++ [y]) i = Some x.
Proof. intros H. rewrite nth_error_app1; [exact H|eapply observed_nth_bound; exact H]. Qed.
Lemma observed_nth_new {A : Type} (xs : list A) x :
  nth_error (xs ++ [x]) (length xs) = Some x.
Proof. rewrite nth_error_app2 by lia. rewrite Nat.sub_diag. reflexivity. Qed.
Lemma observed_nth_append_cases {A : Type} (xs : list A) x i y :
  nth_error (xs ++ [x]) i = Some y ->
  nth_error xs i = Some y \/ (i = length xs /\ y = x).
Proof.
  intros H. destruct (lt_dec i (length xs)).
  - left. rewrite nth_error_app1 in H by assumption. exact H.
  - right. rewrite nth_error_app2 in H by lia.
    destruct (i - length xs) eqn:Hi; simpl in H; [inversion H; subst; split; [lia|reflexivity]|].
    rewrite nth_error_nil in H. discriminate.
Qed.
Lemma observed_decode_has_issue resources h :
  observed_decode_enabled resources h = true -> observed_decoded h < observed_issued h.
Proof.
  unfold observed_decode_enabled, observed_issued.
  destruct (nth_error (observed_issues h) (observed_decoded h)) eqn:H; [|discriminate].
  intros _. eapply observed_nth_bound; eauto.
Qed.
Lemma observed_retire_has_decode h :
  observed_retire_enabled h = true -> observed_retired h < observed_decoded h.
Proof.
  unfold observed_retire_enabled, observed_decoded.
  destruct (nth_error (observed_decodes h) (observed_retired h)) eqn:H; [|discriminate].
  intros _. eapply observed_nth_bound; eauto.
Qed.

Theorem observed_step_count_wf resources fetch h :
  observed_count_wf h -> observed_count_wf (observed_step resources fetch h).
Proof.
  intros [Hrd [Hdi Hir]].
  pose proof (observed_decode_has_issue resources h) as Hd.
  pose proof (observed_retire_has_decode h) as Hr.
  unfold observed_count_wf, observed_step, observed_issued, observed_decoded, observed_retired in *.
  destruct fetch as [extra|]; destruct (observed_issue_enabled h) eqn:Hi;
    destruct (observed_decode_enabled resources h) eqn:Hdec;
    destruct (observed_retire_enabled h) eqn:Hret; simpl in *;
    try (unfold observed_issue_enabled, observed_issued, observed_retired in Hi;
      apply Nat.ltb_lt in Hi); rewrite ?length_app in *; simpl in *; intuition lia.
Qed.

Lemma observed_sorted_append {A : Type} (R : A -> A -> Prop) xs x :
  StronglySorted R xs -> Forall (fun y => R y x) xs -> StronglySorted R (xs ++ [x]).
Proof.
  intros H. induction H; intros Hx; simpl.
  - constructor; constructor.
  - inversion Hx; subst. constructor; [auto|]. apply Forall_app. split; auto.
Qed.
Lemma observed_forall_lt_next xs r :
  Forall (fun x : nat => x < r) xs -> Forall (fun x => x < S r) xs.
Proof. apply Forall_impl. intros; lia. Qed.
Lemma observed_issue_past_next xs r :
  Forall (fun x => observed_issue_round x < r) xs ->
  Forall (fun x => observed_issue_round x < S r) xs.
Proof. apply Forall_impl. intros; lia. Qed.
Lemma observed_past_append xs r :
  Forall (fun x : nat => x < r) xs -> Forall (fun x => x < S r) (xs ++ [r]).
Proof. intros H. apply Forall_app; split; [now apply observed_forall_lt_next|].
  constructor; [lia|constructor]. Qed.
Lemma observed_issue_past_append xs r extra :
  Forall (fun x => observed_issue_round x < r) xs ->
  Forall (fun x => observed_issue_round x < S r) (xs ++ [ObservedIssue r extra]).
Proof. intros H. apply Forall_app; split; [now apply observed_issue_past_next|].
  constructor; simpl; [lia|constructor]. Qed.

Theorem observed_step_past resources fetch h :
  observed_past h -> observed_past (observed_step resources fetch h).
Proof.
  intros [Hi [Hd Hr]]. unfold observed_past, observed_step; simpl.
  destruct fetch; destruct (observed_issue_enabled h);
    destruct (observed_decode_enabled resources h); destruct (observed_retire_enabled h);
    simpl; repeat split; auto using observed_issue_past_next, observed_forall_lt_next,
      observed_past_append, observed_issue_past_append.
Qed.
Theorem observed_step_ordered resources fetch h :
  observed_past h -> observed_ordered h -> observed_ordered (observed_step resources fetch h).
Proof.
  intros [Hpi [Hpd Hpr]] [Hi [Hd Hr]]. unfold observed_ordered, observed_step; simpl.
  destruct fetch; destruct (observed_issue_enabled h);
    destruct (observed_decode_enabled resources h); destruct (observed_retire_enabled h);
    simpl; repeat split; auto; apply observed_sorted_append; auto.
Qed.

Theorem observed_step_old_issue resources fetch h i issue :
  nth_error (observed_issues h) i = Some issue ->
  nth_error (observed_issues (observed_step resources fetch h)) i = Some issue.
Proof.
  intros H. unfold observed_step; simpl. destruct fetch;
    destruct (observed_issue_enabled h); auto using observed_nth_append.
Qed.
Theorem observed_step_old_decode resources fetch h i d :
  nth_error (observed_decodes h) i = Some d ->
  nth_error (observed_decodes (observed_step resources fetch h)) i = Some d.
Proof.
  intros H. unfold observed_step; simpl.
  destruct (observed_decode_enabled resources h); auto using observed_nth_append.
Qed.

Theorem observed_step_phases resources fetch h :
  observed_phases h -> observed_phases (observed_step resources fetch h).
Proof.
  intros [Hd Hr]. split.
  - intros i d Hget. change
      (nth_error (if observed_decode_enabled resources h then
        observed_decodes h ++ [observed_round h] else observed_decodes h) i = Some d) in Hget.
    destruct (observed_decode_enabled resources h) eqn:Henabled.
    + apply observed_nth_append_cases in Hget as [Hget|[-> ->]].
      * destruct (Hd _ _ Hget) as [issue [Hissue Hready]]. exists issue; split; auto.
        eapply observed_step_old_issue; eauto.
      * unfold observed_decode_enabled in Henabled.
        destruct (nth_error (observed_issues h) (observed_decoded h)) as [issue|] eqn:Hissue;
          [|discriminate]. apply andb_true_iff in Henabled as [Hready _].
        apply Nat.leb_le in Hready. exists issue; split; auto.
        eapply observed_step_old_issue; eauto.
    + destruct (Hd _ _ Hget) as [issue [Hissue Hready]]. exists issue; split; auto.
      eapply observed_step_old_issue; eauto.
  - intros i w Hget. change
      (nth_error (if observed_retire_enabled h then
        observed_retires h ++ [observed_round h] else observed_retires h) i = Some w) in Hget.
    destruct (observed_retire_enabled h) eqn:Henabled.
    + apply observed_nth_append_cases in Hget as [Hget|[-> ->]].
      * destruct (Hr _ _ Hget) as [d [Hdecode Htime]]. exists d; split; auto.
        eapply observed_step_old_decode; eauto.
      * unfold observed_retire_enabled in Henabled.
        destruct (nth_error (observed_decodes h) (observed_retired h)) as [d|] eqn:Hdecode;
          [|discriminate]. apply Nat.eqb_eq in Henabled. exists d; split; auto.
        eapply observed_step_old_decode; eauto.
    + destruct (Hr _ _ Hget) as [d [Hdecode Htime]]. exists d; split; auto.
      eapply observed_step_old_decode; eauto.
Qed.

Theorem observed_empty_wf : observed_wf observed_empty.
Proof.
  split; [unfold observed_count_wf, observed_issued, observed_decoded, observed_retired;
    simpl; lia|]. split; [unfold observed_past; simpl; repeat split; constructor|].
  split; [unfold observed_ordered; simpl; repeat split; constructor|].
  unfold observed_phases; simpl. split; intros i d H; rewrite nth_error_nil in H; discriminate.
Qed.
Theorem observed_step_wf resources fetch h :
  observed_wf h -> observed_wf (observed_step resources fetch h).
Proof.
  intros [Hcounts [Hpast [Horder Hphases]]]. repeat split.
  - exact (proj1 (observed_step_count_wf resources fetch h Hcounts)).
  - exact (proj1 (proj2 (observed_step_count_wf resources fetch h Hcounts))).
  - exact (proj2 (proj2 (observed_step_count_wf resources fetch h Hcounts))).
  - exact (proj1 (observed_step_past resources fetch h Hpast)).
  - exact (proj1 (proj2 (observed_step_past resources fetch h Hpast))).
  - exact (proj2 (proj2 (observed_step_past resources fetch h Hpast))).
  - exact (proj1 (observed_step_ordered resources fetch h Hpast Horder)).
  - exact (proj1 (proj2 (observed_step_ordered resources fetch h Hpast Horder))).
  - exact (proj2 (proj2 (observed_step_ordered resources fetch h Hpast Horder))).
  - exact (proj1 (observed_step_phases resources fetch h Hphases)).
  - exact (proj2 (observed_step_phases resources fetch h Hphases)).
Qed.
Theorem observed_run_wf resources initial inputs final :
  observed_wf initial -> observed_run resources initial inputs final -> observed_wf final.
Proof. intros Hwf Hrun. induction Hrun; auto using observed_step_wf. Qed.
Theorem observed_run_rounds resources initial inputs final :
  observed_run resources initial inputs final ->
  observed_round final = observed_round initial + length inputs.
Proof.
  intros H; induction H; simpl; [lia|]. rewrite IHobserved_run. unfold observed_step; simpl. lia.
Qed.
Theorem observed_live_capacity h : observed_count_wf h -> observed_live h <= 3.
Proof. unfold observed_count_wf, observed_live; intros; lia. Qed.
Theorem observed_control_gate resources h :
  observed_issues (observed_step resources None h) = observed_issues h.
Proof. reflexivity. Qed.

(* Snapshot ownership refers only to actual past issue and retirement. The
   finite support has at most three entries even if some never retire. *)
Definition observed_owns h i := observed_retired h <= i /\ i < observed_issued h.
Definition observed_live_ids h := seq (observed_retired h) (observed_live h).
Theorem observed_live_ids_spec h i :
  observed_count_wf h -> (In i (observed_live_ids h) <-> observed_owns h i).
Proof. unfold observed_count_wf, observed_live_ids, observed_live, observed_owns.
  rewrite in_seq. intros; lia. Qed.
Theorem observed_live_ids_capacity h :
  observed_count_wf h -> length (observed_live_ids h) <= 3.
Proof. intros H. unfold observed_live_ids. rewrite length_seq. apply observed_live_capacity, H. Qed.
Theorem observed_retirement_has_prior_issue h i w :
  observed_phases h -> nth_error (observed_retires h) i = Some w ->
  exists issue d, nth_error (observed_issues h) i = Some issue /\
    nth_error (observed_decodes h) i = Some d /\
    observed_issue_round issue < d /\ w = d + 2.
Proof.
  intros [Hd Hr] Hget. destruct (Hr _ _ Hget) as [d [Hdecode Hw]].
  destruct (Hd _ _ Hdecode) as [issue [Hissue Hready]]. exists issue,d; repeat split; auto.
  unfold observed_ready in Hready. destruct (observed_issue_extra issue); lia.
Qed.

(* An unretired decode cannot be overdue. Unlike a completed ordinary
   extension, this is a statement about the current pending tail only. *)
Definition observed_tail_pending h := forall i d,
  observed_retired h <= i -> nth_error (observed_decodes h) i = Some d ->
  observed_round h <= d + 2.
Lemma observed_sorted_nth_strict xs i j x y :
  StronglySorted Nat.lt xs -> i < j ->
  nth_error xs i = Some x -> nth_error xs j = Some y -> x < y.
Proof.
  intros Hsort. revert i j x y. induction Hsort as [|head rest Hsort IH Hall];
    intros i j x y Hij Hx Hy.
  - rewrite nth_error_nil in Hx. discriminate.
  - destruct i as [|i], j as [|j]; simpl in *; try lia.
    + inversion Hx; subst. apply (proj1 (Forall_forall _ _) Hall).
      eapply nth_error_In; eauto.
    + apply (IH i j x y); [lia|exact Hx|exact Hy].
Qed.
Lemma observed_issues_nth_strict xs i j older younger :
  StronglySorted (fun a b => observed_issue_round a < observed_issue_round b) xs -> i < j ->
  nth_error xs i = Some older -> nth_error xs j = Some younger ->
  observed_issue_round older < observed_issue_round younger.
Proof.
  intros Hsort. revert i j older younger. induction Hsort as [|head rest Hsort IH Hall];
    intros i j older younger Hij Hi Hj.
  - rewrite nth_error_nil in Hi. discriminate.
  - destruct i as [|i], j as [|j]; simpl in *; try lia.
    + inversion Hi; subst. apply (proj1 (Forall_forall _ _) Hall).
      eapply nth_error_In; eauto.
    + apply (IH i j older younger); [lia|exact Hi|exact Hj].
Qed.
Theorem observed_fetch_ready_order h i j older younger :
  observed_ordered h -> i < j ->
  nth_error (observed_issues h) i = Some older ->
  nth_error (observed_issues h) j = Some younger ->
  observed_ready older <= observed_ready younger.
Proof.
  intros [Horder _] Hij Hi Hj.
  pose proof (observed_issues_nth_strict _ i j older younger Horder Hij Hi Hj).
  unfold observed_ready. destruct (observed_issue_extra older), (observed_issue_extra younger); lia.
Qed.
Theorem observed_younger_ready_oldest_ready h i older younger :
  observed_ordered h -> observed_decoded h < i ->
  nth_error (observed_issues h) (observed_decoded h) = Some older ->
  nth_error (observed_issues h) i = Some younger ->
  observed_ready younger <= observed_round h -> observed_ready older <= observed_round h.
Proof.
  intros Horder Hi Hold Hyoung Hready.
  pose proof (observed_fetch_ready_order h (observed_decoded h) i older younger
    Horder Hi Hold Hyoung). lia.
Qed.
Lemma observed_nth_exists {A : Type} (xs : list A) i :
  i < length xs -> exists x, nth_error xs i = Some x.
Proof.
  intros Hbound. destruct (nth_error xs i) eqn:H; [eauto|].
  apply nth_error_None in H. lia.
Qed.
Lemma observed_old_tail_next h i d :
  observed_ordered h -> observed_tail_pending h ->
  observed_retired h + (if observed_retire_enabled h then 1 else 0) <= i ->
  nth_error (observed_decodes h) i = Some d -> S (observed_round h) <= d + 2.
Proof.
  intros [_ [Hsorted _]] Hpending Hlower Hd.
  assert (Hri : observed_retired h <= i) by
    (destruct (observed_retire_enabled h); lia).
  pose proof (Hpending i d Hri Hd) as Htime.
  destruct (Nat.eq_dec (observed_retired h) i) as [Heq|Hneq].
  - subst i. assert (Hnone : observed_retire_enabled h = false).
    { destruct (observed_retire_enabled h); [lia|reflexivity]. }
    unfold observed_retire_enabled in Hnone. rewrite Hd in Hnone.
    apply Nat.eqb_neq in Hnone. lia.
  - assert (Hbound : observed_retired h < length (observed_decodes h)).
    { pose proof (observed_nth_bound _ _ _ Hd); lia. }
    destruct (observed_nth_exists _ _ Hbound) as [first Hfirst].
    pose proof (Hpending _ _ (Nat.le_refl _) Hfirst).
    pose proof (observed_sorted_nth_strict (observed_decodes h) (observed_retired h) i
      first d Hsorted ltac:(lia) Hfirst Hd).
    lia.
Qed.
Theorem observed_step_tail_pending resources fetch h :
  observed_ordered h -> observed_tail_pending h ->
  observed_tail_pending (observed_step resources fetch h).
Proof.
  intros Horder Htail i d Hlower Hd.
  change ((length (if observed_retire_enabled h then observed_retires h ++ [observed_round h]
    else observed_retires h)) <= i) in Hlower.
  assert (Hlower' : observed_retired h + (if observed_retire_enabled h then 1 else 0) <= i).
  { unfold observed_retired. destruct (observed_retire_enabled h); rewrite ?length_app in Hlower;
    simpl in Hlower; lia. }
  change (nth_error (if observed_decode_enabled resources h then
    observed_decodes h ++ [observed_round h] else observed_decodes h) i = Some d) in Hd.
  change (S (observed_round h) <= d+2).
  destruct (observed_decode_enabled resources h).
  - apply observed_nth_append_cases in Hd as [Hd|[_ ->]];
      [eapply observed_old_tail_next; eauto|lia].
  - eapply observed_old_tail_next; eauto.
Qed.
Theorem observed_run_tail_pending resources initial inputs final :
  observed_wf initial -> observed_tail_pending initial ->
  observed_run resources initial inputs final -> observed_tail_pending final.
Proof.
  intros Hwf Htail Hrun. induction Hrun; [assumption|].
  apply IHHrun; [now apply observed_step_wf|].
  apply observed_step_tail_pending; [exact (proj1 (proj2 (proj2 Hwf)))|assumption].
Qed.
Theorem observed_empty_tail_pending : observed_tail_pending observed_empty.
Proof. intros i d _ H. simpl in H. rewrite nth_error_nil in H. discriminate. Qed.

Theorem observed_pending_decoded_finishes_soon h i d :
  observed_past h -> observed_tail_pending h -> observed_retired h <= i ->
  nth_error (observed_decodes h) i = Some d ->
  d+2 = observed_round h \/ d+2 = S (observed_round h).
Proof.
  intros [_ [Hpast _]] Htail Hlower Hd.
  pose proof (Htail _ _ Hlower Hd).
  assert (d < observed_round h).
  { apply (proj1 (Forall_forall _ _) Hpast). eapply nth_error_In; eauto. }
  lia.
Qed.

(* Later stages consult resource identities only up to the oldest undecoded
   occurrence. Changes to resources or classification of future occurrences
   cannot affect this round. *)
Lemma observed_forallb_ext_in {A : Type} (f g : A -> bool) xs :
  (forall x, In x xs -> f x = g x) -> forallb f xs = forallb g xs.
Proof.
  induction xs as [|x xs IH]; intros H; simpl; [reflexivity|].
  rewrite H by (simpl; auto). rewrite IH by (intros; apply H; simpl; auto). reflexivity.
Qed.
Theorem observed_resource_guard_locality first second h :
  (forall i, i <= observed_decoded h -> first i = second i) ->
  observed_decode_enabled first h = observed_decode_enabled second h.
Proof.
  intros H. unfold observed_decode_enabled, observed_reservations_free.
  destruct (nth_error (observed_issues h) (observed_decoded h)); auto.
  f_equal. apply observed_forallb_ext_in. intros j Hj. apply in_seq in Hj.
  unfold observed_conflict. rewrite !H by lia. reflexivity.
Qed.
Theorem observed_step_resource_locality first second fetch h :
  (forall i, i <= observed_decoded h -> first i = second i) ->
  observed_step first fetch h = observed_step second fetch h.
Proof. intros H. unfold observed_step. now rewrite (observed_resource_guard_locality first second h H). Qed.

Theorem observed_decode_guard_spec resources h :
  observed_decode_enabled resources h = true <->
  exists issue, nth_error (observed_issues h) (observed_decoded h) = Some issue /\
    observed_ready issue <= observed_round h /\
    forall j, observed_retired h <= j -> j < observed_decoded h ->
      observed_conflict resources j (observed_decoded h) = false.
Proof.
  unfold observed_decode_enabled. destruct
    (nth_error (observed_issues h) (observed_decoded h)) as [issue|] eqn:Hget.
  - rewrite andb_true_iff, Nat.leb_le. unfold observed_reservations_free.
    rewrite forallb_forall. split.
    + intros [Hready Hfree]. exists issue. repeat split; auto.
      intros j Hj Hbound. apply negb_true_iff, Hfree. apply in_seq. lia.
    + intros [other [Heq [Hready Hfree]]]. inversion Heq; subst.
      split; auto. intros j Hj. apply in_seq in Hj. apply negb_true_iff, Hfree; lia.
  - split; [discriminate|intros [issue [H _]]; discriminate].
Qed.
Theorem observed_retire_guard_spec h :
  observed_retire_enabled h = true <->
  exists d, nth_error (observed_decodes h) (observed_retired h) = Some d /\
    observed_round h = d + 2.
Proof.
  unfold observed_retire_enabled. destruct
    (nth_error (observed_decodes h) (observed_retired h)) as [d|] eqn:Hget.
  - rewrite Nat.eqb_eq. split; [intros H; exists d; auto|].
    intros [other [Hother Htime]]. inversion Hother; lia.
  - split; [discriminate|intros [d [H _]]; discriminate].
Qed.

(* Observation adapter for an existing complete schedule. Cut at the
   observation horizon, not at a future retirement: absent events are None.
   This adapter is useful for reusing complete-trace lemmas; the executable
   prefix machine above and its invariants do not require such a schedule. *)
Definition observed_cut (timestamp : nat -> nat) horizon i :=
  if timestamp i <? horizon then Some (timestamp i) else None.
Record observed_partial_timing := ObservedPartialTiming {
  observed_partial_issue : nat -> option nat;
  observed_partial_decode : nat -> option nat;
  observed_partial_retire : nat -> option nat
}.
Definition observed_prefix_partial h := ObservedPartialTiming
  (fun i => option_map observed_issue_round (nth_error (observed_issues h) i))
  (nth_error (observed_decodes h)) (nth_error (observed_retires h)).
Theorem observed_live_has_no_retirement h i :
  observed_owns h i -> observed_partial_retire (observed_prefix_partial h) i = None.
Proof.
  intros [Hlower _]. simpl. apply nth_error_None. exact Hlower.
Qed.
Theorem observed_partial_prefix_completed h i w :
  observed_phases h -> observed_partial_retire (observed_prefix_partial h) i = Some w ->
  exists d r, observed_partial_decode (observed_prefix_partial h) i = Some d /\
    observed_partial_issue (observed_prefix_partial h) i = Some r /\ r < d /\ w = d + 2.
Proof.
  intros Hphases Hretire. destruct (observed_retirement_has_prior_issue h i w Hphases Hretire)
    as [issue [d [Hi [Hd [Hbefore Hw]]]]].
  exists d, (observed_issue_round issue). simpl. rewrite Hi. auto.
Qed.
Definition observed_cut_schedule t horizon := ObservedPartialTiming
  (observed_cut (pipeline_issue t) horizon)
  (observed_cut (pipeline_decode t) horizon)
  (observed_cut (pipeline_retire t) horizon).
Definition observed_present {A : Type} (entry : option A) :=
  match entry with Some _ => true | None => false end.
Fixpoint observed_partial_occupied history issued :=
  match issued with
  | 0 => 0
  | S i => (if observed_present (observed_partial_retire history i) then 0 else 1) +
      observed_partial_occupied history i
  end.
Definition observed_partial_issue_guard history i :=
  (match i with 0 => true | S previous =>
    observed_present (observed_partial_issue history previous) end) &&
  (observed_partial_occupied history i <? 3).
Definition observed_partial_ready p history i r :=
  match observed_partial_issue history i with
  | Some issued => issued + 1 + pipeline_extra p i <=? r
  | None => false end.
Definition observed_partial_decode_guard p history i r :=
  observed_partial_ready p history i r &&
  forallb (fun j => if observed_partial_ready p history j r
    then observed_present (observed_partial_decode history j) else true) (seq 0 i) &&
  forallb (fun j => negb (pipeline_conflict p j i &&
    observed_present (observed_partial_decode history j) &&
    negb (observed_present (observed_partial_retire history j)))) (seq 0 i).

Lemma observed_cut_present timestamp r i :
  observed_present (observed_cut timestamp r i) = (timestamp i <? r).
Proof. unfold observed_cut. destruct (timestamp i <? r); reflexivity. Qed.
Lemma observed_partial_ready_cut p t i r :
  observed_partial_ready p (observed_cut_schedule t r) i r =
  (pipeline_fetch_ready p t i <=? r).
Proof.
  unfold observed_partial_ready, observed_cut_schedule, observed_cut; simpl.
  destruct (pipeline_issue t i <? r) eqn:Hissue; [reflexivity|].
  apply Nat.ltb_ge in Hissue. symmetry. apply Nat.leb_gt.
  unfold pipeline_fetch_ready. lia.
Qed.
Lemma observed_not_before r w : negb (w <? r) = (r <=? w).
Proof. destruct (w <? r) eqn:H; [apply Nat.ltb_lt in H|apply Nat.ltb_ge in H];
  simpl; symmetry; [apply Nat.leb_gt|apply Nat.leb_le]; lia. Qed.

Lemma observed_partial_occupied_cut t r i :
  observed_partial_occupied (observed_cut_schedule t r) i =
  pipeline_occupied r (pipeline_previous_retirements t i).
Proof.
  induction i; [reflexivity|].
  change ((if observed_present (observed_cut (pipeline_retire t) r i) then 0 else 1) +
    observed_partial_occupied (observed_cut_schedule t r) i =
    length (filter (fun w => r <=? w) (pipeline_retire t i :: pipeline_previous_retirements t i))).
  rewrite observed_cut_present, IHi. simpl. rewrite <- observed_not_before.
  destruct (pipeline_retire t i <? r); reflexivity.
Qed.
Theorem observed_partial_issue_is_schedule_guard t i r :
  observed_partial_issue_guard (observed_cut_schedule t r) i = pipeline_issue_enabled t i r.
Proof.
  unfold observed_partial_issue_guard, pipeline_issue_enabled, pipeline_port_ready.
  rewrite observed_partial_occupied_cut. destruct i; [reflexivity|].
  change (observed_present (observed_cut (pipeline_issue t) r i) &&
    (pipeline_occupied r (pipeline_previous_retirements t (S i)) <? 3) =
    (pipeline_issue t i <? r) && (pipeline_occupied r (pipeline_previous_retirements t (S i)) <? 3)).
  now rewrite observed_cut_present.
Qed.

(* The complete scheduler guard can be evaluated using only observations
   strictly before this round. In particular an absent retirement contributes
   "still reserved", not a fabricated future completion timestamp. This
   equality does not require a completed ordinary extension. *)
Theorem observed_partial_guard_is_schedule_guard p t i r :
  observed_partial_decode_guard p (observed_cut_schedule t r) i r =
  pipeline_decode_enabled p t i r.
Proof.
  unfold observed_partial_decode_guard, pipeline_decode_enabled,
    pipeline_older_decode_clear, pipeline_reservations_free.
  rewrite observed_partial_ready_cut.
  assert (Holder :
    forallb (fun j => if observed_partial_ready p (observed_cut_schedule t r) j r
      then observed_present (observed_partial_decode (observed_cut_schedule t r) j) else true)
      (seq 0 i) =
    forallb (fun j => if pipeline_fetch_ready p t j <=? r
      then pipeline_decode t j <? r else true) (seq 0 i)).
  { apply observed_forallb_ext_in. intros j _. rewrite observed_partial_ready_cut.
    change ((if pipeline_fetch_ready p t j <=? r then
      observed_present (observed_cut (pipeline_decode t) r j) else true) =
      (if pipeline_fetch_ready p t j <=? r then pipeline_decode t j <? r else true)).
    rewrite observed_cut_present. reflexivity. }
  rewrite Holder. f_equal. apply observed_forallb_ext_in. intros j _.
  change (negb (pipeline_conflict p j i &&
    observed_present (observed_cut (pipeline_decode t) r j) &&
    negb (observed_present (observed_cut (pipeline_retire t) r j))) =
    negb (pipeline_conflict p j i && (pipeline_decode t j <? r) && (r <=? pipeline_retire t j))).
  rewrite !observed_cut_present, observed_not_before. reflexivity.
Qed.
Theorem observed_partial_guard_locality p first second i r :
  (forall j, j <= i -> observed_partial_issue first j = observed_partial_issue second j /\
    observed_partial_decode first j = observed_partial_decode second j /\
    observed_partial_retire first j = observed_partial_retire second j) ->
  observed_partial_decode_guard p first i r = observed_partial_decode_guard p second i r.
Proof.
  intros H. assert (Hready : forall j, j <= i ->
    observed_partial_ready p first j r = observed_partial_ready p second j r).
  { intros j Hj. unfold observed_partial_ready. rewrite (proj1 (H j Hj)). reflexivity. }
  unfold observed_partial_decode_guard. rewrite Hready by lia.
  assert (Holder : forallb (fun j => if observed_partial_ready p first j r then
    observed_present (observed_partial_decode first j) else true) (seq 0 i) =
    forallb (fun j => if observed_partial_ready p second j r then
      observed_present (observed_partial_decode second j) else true) (seq 0 i)).
  { apply observed_forallb_ext_in. intros j Hj. apply in_seq in Hj.
    rewrite Hready by lia. rewrite (proj1 (proj2 (H j ltac:(lia)))). reflexivity. }
  rewrite Holder. f_equal. apply observed_forallb_ext_in. intros j Hj. apply in_seq in Hj.
  destruct (H j ltac:(lia)) as [_ [Hd Hw]]. now rewrite Hd,Hw.
Qed.
Lemma observed_cut_some timestamp horizon i r :
  observed_cut timestamp horizon i = Some r <-> timestamp i = r /\ r < horizon.
Proof.
  unfold observed_cut. destruct (timestamp i <? horizon) eqn:H.
  - apply Nat.ltb_lt in H. split; [intros Heq; inversion Heq; auto|intros [-> _]; reflexivity].
  - apply Nat.ltb_ge in H. split; [discriminate|intros [Heq Hlt]; lia].
Qed.
Lemma observed_cut_none timestamp horizon i :
  observed_cut timestamp horizon i = None <-> horizon <= timestamp i.
Proof. unfold observed_cut. destruct (timestamp i <? horizon) eqn:H;
  [apply Nat.ltb_lt in H|apply Nat.ltb_ge in H]; split; intros; try discriminate; auto; lia. Qed.
Theorem observed_cut_completed_phase p t count horizon i w :
  pipeline_round_trace p t count -> i < count ->
  observed_partial_retire (observed_cut_schedule t horizon) i = Some w ->
  exists d r,
    observed_partial_decode (observed_cut_schedule t horizon) i = Some d /\
    observed_partial_issue (observed_cut_schedule t horizon) i = Some r /\
    r < d /\ w = d + 2.
Proof.
  intros Htrace Hi Hget. simpl in *. apply observed_cut_some in Hget as [Hw Hpast].
  pose proof (pipeline_retire_recurrence p t count Htrace i Hi) as Htail.
  pose proof (pipeline_decode_after_fetch p t count Htrace i Hi) as Hready.
  unfold pipeline_fetch_ready in Hready.
  exists (pipeline_decode t i), (pipeline_issue t i). repeat split; try lia;
    apply observed_cut_some; split; auto; lia.
Qed.
Theorem observed_cut_issue_order p t count horizon i j ri rj :
  pipeline_round_trace p t count -> i < j -> j < count ->
  observed_partial_issue (observed_cut_schedule t horizon) i = Some ri ->
  observed_partial_issue (observed_cut_schedule t horizon) j = Some rj -> ri < rj.
Proof.
  intros Htrace Hij Hj Hi Hget. apply observed_cut_some in Hi as [<- _].
  apply observed_cut_some in Hget as [<- _]. eapply pipeline_issue_strict; eauto.
Qed.
Theorem observed_cut_no_future timestamp horizon i :
  horizon <= timestamp i -> observed_cut timestamp horizon i = None.
Proof. apply (proj2 (observed_cut_none timestamp horizon i)). Qed.
Theorem observed_cut_agrees_before first second horizon :
  (forall i, first i < horizon \/ second i < horizon -> first i = second i) ->
  forall i, observed_cut first horizon i = observed_cut second horizon i.
Proof.
  intros H i. destruct (lt_dec (first i) horizon) as [Hfirst|Hfirst].
  - unfold observed_cut. rewrite (H i) by auto. reflexivity.
  - destruct (lt_dec (second i) horizon) as [Hsecond|Hsecond].
    + unfold observed_cut. rewrite (H i) by auto. reflexivity.
    + rewrite !observed_cut_no_future by lia. reflexivity.
Qed.

Print Assumptions observed_step_wf.
Print Assumptions observed_run_wf.
Print Assumptions observed_live_ids_capacity.
Print Assumptions observed_retirement_has_prior_issue.
Print Assumptions observed_step_resource_locality.
Print Assumptions observed_run_tail_pending.
Print Assumptions observed_pending_decoded_finishes_soon.
Print Assumptions observed_younger_ready_oldest_ready.
Print Assumptions observed_partial_guard_is_schedule_guard.
Print Assumptions observed_partial_issue_is_schedule_guard.
Print Assumptions observed_partial_guard_locality.
Print Assumptions observed_cut_completed_phase.
