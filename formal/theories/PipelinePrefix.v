(* SPDX-License-Identifier: BSD-3-Clause
   The ordered access/retirement word is independent of cache hit bits for
   ordinary segments.  It is derived from operational scheduling, including
   fetch-before-retirement order when both events occupy the same round.
   No branch/control-gate or arbitrary serialized pipeline state is admitted
   by this module. Finite instruction counts delimit the available segment. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Permutation.
From WcetProof Require Import PipelineSchedule.
Import ListNotations.
Open Scope nat_scope.

Definition pipeline_issue_equations t count := forall i, i < count ->
  pipeline_issue t i = Nat.max
    (match i with 0 => 0 | S j => S (pipeline_issue t j) end)
    (match i with S (S (S j)) => S (pipeline_retire t j) | _ => 0 end).

Section Prefix.
  Context (p : pipeline_program) (t : pipeline_timing) (count : nat).
  Hypothesis Htrace : pipeline_round_trace p t count.
  Let Hequations : pipeline_issue_equations t count :=
    pipeline_issue_recurrence p t count Htrace.

  Lemma pipeline_one_younger_before_retirement i :
    S i < count -> pipeline_issue t (S i) + 1 <= pipeline_retire t i.
  Proof.
    intros Hi. pose proof (pipeline_retire_after_issue p t count Htrace i ltac:(lia)) as Hmin.
    pose proof (Hequations (S i) Hi) as Heq.
    destruct i as [|[|j]]; cbn [Nat.add] in Heq; rewrite Heq.
    - lia.
    - lia.
    - pose proof (pipeline_retire_strict p t count Htrace j (S j) ltac:(lia) ltac:(lia)) as Hfirst.
      pose proof (pipeline_retire_strict p t count Htrace (S j) (S (S j)) ltac:(lia) ltac:(lia)) as Hsecond.
      lia.
  Qed.

  Theorem pipeline_two_younger_before_retirement i :
    i + 2 < count -> pipeline_issue t (i + 2) <= pipeline_retire t i.
  Proof.
    intros Hi. pose proof (pipeline_one_younger_before_retirement i ltac:(lia)) as Hprev.
    pose proof (Hequations (i + 2) Hi) as Heq.
    replace (i + 2) with (S (S i)) in * by lia.
    destruct i as [|j]; cbn [Nat.add] in Heq; rewrite Heq.
    - lia.
    - pose proof (pipeline_retire_strict p t count Htrace j (S j) ltac:(lia) ltac:(lia)). lia.
  Qed.

  Theorem pipeline_third_younger_after_retirement i :
    i + 3 < count -> pipeline_issue t (i + 3) = pipeline_retire t i + 1.
  Proof.
    intros Hi. pose proof (pipeline_two_younger_before_retirement i ltac:(lia)) as Hprev.
    rewrite Hequations by assumption.
    replace (i + 3) with (S (S (S i))) by lia.
    replace (i + 2) with (S (S i)) in Hprev by lia.
    simpl. rewrite Nat.max_r by lia. lia.
  Qed.

  Theorem pipeline_issued_at_retirement i j :
    i < count -> j < count ->
    (pipeline_issue t j <= pipeline_retire t i <-> j <= i + 2).
  Proof.
    intros Hi Hj. split.
    - intros Htime. destruct (le_dec j (i+2)); [assumption|].
      pose proof (pipeline_third_younger_after_retirement i ltac:(lia)) as Hthird.
      destruct (Nat.eq_dec j (i+3)) as [->|Hneq]; [lia|].
      pose proof (pipeline_issue_strict p t count Htrace (i+3) j ltac:(lia) Hj). lia.
    - intros Hindex. destruct (le_dec j i) as [Hbefore|Hafter].
      + pose proof (pipeline_retire_after_issue p t count Htrace i Hi).
        destruct (Nat.eq_dec j i) as [->|Hneq]; [lia|].
        pose proof (pipeline_issue_strict p t count Htrace j i ltac:(lia) Hi). lia.
      + destruct (Nat.eq_dec j (S i)) as [->|Hneq].
        * pose proof (pipeline_one_younger_before_retirement i Hj). lia.
        * replace j with (i+2) by lia. apply pipeline_two_younger_before_retirement. lia.
  Qed.
End Prefix.

Inductive pipeline_event := PipelineFetch (index : nat) | PipelineRetire (index : nat).
Definition pipeline_event_index event :=
  match event with PipelineFetch i | PipelineRetire i => i end.
Definition pipeline_event_valid count event := pipeline_event_index event < count.
Definition pipeline_event_round t event :=
  match event with PipelineFetch i => pipeline_issue t i | PipelineRetire i => pipeline_retire t i end.

(* A chronological merge: fresh fetch precedes the retirement resource join
   when both occur in the same logical round, exactly as cacheToContext before
   isDone. Equality within a kind is harmless because occurrence indices are
   unique in the finite input event collection. *)
Definition pipeline_event_before t left right :=
  match left, right with
  | PipelineRetire _, PipelineFetch _ => pipeline_event_round t left <? pipeline_event_round t right
  | _, _ => pipeline_event_round t left <=? pipeline_event_round t right
  end.
Definition pipeline_index_before left right :=
  match left, right with
  | PipelineFetch i, PipelineFetch j | PipelineRetire i, PipelineRetire j => i <=? j
  | PipelineFetch i, PipelineRetire j => i <=? j + 2
  | PipelineRetire i, PipelineFetch j => i + 2 <? j
  end.

Lemma pipeline_strict_le_iff (f : nat -> nat) count :
  (forall j i, j < i -> i < count -> f j < f i) ->
  forall i j, i < count -> j < count -> (f i <= f j <-> i <= j).
Proof.
  intros Hstrict i j Hi Hj. split.
  - intros H. destruct (le_dec i j); [assumption|]. pose proof (Hstrict j i ltac:(lia) Hi). lia.
  - intros H. destruct (Nat.eq_dec i j) as [->|Hneq]; [lia|].
    pose proof (Hstrict i j ltac:(lia) Hj). lia.
Qed.

Theorem pipeline_event_order_from_schedule p t count :
  pipeline_round_trace p t count ->
  forall left right, pipeline_event_valid count left -> pipeline_event_valid count right ->
  pipeline_event_before t left right = pipeline_index_before left right.
Proof.
  intros Htrace left right Hl Hr.
  destruct left as [i|i], right as [j|j]; unfold pipeline_event_valid, pipeline_event_index in Hl,Hr;
    unfold pipeline_event_before, pipeline_event_round, pipeline_index_before.
  - apply Bool.eq_true_iff_eq. rewrite !Nat.leb_le.
    apply pipeline_strict_le_iff with (count:=count); [exact (pipeline_issue_strict p t count Htrace)|assumption|assumption].
  - apply Bool.eq_true_iff_eq. rewrite !Nat.leb_le.
    apply pipeline_issued_at_retirement with (p:=p) (count:=count); assumption.
  - apply Bool.eq_true_iff_eq. rewrite !Nat.ltb_lt.
    pose proof (pipeline_issued_at_retirement p t count Htrace i j Hl Hr). lia.
  - apply Bool.eq_true_iff_eq. rewrite !Nat.leb_le.
    apply pipeline_strict_le_iff with (count:=count); [exact (pipeline_retire_strict p t count Htrace)|assumption|assumption].
Qed.

(* Sorting is a specification of the extracted chronological observation,
   not consumer execution. It discards idle rounds but retains every access
   and every retirement, including their order within one round. *)
Fixpoint pipeline_event_insert (before : pipeline_event -> pipeline_event -> bool)
    (event : pipeline_event) (events : list pipeline_event) : list pipeline_event :=
  match events with
  | [] => [event]
  | head :: rest => if before event head then event :: events
                    else head :: pipeline_event_insert before event rest
  end.
Fixpoint pipeline_event_sort (before : pipeline_event -> pipeline_event -> bool)
    (events : list pipeline_event) : list pipeline_event :=
  match events with
  | [] => []
  | head :: rest => pipeline_event_insert before head (pipeline_event_sort before rest)
  end.
Definition pipeline_segment_events count :=
  map PipelineFetch (seq 0 count) ++ map PipelineRetire (seq 0 count).
Definition pipeline_chronological_word t count :=
  pipeline_event_sort (pipeline_event_before t) (pipeline_segment_events count).
Definition pipeline_canonical_word count :=
  pipeline_event_sort pipeline_index_before (pipeline_segment_events count).

Lemma pipeline_insert_members before event events x :
  In x (pipeline_event_insert before event events) -> x = event \/ In x events.
Proof.
  induction events as [|head rest IH]; simpl.
  - intuition congruence.
  - destruct (before event head); simpl; intros H.
    + intuition congruence.
    + destruct H as [->|H]; [auto|]. destruct (IH H); auto.
Qed.
Lemma pipeline_sort_members before events x :
  In x (pipeline_event_sort before events) -> In x events.
Proof.
  induction events as [|head rest IH]; simpl; [auto|].
  intros H. apply pipeline_insert_members in H as [->|H]; auto.
Qed.
Lemma pipeline_insert_ext valid first second event events :
  (forall a b, valid a -> valid b -> first a b = second a b) ->
  valid event -> Forall valid events ->
  pipeline_event_insert first event events = pipeline_event_insert second event events.
Proof.
  intros Hext Hevent Hvalid. induction Hvalid; simpl; [reflexivity|].
  rewrite Hext by assumption. destruct (second event x); [reflexivity|]. now rewrite IHHvalid.
Qed.
Lemma pipeline_sort_ext valid first second events :
  (forall a b, valid a -> valid b -> first a b = second a b) ->
  Forall valid events -> pipeline_event_sort first events = pipeline_event_sort second events.
Proof.
  intros Hext Hvalid. induction Hvalid; simpl; [reflexivity|].
  rewrite IHHvalid. apply pipeline_insert_ext with (valid:=valid); [assumption|assumption|].
  apply Forall_forall. intros element Hin. apply pipeline_sort_members in Hin.
  eapply Forall_forall; eauto.
Qed.
Lemma pipeline_segment_events_valid count :
  Forall (pipeline_event_valid count) (pipeline_segment_events count).
Proof.
  apply Forall_forall. intros event Hin. unfold pipeline_segment_events in Hin.
  apply in_app_or in Hin as [Hin|Hin]; apply in_map_iff in Hin as [i [<- Hi]];
    apply in_seq in Hi; unfold pipeline_event_valid, pipeline_event_index; lia.
Qed.
Theorem pipeline_chronological_word_canonical p t count :
  pipeline_round_trace p t count ->
  pipeline_chronological_word t count = pipeline_canonical_word count.
Proof.
  intros Htrace. unfold pipeline_chronological_word, pipeline_canonical_word.
  eapply pipeline_sort_ext with (valid:=pipeline_event_valid count).
  - exact (pipeline_event_order_from_schedule p t count Htrace).
  - apply pipeline_segment_events_valid.
Qed.
Theorem pipeline_chronological_word_independent p t q u count :
  pipeline_round_trace p t count ->
  pipeline_round_trace q u count ->
  pipeline_chronological_word t count = pipeline_chronological_word u count.
Proof.
  intros Ht Hu. rewrite (pipeline_chronological_word_canonical p t count Ht).
  symmetry. apply pipeline_chronological_word_canonical with (p:=q); assumption.
Qed.

Lemma pipeline_insert_permutation before event events :
  Permutation (event :: events) (pipeline_event_insert before event events).
Proof.
  induction events as [|head rest IH]; simpl; [reflexivity|].
  destruct (before event head); [reflexivity|].
  eapply Permutation_trans; [apply perm_swap|]. now apply perm_skip.
Qed.
Theorem pipeline_sort_permutation before events :
  Permutation events (pipeline_event_sort before events).
Proof.
  induction events as [|head rest IH]; simpl; [reflexivity|].
  eapply Permutation_trans; [apply perm_skip; exact IH|apply pipeline_insert_permutation].
Qed.
Theorem pipeline_chronological_word_complete t count :
  Permutation (pipeline_segment_events count) (pipeline_chronological_word t count).
Proof. apply pipeline_sort_permutation. Qed.

Definition pipeline_before_retirement t i event :=
  pipeline_event_round t event <=? pipeline_retire t i.
Definition pipeline_index_at_retirement i event :=
  match event with PipelineFetch j => j <=? i + 2 | PipelineRetire j => j <=? i end.
Definition pipeline_completed_word t count i :=
  filter (pipeline_before_retirement t i) (pipeline_chronological_word t count).
Definition pipeline_retirement_prefix count i :=
  filter (pipeline_index_at_retirement i) (pipeline_canonical_word count).

Theorem pipeline_event_at_retirement p t count :
  pipeline_round_trace p t count -> forall i event,
  i < count -> pipeline_event_valid count event ->
  pipeline_before_retirement t i event = pipeline_index_at_retirement i event.
Proof.
  intros Htrace i [j|j] Hi Hj;
    unfold pipeline_before_retirement, pipeline_index_at_retirement,
      pipeline_event_round, pipeline_event_valid, pipeline_event_index in *;
    apply Bool.eq_true_iff_eq; rewrite !Nat.leb_le.
  - exact (pipeline_issued_at_retirement p t count Htrace i j Hi Hj).
  - apply pipeline_strict_le_iff with (count:=count);
      [exact (pipeline_retire_strict p t count Htrace)|assumption|assumption].
Qed.
Lemma pipeline_filter_ext_in (first second : pipeline_event -> bool) (events : list pipeline_event) :
  (forall event, In event events -> first event = second event) ->
  filter first events = filter second events.
Proof.
  intros H. induction events as [|head rest IH]; simpl; [reflexivity|].
  rewrite (H head (or_introl eq_refl)).
  rewrite IH by (intros event Hin; apply H; right; exact Hin). reflexivity.
Qed.
Theorem pipeline_completed_word_canonical p t count i :
  pipeline_round_trace p t count -> i < count ->
  pipeline_completed_word t count i = pipeline_retirement_prefix count i.
Proof.
  intros Htrace Hi. unfold pipeline_completed_word, pipeline_retirement_prefix.
  rewrite (pipeline_chronological_word_canonical p t count Htrace).
  apply pipeline_filter_ext_in. intros event Hin.
  apply pipeline_event_at_retirement with (p:=p) (count:=count); [assumption|assumption|].
  unfold pipeline_canonical_word in Hin. apply pipeline_sort_members in Hin.
  eapply Forall_forall; [apply pipeline_segment_events_valid|exact Hin].
Qed.
Theorem pipeline_completed_word_independent p t q u count i :
  pipeline_round_trace p t count -> pipeline_round_trace q u count -> i < count ->
  pipeline_completed_word t count i = pipeline_completed_word u count i.
Proof.
  intros Ht Hu Hi. rewrite (pipeline_completed_word_canonical p t count i Ht Hi).
  symmetry. apply pipeline_completed_word_canonical with (p:=q); assumption.
Qed.

(* Mapping each occurrence to its immutable instruction address and each
   retirement to its abstract snapshot preserves this common ordered word.
   The payload map is arbitrary; addresses may repeat in later occurrences. *)
Theorem pipeline_completed_observations_independent {Observation : Type}
    (observe : pipeline_event -> Observation) p t q u count i :
  pipeline_round_trace p t count -> pipeline_round_trace q u count -> i < count ->
  map observe (pipeline_completed_word t count i) =
  map observe (pipeline_completed_word u count i).
Proof. intros Ht Hu Hi. now rewrite (pipeline_completed_word_independent p t q u count i Ht Hu Hi). Qed.

Print Assumptions pipeline_two_younger_before_retirement.
Print Assumptions pipeline_third_younger_after_retirement.
Print Assumptions pipeline_issued_at_retirement.
Print Assumptions pipeline_completed_word_independent.
Print Assumptions pipeline_chronological_word_complete.
