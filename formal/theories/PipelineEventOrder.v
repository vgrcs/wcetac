(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Chronological order for operational pipeline observations. The key is the
   logical round followed by fetch-before-retirement phase. Sorting is a
   proof-level observation; it is not executed by the certificate consumer.
   Antisymmetry on occurrences follows from the operational trace's strict
   issue and retirement orders, not from a supplied observation-word equality. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Sorted Sorting.Permutation.
From WcetProof Require Import PipelineSchedule PipelinePrefix.
Import ListNotations.
Open Scope nat_scope.

Definition pipeline_event_le t left right := pipeline_event_before t left right = true.
Definition pipeline_event_phase event :=
  match event with PipelineFetch _ => 0 | PipelineRetire _ => 1 end.
Definition pipeline_event_key t event :=
  2 * pipeline_event_round t event + pipeline_event_phase event.

Theorem pipeline_event_le_key t left right :
  pipeline_event_le t left right <-> pipeline_event_key t left <= pipeline_event_key t right.
Proof.
  destruct left, right; unfold pipeline_event_le, pipeline_event_before,
    pipeline_event_key, pipeline_event_round, pipeline_event_phase;
    rewrite ?Nat.leb_le, ?Nat.ltb_lt; lia.
Qed.
Theorem pipeline_event_le_refl t event : pipeline_event_le t event event.
Proof. apply pipeline_event_le_key; lia. Qed.
Theorem pipeline_event_le_trans t first middle last :
  pipeline_event_le t first middle -> pipeline_event_le t middle last ->
  pipeline_event_le t first last.
Proof. rewrite !pipeline_event_le_key; lia. Qed.
Theorem pipeline_event_le_total t left right :
  pipeline_event_le t left right \/ pipeline_event_le t right left.
Proof. rewrite !pipeline_event_le_key; lia. Qed.
Theorem pipeline_event_le_round t left right :
  pipeline_event_le t left right -> pipeline_event_round t left <= pipeline_event_round t right.
Proof.
  rewrite pipeline_event_le_key. destruct left, right;
    unfold pipeline_event_key, pipeline_event_round, pipeline_event_phase; lia.
Qed.
Theorem pipeline_event_earlier_round t left right :
  pipeline_event_round t left < pipeline_event_round t right -> pipeline_event_le t left right.
Proof.
  rewrite pipeline_event_le_key. destruct left, right;
    unfold pipeline_event_key, pipeline_event_round, pipeline_event_phase; lia.
Qed.
Theorem pipeline_event_le_antisym p t count left right :
  pipeline_round_trace p t count ->
  pipeline_event_valid count left -> pipeline_event_valid count right ->
  pipeline_event_le t left right -> pipeline_event_le t right left -> left = right.
Proof.
  intros Htrace Hl Hr. unfold pipeline_event_le.
  rewrite (pipeline_event_order_from_schedule p t count Htrace left right Hl Hr),
    (pipeline_event_order_from_schedule p t count Htrace right left Hr Hl).
  destruct left, right; unfold pipeline_index_before;
    rewrite ?Nat.leb_le, ?Nat.ltb_lt; intros; f_equal; lia.
Qed.

Lemma pipeline_event_insert_sorted t event events :
  StronglySorted (pipeline_event_le t) events ->
  StronglySorted (pipeline_event_le t)
    (pipeline_event_insert (pipeline_event_before t) event events).
Proof.
  intros Hsorted. induction Hsorted as [|head rest Hsorted IH Hhead]; simpl.
  - constructor; constructor.
  - destruct (pipeline_event_before t event head) eqn:Hbefore.
    + constructor.
      * constructor; assumption.
      * constructor; [exact Hbefore|].
        apply Forall_forall. intros x Hin.
        eapply pipeline_event_le_trans; [exact Hbefore|].
        exact (proj1 (Forall_forall _ _) Hhead x Hin).
    + constructor; [exact IH|]. apply Forall_forall. intros x Hin.
      apply pipeline_insert_members in Hin as [->|Hin].
      * destruct (pipeline_event_le_total t head event) as [H|H]; [exact H|].
        unfold pipeline_event_le in H. congruence.
      * exact (proj1 (Forall_forall _ _) Hhead x Hin).
Qed.
Theorem pipeline_event_sort_sorted t events :
  StronglySorted (pipeline_event_le t)
    (pipeline_event_sort (pipeline_event_before t) events).
Proof.
  induction events as [|event rest IH]; simpl; [constructor|].
  apply pipeline_event_insert_sorted, IH.
Qed.
Theorem pipeline_chronological_word_sorted t count :
  StronglySorted (pipeline_event_le t) (pipeline_chronological_word t count).
Proof. apply pipeline_event_sort_sorted. Qed.

Lemma pipeline_sorted_head_le t head rest x :
  StronglySorted (pipeline_event_le t) (head::rest) ->
  In x (head::rest) -> pipeline_event_le t head x.
Proof.
  intros Hsorted [<-|Hin]; [apply pipeline_event_le_refl|].
  apply StronglySorted_inv in Hsorted as [_ Hhead].
  exact (proj1 (Forall_forall _ _) Hhead x Hin).
Qed.
Theorem pipeline_sorted_permutation_unique p t count left right :
  pipeline_round_trace p t count ->
  Forall (pipeline_event_valid count) left -> Forall (pipeline_event_valid count) right ->
  StronglySorted (pipeline_event_le t) left -> StronglySorted (pipeline_event_le t) right ->
  Permutation left right -> left = right.
Proof.
  intros Htrace. revert right. induction left as [|head rest IH];
    intros right Hleft Hright Hsorted Hsorted' Hperm.
  - symmetry. apply Permutation_nil, Hperm.
  - destruct right as [|other tail].
    + apply Permutation_sym in Hperm. apply Permutation_nil in Hperm. discriminate.
    + assert (Hhead : pipeline_event_valid count head) by (inversion Hleft; assumption).
      assert (Hother : pipeline_event_valid count other) by (inversion Hright; assumption).
      assert (Heq : head = other).
      { eapply pipeline_event_le_antisym; [exact Htrace|exact Hhead|exact Hother| |].
        - eapply pipeline_sorted_head_le; [exact Hsorted|].
          eapply Permutation_in; [apply Permutation_sym; exact Hperm|]. simpl; auto.
        - eapply pipeline_sorted_head_le; [exact Hsorted'|].
          eapply Permutation_in; [exact Hperm|]. simpl; auto. }
      subst other. f_equal. apply IH.
      * inversion Hleft; assumption.
      * inversion Hright; assumption.
      * exact (proj1 (StronglySorted_inv Hsorted)).
      * exact (proj1 (StronglySorted_inv Hsorted')).
      * exact (Permutation_cons_inv Hperm).
Qed.

Lemma pipeline_sorted_filter t keep events :
  StronglySorted (pipeline_event_le t) events ->
  StronglySorted (pipeline_event_le t) (filter keep events).
Proof.
  intros Hsorted. induction Hsorted as [|head rest Hsorted IH Hhead]; simpl; [constructor|].
  destruct (keep head); [|exact IH]. constructor; [exact IH|].
  apply Forall_forall. intros x Hin. apply filter_In in Hin as [Hin _].
  exact (proj1 (Forall_forall _ _) Hhead x Hin).
Qed.
Theorem pipeline_completed_word_sorted t count endpoint :
  StronglySorted (pipeline_event_le t) (pipeline_completed_word t count endpoint).
Proof. apply pipeline_sorted_filter, pipeline_chronological_word_sorted. Qed.
Theorem pipeline_chronological_word_valid t count :
  Forall (pipeline_event_valid count) (pipeline_chronological_word t count).
Proof.
  apply Forall_forall. intros event Hin. apply pipeline_sort_members in Hin.
  exact (proj1 (Forall_forall _ _) (pipeline_segment_events_valid count) event Hin).
Qed.
Theorem pipeline_completed_word_valid t count endpoint :
  Forall (pipeline_event_valid count) (pipeline_completed_word t count endpoint).
Proof.
  apply Forall_forall. intros event Hin. apply filter_In in Hin as [Hin _].
  exact (proj1 (Forall_forall _ _) (pipeline_chronological_word_valid t count) event Hin).
Qed.

Print Assumptions pipeline_event_le_antisym.
Print Assumptions pipeline_event_sort_sorted.
Print Assumptions pipeline_sorted_permutation_unique.
Print Assumptions pipeline_completed_word_sorted.

Lemma pipeline_event_map_nodup (f : nat -> pipeline_event) indices :
  (forall i j, f i = f j -> i = j) -> NoDup indices -> NoDup (map f indices).
Proof.
  intros Hinjective Hnodup. induction Hnodup as [|i rest Hnot Hnodup IH]; simpl; constructor; auto.
  intros Hin. apply in_map_iff in Hin as [j [Heq Hin]].
  apply Hinjective in Heq. subst j. contradiction.
Qed.
Theorem pipeline_segment_events_nodup count : NoDup (pipeline_segment_events count).
Proof.
  unfold pipeline_segment_events. apply NoDup_app. repeat split.
  - apply pipeline_event_map_nodup; [intros; congruence|apply seq_NoDup].
  - apply pipeline_event_map_nodup; [intros; congruence|apply seq_NoDup].
  - intros event Hfetch Hretire.
    apply in_map_iff in Hfetch as [i [Hi _]].
    apply in_map_iff in Hretire as [j [Hj _]]. congruence.
Qed.
Theorem pipeline_chronological_word_nodup t count :
  NoDup (pipeline_chronological_word t count).
Proof.
  eapply Permutation_NoDup; [apply pipeline_chronological_word_complete|].
  apply pipeline_segment_events_nodup.
Qed.
Theorem pipeline_completed_word_nodup t count endpoint :
  NoDup (pipeline_completed_word t count endpoint).
Proof. apply NoDup_filter, pipeline_chronological_word_nodup. Qed.
Theorem pipeline_completed_word_member t count endpoint event :
  In event (pipeline_completed_word t count endpoint) <->
  pipeline_event_valid count event /\
    pipeline_event_round t event <= pipeline_retire t endpoint.
Proof.
  unfold pipeline_completed_word. rewrite filter_In.
  unfold pipeline_before_retirement. rewrite Nat.leb_le.
  assert (Hmember : In event (pipeline_chronological_word t count) <->
    pipeline_event_valid count event).
  { assert (Hperm : In event (pipeline_chronological_word t count) <->
        In event (pipeline_segment_events count)).
    { split; intros H; eapply Permutation_in; [|exact H| |exact H].
      - apply Permutation_sym, pipeline_chronological_word_complete.
      - apply pipeline_chronological_word_complete. }
    rewrite Hperm. unfold pipeline_segment_events, pipeline_event_valid.
    rewrite in_app_iff. destruct event; simpl;
      split; intros H.
    - destruct H as [H|H]; apply in_map_iff in H as [i [Heq Hin]];
        inversion Heq; subst; apply in_seq in Hin; lia.
    - left. apply in_map_iff. exists index. split; [reflexivity|]. apply in_seq; lia.
    - destruct H as [H|H]; apply in_map_iff in H as [i [Heq Hin]];
        inversion Heq; subst; apply in_seq in Hin; lia.
    - right. apply in_map_iff. exists index. split; [reflexivity|]. apply in_seq; lia. }
  rewrite Hmember. reflexivity.
Qed.
Print Assumptions pipeline_completed_word_member.
Print Assumptions pipeline_completed_word_nodup.
