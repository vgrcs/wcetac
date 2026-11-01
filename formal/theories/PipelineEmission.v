(* SPDX-License-Identifier: BSD-3-Clause
   Local round emission and its ordered observation. Each round emits exactly
   the occurrence whose issue timestamp matches the round, then precisely the
   retirements at that round. These local clauses replace a supplied global
   event-word equality. The finite emitter scans admitted occurrence indices;
   it specifies the logical scheduler, not the Haskell slot representation. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Sorted Sorting.Permutation.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEventOrder LRPipelineTiming
  LRFetchSnapshots LRFetchAlignment.
Import ListNotations.
Open Scope nat_scope.

Record pipeline_local_emission (t : pipeline_timing) (count r : nat)
    (round : lr_pipeline_round) : Prop := {
  pipeline_local_issue : forall i,
    lr_pipeline_issue_id round = Some i <-> i < count /\ pipeline_issue t i = r;
  pipeline_local_retire : forall i,
    In i (lr_pipeline_retired_ids round) <-> i < count /\ pipeline_retire t i = r;
  pipeline_local_retire_unique : NoDup (lr_pipeline_retired_ids round)
}.
Definition pipeline_emission t count endpoint rounds :=
  Forall2 (pipeline_local_emission t count)
    (seq 0 (S (pipeline_retire t endpoint))) rounds.
Definition pipeline_round_observations round :=
  (match lr_pipeline_issue_id round with Some i => [PipelineFetch i] | None => [] end) ++
  map PipelineRetire (lr_pipeline_retired_ids round).
Definition pipeline_emitted_word rounds := flat_map pipeline_round_observations rounds.
Definition pipeline_indices_at (timestamp : nat -> nat) count r :=
  filter (fun i => timestamp i =? r) (seq 0 count).
Definition pipeline_emit_round t count r : lr_pipeline_round :=
  {|lr_pipeline_issue_id := hd_error (pipeline_indices_at (pipeline_issue t) count r);
    lr_pipeline_retired_ids := pipeline_indices_at (pipeline_retire t) count r|}.
Definition pipeline_emit t count endpoint :=
  map (pipeline_emit_round t count) (seq 0 (S (pipeline_retire t endpoint))).

Lemma pipeline_timestamp_injective (f : nat -> nat) count :
  (forall j i, j < i -> i < count -> f j < f i) ->
  forall i j, i < count -> j < count -> f i = f j -> i = j.
Proof.
  intros Hstrict i j Hi Hj Heq. destruct (Nat.lt_trichotomy i j) as [H|[H|H]]; auto.
  - pose proof (Hstrict i j H Hj). lia.
  - pose proof (Hstrict j i H Hi). lia.
Qed.
Theorem pipeline_local_retire_shape p t count r round :
  pipeline_round_trace p t count -> pipeline_local_emission t count r round ->
  lr_pipeline_retired_ids round = [] \/ exists i, lr_pipeline_retired_ids round = [i].
Proof.
  intros Htrace Hlocal. destruct (lr_pipeline_retired_ids round) as [|i [|j rest]] eqn:Hids; auto.
  - right; exists i; reflexivity.
  - assert (Hi : i < count /\ pipeline_retire t i = r).
    { apply (pipeline_local_retire _ _ _ _ Hlocal). rewrite Hids; simpl; auto. }
    assert (Hj : j < count /\ pipeline_retire t j = r).
    { apply (pipeline_local_retire _ _ _ _ Hlocal). rewrite Hids; simpl; auto. }
    assert (Hij : i=j).
    { eapply pipeline_timestamp_injective; [exact (pipeline_retire_strict p t count Htrace)|tauto|tauto|intuition congruence]. }
    pose proof (pipeline_local_retire_unique _ _ _ _ Hlocal) as Hunique.
    rewrite Hids, Hij in Hunique. inversion Hunique; subst. exfalso. apply H1; simpl; auto.
Qed.

Lemma pipeline_round_fetch_member round i :
  In (PipelineFetch i) (pipeline_round_observations round) <-> lr_pipeline_issue_id round = Some i.
Proof.
  unfold pipeline_round_observations. rewrite in_app_iff.
  assert (Hnone : ~ In (PipelineFetch i) (map PipelineRetire (lr_pipeline_retired_ids round))).
  { intros H. apply in_map_iff in H as [j [Heq _]]. discriminate. }
  destruct (lr_pipeline_issue_id round) as [j|]; simpl; intuition congruence.
Qed.
Lemma pipeline_round_retire_member round i :
  In (PipelineRetire i) (pipeline_round_observations round) <-> In i (lr_pipeline_retired_ids round).
Proof.
  unfold pipeline_round_observations. rewrite in_app_iff.
  assert (Hnone : ~ In (PipelineRetire i)
    (match lr_pipeline_issue_id round with Some j => [PipelineFetch j] | None => [] end)).
  { destruct (lr_pipeline_issue_id round); simpl; intuition congruence. }
  split.
  - intros [H|H]; [contradiction|]. apply in_map_iff in H as [j [Heq Hin]]. inversion Heq; subst; assumption.
  - intros H. right. apply in_map, H.
Qed.
Theorem pipeline_local_observation_member t count r round event :
  pipeline_local_emission t count r round ->
  (In event (pipeline_round_observations round) <->
    pipeline_event_valid count event /\ pipeline_event_round t event = r).
Proof.
  intros H. destruct event; unfold pipeline_event_valid, pipeline_event_index, pipeline_event_round.
  - rewrite pipeline_round_fetch_member. exact (pipeline_local_issue _ _ _ _ H index).
  - rewrite pipeline_round_retire_member. exact (pipeline_local_retire _ _ _ _ H index).
Qed.
Theorem pipeline_local_observation_nodup p t count r round :
  pipeline_round_trace p t count -> pipeline_local_emission t count r round ->
  NoDup (pipeline_round_observations round).
Proof.
  intros Htrace Hlocal. unfold pipeline_round_observations.
  destruct (pipeline_local_retire_shape p t count r round Htrace Hlocal) as [Hids|[i Hids]];
    rewrite Hids; destruct (lr_pipeline_issue_id round); simpl;
    repeat constructor; simpl; intuition congruence.
Qed.
Theorem pipeline_local_observation_sorted p t count r round :
  pipeline_round_trace p t count -> pipeline_local_emission t count r round ->
  StronglySorted (pipeline_event_le t) (pipeline_round_observations round).
Proof.
  intros Htrace Hlocal.
  destruct (pipeline_local_retire_shape p t count r round Htrace Hlocal) as [Hids|[j Hids]];
    unfold pipeline_round_observations; rewrite Hids;
    destruct (lr_pipeline_issue_id round) as [i|] eqn:Hissue; simpl; repeat constructor.
  unfold pipeline_event_le, pipeline_event_before, pipeline_event_round.
  apply Nat.leb_le.
  pose proof (proj1 (pipeline_local_issue _ _ _ _ Hlocal i) Hissue) as [_ Hi].
  assert (Hj : pipeline_retire t j = r).
  { apply (proj2 (proj1 (pipeline_local_retire _ _ _ _ Hlocal j) ltac:(rewrite Hids; simpl; auto))). }
  lia.
Qed.

Theorem pipeline_emission_member t count times rounds :
  Forall2 (pipeline_local_emission t count) times rounds -> forall event,
  (In event (pipeline_emitted_word rounds) <->
    pipeline_event_valid count event /\ In (pipeline_event_round t event) times).
Proof.
  intros Hlocal. induction Hlocal; intros event; [simpl; tauto|].
  change (In event (pipeline_round_observations y ++ pipeline_emitted_word l') <->
    pipeline_event_valid count event /\ In (pipeline_event_round t event) (x::l)).
  rewrite in_app_iff, (pipeline_local_observation_member t count x y event H), IHHlocal.
  simpl; intuition congruence.
Qed.
Lemma pipeline_strongly_sorted_append {A : Type} (R : A -> A -> Prop) left right :
  StronglySorted R left -> StronglySorted R right ->
  (forall a b, In a left -> In b right -> R a b) -> StronglySorted R (left ++ right).
Proof.
  intros Hl Hr Hcross. induction Hl; simpl; [exact Hr|].
  constructor.
  - apply IHHl. intros; apply Hcross; simpl; auto.
  - apply Forall_app. split; [assumption|]. apply Forall_forall. intros; apply Hcross; simpl; auto.
Qed.
Theorem pipeline_emission_sorted p t count times rounds :
  pipeline_round_trace p t count ->
  Forall2 (pipeline_local_emission t count) times rounds ->
  StronglySorted Nat.lt times ->
  StronglySorted (pipeline_event_le t) (pipeline_emitted_word rounds).
Proof.
  intros Htrace Hlocal. induction Hlocal; intros Horder; [constructor|].
  inversion Horder as [|? ? Htail Hall]; subst.
  change (StronglySorted (pipeline_event_le t)
    (pipeline_round_observations y ++ pipeline_emitted_word l')).
  apply pipeline_strongly_sorted_append.
  - eapply pipeline_local_observation_sorted; eauto.
  - apply IHHlocal, Htail.
  - intros first last Hfirst Hlast.
    apply (pipeline_local_observation_member _ _ _ _ _ H) in Hfirst as [_ Hfirst].
    apply (pipeline_emission_member _ _ _ _ Hlocal) in Hlast as [_ Hlast].
    apply pipeline_event_earlier_round. rewrite Hfirst.
    eapply Forall_forall; eauto.
Qed.
Theorem pipeline_emission_nodup p t count times rounds :
  pipeline_round_trace p t count ->
  Forall2 (pipeline_local_emission t count) times rounds ->
  StronglySorted Nat.lt times -> NoDup (pipeline_emitted_word rounds).
Proof.
  intros Htrace Hlocal. induction Hlocal; intros Horder; [constructor|].
  inversion Horder as [|? ? Htail Hall]; subst.
  change (NoDup (pipeline_round_observations y ++ pipeline_emitted_word l')).
  apply NoDup_app.
  - eapply pipeline_local_observation_nodup; eauto.
  - apply IHHlocal, Htail.
  - intros event Hfirst Hlast.
    apply (pipeline_local_observation_member _ _ _ _ _ H) in Hfirst as [_ Hfirst].
    apply (pipeline_emission_member _ _ _ _ Hlocal) in Hlast as [_ Hlast].
    assert (Hlt : x < pipeline_event_round t event) by (eapply Forall_forall; eauto). lia.
Qed.
Lemma pipeline_round_sequence_sorted start length : StronglySorted Nat.lt (seq start length).
Proof.
  revert start. induction length; intros start; simpl; constructor.
  - apply IHlength.
  - apply Forall_forall. intros r Hr. apply in_seq in Hr. lia.
Qed.

Theorem pipeline_emitted_word_is_completed p t count endpoint rounds :
  pipeline_round_trace p t count -> pipeline_emission t count endpoint rounds ->
  pipeline_emitted_word rounds = pipeline_completed_word t count endpoint.
Proof.
  intros Htrace Hlocal. unfold pipeline_emission in Hlocal.
  eapply pipeline_sorted_permutation_unique with (p:=p) (count:=count).
  - exact Htrace.
  - apply Forall_forall. intros event Hin. apply (pipeline_emission_member _ _ _ _ Hlocal) in Hin. tauto.
  - apply pipeline_completed_word_valid.
  - eapply pipeline_emission_sorted; eauto. apply pipeline_round_sequence_sorted.
  - apply pipeline_completed_word_sorted.
  - apply NoDup_Permutation.
    + eapply pipeline_emission_nodup; eauto. apply pipeline_round_sequence_sorted.
    + apply pipeline_completed_word_nodup.
    + intros event. rewrite (pipeline_emission_member _ _ _ _ Hlocal), pipeline_completed_word_member, in_seq. intuition lia.
Qed.

Lemma pipeline_snapshot_word_append {A : Type} (left right : list (@lr_snapshot_event nat A)) :
  lr_snapshot_resource_word (left ++ right) =
  lr_snapshot_resource_word left ++ lr_snapshot_resource_word right.
Proof. induction left as [|event rest IH]; simpl; [reflexivity|]. destruct event; simpl; now rewrite IH. Qed.
Lemma pipeline_round_snapshot_observations {A : Type} (address : nat -> A) round :
  lr_snapshot_resource_word (lr_pipeline_round_word address round) =
  map (lr_pipeline_tag address) (pipeline_round_observations round).
Proof.
  unfold lr_pipeline_round_word, pipeline_round_observations.
  assert (Hretire : forall indices,
    lr_snapshot_resource_word (map (@LRSnapshotRetire nat A) indices) =
      map (lr_pipeline_tag address) (map PipelineRetire indices)).
  { induction indices; simpl; [reflexivity|]. now rewrite IHindices. }
  destruct (lr_pipeline_issue_id round); simpl; now rewrite Hretire.
Qed.
Theorem pipeline_emission_snapshot_observations {A : Type} (address : nat -> A) rounds :
  lr_snapshot_resource_word (lr_pipeline_round_word_list address rounds) =
  map (lr_pipeline_tag address) (pipeline_emitted_word rounds).
Proof.
  induction rounds as [|round rest IH]; [reflexivity|].
  change (lr_snapshot_resource_word (lr_pipeline_round_word address round ++ lr_pipeline_round_word_list address rest) =
    map (lr_pipeline_tag address) (pipeline_round_observations round ++ pipeline_emitted_word rest)).
  rewrite pipeline_snapshot_word_append, map_app, pipeline_round_snapshot_observations, IH. reflexivity.
Qed.
Theorem pipeline_emission_coherent {A : Type} (address : nat -> A) p t count endpoint rounds :
  pipeline_round_trace p t count -> endpoint < count -> pipeline_emission t count endpoint rounds ->
  lr_pipeline_coherent address t count endpoint rounds.
Proof.
  intros Htrace Hend Hemit. constructor; [assumption| |].
  - unfold pipeline_emission in Hemit. apply Forall2_length in Hemit. rewrite length_seq in Hemit. lia.
  - rewrite pipeline_emission_snapshot_observations.
    rewrite (pipeline_emitted_word_is_completed p t count endpoint rounds Htrace Hemit). reflexivity.
Qed.

Theorem pipeline_indices_at_member timestamp count r i :
  In i (pipeline_indices_at timestamp count r) <-> i < count /\ timestamp i = r.
Proof.
  unfold pipeline_indices_at. rewrite filter_In, in_seq, Nat.eqb_eq. intuition lia.
Qed.
Theorem pipeline_indices_at_nodup timestamp count r :
  NoDup (pipeline_indices_at timestamp count r).
Proof. unfold pipeline_indices_at. apply NoDup_filter, seq_NoDup. Qed.
Lemma pipeline_indices_at_head timestamp count r :
  (forall j i, j < i -> i < count -> timestamp j < timestamp i) ->
  forall i, hd_error (pipeline_indices_at timestamp count r) = Some i <->
    i < count /\ timestamp i = r.
Proof.
  intros Hstrict i. destruct (pipeline_indices_at timestamp count r) as [|head tail] eqn:Hindices; simpl.
  - split; [discriminate|]. intros Hi. apply pipeline_indices_at_member in Hi. rewrite Hindices in Hi. contradiction.
  - split.
    + intros Heq. inversion Heq; subst. apply pipeline_indices_at_member. rewrite Hindices; simpl; auto.
    + intros Hi. assert (Hhead : head < count /\ timestamp head = r).
      { apply pipeline_indices_at_member. rewrite Hindices; simpl; auto. }
      assert (Heq : head=i).
      { eapply pipeline_timestamp_injective; [exact Hstrict|tauto|tauto|intuition congruence]. }
      now subst head.
Qed.
Theorem pipeline_emit_round_sound p t count r :
  pipeline_round_trace p t count -> pipeline_local_emission t count r (pipeline_emit_round t count r).
Proof.
  intros Htrace. constructor; simpl.
  - apply pipeline_indices_at_head. exact (pipeline_issue_strict p t count Htrace).
  - apply pipeline_indices_at_member.
  - apply pipeline_indices_at_nodup.
Qed.
Theorem pipeline_emit_sound p t count endpoint :
  pipeline_round_trace p t count -> pipeline_emission t count endpoint (pipeline_emit t count endpoint).
Proof.
  intros Htrace. unfold pipeline_emission, pipeline_emit.
  induction (seq 0 (S (pipeline_retire t endpoint))); simpl; constructor; auto.
  apply pipeline_emit_round_sound with (p:=p), Htrace.
Qed.
Theorem pipeline_emit_coherent {A : Type} (address : nat -> A) p t count endpoint :
  pipeline_round_trace p t count -> endpoint < count ->
  lr_pipeline_coherent address t count endpoint (pipeline_emit t count endpoint).
Proof.
  intros Htrace Hend. apply pipeline_emission_coherent with (p:=p); try assumption.
  apply pipeline_emit_sound with (p:=p), Htrace.
Qed.
Theorem pipeline_emission_exists p t count endpoint :
  pipeline_round_trace p t count -> exists rounds, pipeline_emission t count endpoint rounds.
Proof. intros H. exists (pipeline_emit t count endpoint). now apply pipeline_emit_sound with (p:=p). Qed.
Theorem pipeline_emitted_common_snapshot_word {A : Type} (address : nat -> A)
    p t q u count endpoint actual calculated :
  pipeline_round_trace p t count -> pipeline_round_trace q u count -> endpoint < count ->
  pipeline_emission t count endpoint actual -> pipeline_emission u count endpoint calculated ->
  lr_snapshot_resource_word (lr_pipeline_round_word_list address actual) =
  lr_snapshot_resource_word (lr_pipeline_round_word_list address calculated).
Proof.
  intros Ht Hu Hend Ha Hc. apply lr_pipeline_coherent_common_word with
    (p:=p) (t:=t) (q:=q) (u:=u) (count:=count) (endpoint:=endpoint); try assumption;
    eapply pipeline_emission_coherent; eauto.
Qed.

Print Assumptions pipeline_emitted_word_is_completed.
Print Assumptions pipeline_emission_coherent.
Print Assumptions pipeline_emit_sound.
Print Assumptions pipeline_emit_coherent.
Print Assumptions pipeline_emitted_common_snapshot_word.

Definition pipeline_is_fetch event := match event with PipelineFetch _ => true | _ => false end.
Fixpoint pipeline_fetch_ids events :=
  match events with [] => [] | PipelineFetch i :: rest => i :: pipeline_fetch_ids rest
    | PipelineRetire _ :: rest => pipeline_fetch_ids rest end.
Definition pipeline_emitted_fetch_ids rounds := pipeline_fetch_ids (pipeline_emitted_word rounds).
Lemma pipeline_fetch_ids_filter events :
  map PipelineFetch (pipeline_fetch_ids events) = filter pipeline_is_fetch events.
Proof. induction events as [|event rest IH]; simpl; [reflexivity|]. destruct event; simpl; now rewrite IH. Qed.
Lemma pipeline_fetch_map_member i indices :
  In (PipelineFetch i) (map PipelineFetch indices) <-> In i indices.
Proof.
  split; [intros H; apply in_map_iff in H as [j [Heq Hin]]; inversion Heq; subst; assumption|apply in_map].
Qed.
Lemma pipeline_fetch_map_injective first last :
  map PipelineFetch first = map PipelineFetch last -> first=last.
Proof.
  revert last. induction first; intros [|j rest] H; simpl in H; try discriminate; [reflexivity|].
  inversion H; subst. f_equal. now apply IHfirst.
Qed.
Lemma pipeline_fetch_sequence_sorted p t count start length :
  pipeline_round_trace p t count -> start + length <= count ->
  StronglySorted (pipeline_event_le t) (map PipelineFetch (seq start length)).
Proof.
  intros Htrace. revert start. induction length; intros start Hbound; simpl; constructor.
  - apply IHlength; lia.
  - apply Forall_forall. intros event Hin. apply in_map_iff in Hin as [j [<- Hin]].
    apply in_seq in Hin. unfold pipeline_event_le, pipeline_event_before, pipeline_event_round.
    apply Nat.leb_le. pose proof (pipeline_issue_strict p t count Htrace start j ltac:(lia) ltac:(lia)). lia.
Qed.
Theorem pipeline_completed_fetch_word p t count endpoint :
  pipeline_round_trace p t count -> endpoint < count ->
  filter pipeline_is_fetch (pipeline_completed_word t count endpoint) =
  map PipelineFetch (seq 0 (Nat.min count (endpoint+3))).
Proof.
  intros Htrace Hend.
  eapply pipeline_sorted_permutation_unique with (p:=p) (count:=count).
  - exact Htrace.
  - apply Forall_forall. intros event Hin. apply filter_In in Hin as [Hin _].
    eapply Forall_forall; [apply pipeline_completed_word_valid|exact Hin].
  - apply Forall_forall. intros event Hin. apply in_map_iff in Hin as [i [<- Hin]].
    apply in_seq in Hin. unfold pipeline_event_valid, pipeline_event_index. lia.
  - apply pipeline_sorted_filter, pipeline_completed_word_sorted.
  - apply pipeline_fetch_sequence_sorted with (p:=p) (count:=count); [assumption|lia].
  - apply NoDup_Permutation.
    + apply NoDup_filter, pipeline_completed_word_nodup.
    + apply pipeline_event_map_nodup; [intros; congruence|apply seq_NoDup].
    + intros [i|i].
      * rewrite filter_In, pipeline_completed_word_member, pipeline_fetch_map_member, in_seq.
        unfold pipeline_is_fetch, pipeline_event_valid, pipeline_event_index, pipeline_event_round.
        split.
        -- intros [[Hi Htime] _]. apply (pipeline_issued_at_retirement p t count Htrace endpoint i Hend Hi) in Htime. lia.
        -- intros Hi. assert (Hvalid : i<count) by lia. split; [split; [assumption|]|reflexivity].
           apply (pipeline_issued_at_retirement p t count Htrace endpoint i Hend Hvalid). lia.
      * rewrite filter_In. split.
        -- intros [_ H]; discriminate.
        -- intros H. apply in_map_iff in H as [j [Heq _]]. discriminate.
Qed.
Theorem pipeline_emitted_fetch_ids_exact p t count endpoint rounds :
  pipeline_round_trace p t count -> endpoint < count -> pipeline_emission t count endpoint rounds ->
  pipeline_emitted_fetch_ids rounds = seq 0 (Nat.min count (endpoint+3)).
Proof.
  intros Htrace Hend Hlocal. unfold pipeline_emitted_fetch_ids.
  apply pipeline_fetch_map_injective. rewrite pipeline_fetch_ids_filter.
  rewrite (pipeline_emitted_word_is_completed p t count endpoint rounds Htrace Hlocal).
  apply pipeline_completed_fetch_word with (p:=p); assumption.
Qed.
Corollary pipeline_emitted_fetch_count p t count endpoint rounds :
  pipeline_round_trace p t count -> endpoint < count -> pipeline_emission t count endpoint rounds ->
  List.length (pipeline_emitted_fetch_ids rounds) = Nat.min count (endpoint+3) /\
  endpoint < List.length (pipeline_emitted_fetch_ids rounds).
Proof.
  intros Htrace Hend Hlocal. rewrite (pipeline_emitted_fetch_ids_exact p t count endpoint rounds Htrace Hend Hlocal), length_seq.
  split; [reflexivity|lia].
Qed.
Print Assumptions pipeline_emitted_fetch_ids_exact.
