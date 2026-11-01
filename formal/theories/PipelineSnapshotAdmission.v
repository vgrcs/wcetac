(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Snapshot expansion succeeds for every locally emitted ordinary schedule.
   A live snapshot belongs exactly to an issued, not-yet-retired occurrence.
   This support invariant proves freshness and successful retirement lookup;
   snapshot values are computed by the cache operations and never supplied as
   a successful-expansion premise. No cache algebraic law is required here.
   Control flush/restart and correspondence with Haskell slot vectors remain
   outside this ordinary-segment ownership theorem. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEmission
  LRPipelineTiming LRFetchSemantics LRFetchSnapshots.
Import ListNotations.
Open Scope nat_scope.

Section SnapshotAdmission.
Context {Address MustCache : Type}.
Variable address : nat -> Address.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Definition pipeline_snapshot_before t count r (state : @lr_snapshot_state nat MustCache) :=
  forall i, (exists cache, lr_snapshot_saved state i = Some cache) <->
    i < count /\ pipeline_issue t i < r /\ r <= pipeline_retire t i.
Definition pipeline_snapshot_issued t count r (state : @lr_snapshot_state nat MustCache) :=
  forall i, (exists cache, lr_snapshot_saved state i = Some cache) <->
    i < count /\ pipeline_issue t i <= r /\ r <= pipeline_retire t i.
Definition pipeline_snapshot_issue_event round : @lr_snapshot_event nat Address :=
  match lr_pipeline_issue_id round with
  | Some i => LRSnapshotIssue i (address i)
  | None => LRSnapshotIdle
  end.

Theorem pipeline_snapshot_empty_before t count cache :
  pipeline_snapshot_before t count 0 (lr_snapshot_empty cache).
Proof.
  intros i. split; [intros [value H]; discriminate|]. intros [_ [H _]]. lia.
Qed.

Lemma pipeline_snapshot_issue_exists p t count r round state :
  pipeline_round_trace p t count -> pipeline_local_emission t count r round ->
  pipeline_snapshot_before t count r state ->
  exists output middle,
    lr_snapshot_step Nat.eq_dec must_access must_join
      (pipeline_snapshot_issue_event round) state = Some (output,middle) /\
    pipeline_snapshot_issued t count r middle.
Proof.
  intros Htrace Hlocal Hbefore. unfold pipeline_snapshot_before in Hbefore. unfold pipeline_snapshot_issue_event.
  destruct (lr_pipeline_issue_id round) as [issued|] eqn:Hissue.
  - destruct (proj1 (pipeline_local_issue _ _ _ _ Hlocal issued) Hissue) as [Hvalid Htime].
    assert (Hfresh : lr_snapshot_saved state issued = None).
    { destruct (lr_snapshot_saved state issued) as [cache|] eqn:Hsaved; [|reflexivity].
      exfalso. assert (Hpresent : exists c, lr_snapshot_saved state issued = Some c) by (exists cache; exact Hsaved).
      apply (proj1 (Hbefore issued)) in Hpresent. lia. }
    pose proof (pipeline_retire_after_issue p t count Htrace issued Hvalid) as Hretire.
    exists (LRFetch (address issued)),
      {| lr_snapshot_cache := must_access (lr_snapshot_cache state) (address issued);
         lr_snapshot_saved := lr_snapshot_write Nat.eq_dec (lr_snapshot_saved state) issued
           (Some (must_access (lr_snapshot_cache state) (address issued))) |}.
    split; [simpl; rewrite Hfresh; reflexivity|].
    intros i. simpl. destruct (Nat.eq_dec i issued) as [->|Hother].
    + rewrite lr_snapshot_write_same. split; [intros _; lia|]. intros _; eexists; reflexivity.
    + rewrite lr_snapshot_write_other by exact Hother. rewrite (Hbefore i).
      split; intros [Hi [HissueTime Hdone]]; repeat split; try lia.
      assert (Hnot : pipeline_issue t i <> r).
      { intros Hsame. pose proof (proj2 (pipeline_local_issue _ _ _ _ Hlocal i) (conj Hi Hsame)). congruence. }
      lia.
  - exists LRFetchIdle, state. split; [reflexivity|].
    intros i. rewrite (Hbefore i). split; intros [Hi [HissueTime Hretire]]; repeat split; try lia.
    assert (Hnot : pipeline_issue t i <> r).
    { intros Heq. pose proof (proj2 (pipeline_local_issue _ _ _ _ Hlocal i) (conj Hi Heq)). congruence. }
    lia.
Qed.

Lemma pipeline_snapshot_retire_exists p t count r round state :
  pipeline_round_trace p t count -> pipeline_local_emission t count r round ->
  pipeline_snapshot_issued t count r state ->
  exists outputs last,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      (map (@LRSnapshotRetire nat Address) (lr_pipeline_retired_ids round)) state = Some (outputs,last) /\
    pipeline_snapshot_before t count (S r) last.
Proof.
  intros Htrace Hlocal Hissued. unfold pipeline_snapshot_issued in Hissued.
  destruct (pipeline_local_retire_shape p t count r round Htrace Hlocal) as [Hnil|[retired Hsingle]].
  - rewrite Hnil. exists [], state. split; [reflexivity|].
    intros i. rewrite (Hissued i). split; intros [Hi [Hissue Hretire]]; repeat split; try lia.
    assert (Hnot : pipeline_retire t i <> r).
    { intros Heq. pose proof (proj2 (pipeline_local_retire _ _ _ _ Hlocal i) (conj Hi Heq)) as Hin.
      rewrite Hnil in Hin. contradiction. }
    lia.
  - assert (Hretired : retired < count /\ pipeline_retire t retired = r).
    { apply (proj1 (pipeline_local_retire _ _ _ _ Hlocal retired)). rewrite Hsingle; simpl; auto. }
    destruct Hretired as [Hvalid Htime].
    pose proof (pipeline_retire_after_issue p t count Htrace retired Hvalid) as Hminimum.
    assert (Hpresent : exists cache, lr_snapshot_saved state retired = Some cache).
    { apply (proj2 (Hissued retired)). lia. }
    destruct Hpresent as [saved Hsaved].
    rewrite Hsingle. exists [LRFetchRetire saved],
      {| lr_snapshot_cache := must_join (lr_snapshot_cache state) saved;
         lr_snapshot_saved := lr_snapshot_write Nat.eq_dec (lr_snapshot_saved state) retired None |}.
    split; [simpl; rewrite Hsaved; reflexivity|].
    intros i. simpl. destruct (Nat.eq_dec i retired) as [->|Hother].
    + rewrite lr_snapshot_write_same. split.
      * intros [cache H]. discriminate.
      * intros [_ [_ H]]. lia.
    + rewrite lr_snapshot_write_other by exact Hother. rewrite (Hissued i).
      split; intros [Hi [Hissue Hretire]]; repeat split; try lia.
      assert (Hnot : pipeline_retire t i <> r).
      { intros Heq. pose proof (proj2 (pipeline_local_retire _ _ _ _ Hlocal i) (conj Hi Heq)) as Hin.
        rewrite Hsingle in Hin. simpl in Hin. intuition congruence. }
      lia.
Qed.

Theorem pipeline_snapshot_round_exists p t count r round state :
  pipeline_round_trace p t count -> pipeline_local_emission t count r round ->
  pipeline_snapshot_before t count r state ->
  exists outputs last,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      (lr_pipeline_round_word address round) state = Some (outputs,last) /\
    pipeline_snapshot_before t count (S r) last.
Proof.
  intros Htrace Hlocal Hbefore.
  destruct (pipeline_snapshot_issue_exists p t count r round state Htrace Hlocal Hbefore)
    as [output [middle [Hstep Hmiddle]]].
  destruct (pipeline_snapshot_retire_exists p t count r round middle Htrace Hlocal Hmiddle)
    as [outputs [last [Hrest Hlast]]].
  exists (output::outputs), last. split; [|exact Hlast].
  change (lr_snapshot_expand Nat.eq_dec must_access must_join
    (pipeline_snapshot_issue_event round :: map (@LRSnapshotRetire nat Address) (lr_pipeline_retired_ids round)) state =
    Some (output::outputs,last)).
  simpl. rewrite Hstep, Hrest. reflexivity.
Qed.

Lemma pipeline_snapshot_expand_append left right state outputs middle outputs' last :
  lr_snapshot_expand Nat.eq_dec must_access must_join left state = Some (outputs,middle) ->
  lr_snapshot_expand Nat.eq_dec must_access must_join right middle = Some (outputs',last) ->
  lr_snapshot_expand Nat.eq_dec must_access must_join (left++right) state = Some (outputs++outputs',last).
Proof.
  revert state outputs. induction left as [|event rest IH]; intros state outputs Hleft Hright; simpl in *.
  - inversion Hleft; subst. exact Hright.
  - destruct (lr_snapshot_step Nat.eq_dec must_access must_join event state) as [[head next]|] eqn:Hstep;
      [|discriminate].
    destruct (lr_snapshot_expand Nat.eq_dec must_access must_join rest next) as [[tail final]|] eqn:Hrest;
      [|discriminate].
    inversion Hleft; subst. rewrite (IH next tail Hrest Hright). reflexivity.
Qed.

Theorem pipeline_snapshot_sequence_exists p t count start length rounds state :
  pipeline_round_trace p t count ->
  Forall2 (pipeline_local_emission t count) (seq start length) rounds ->
  pipeline_snapshot_before t count start state ->
  exists outputs last,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      (lr_pipeline_round_word_list address rounds) state = Some (outputs,last) /\
    pipeline_snapshot_before t count (start+length) last.
Proof.
  intros Htrace. revert start rounds state.
  induction length as [|length IH]; intros start rounds state Hlocal Hbefore.
  - inversion Hlocal; subst. exists [], state. split; [reflexivity|].
    replace (start+0) with start by lia. exact Hbefore.
  - simpl in Hlocal. inversion Hlocal as [|r round times tail Hround Htail]; subst.
    destruct (pipeline_snapshot_round_exists p t count start round state Htrace Hround Hbefore)
      as [outputs [middle [Hfirst Hmiddle]]].
    destruct (IH (S start) tail middle Htail Hmiddle) as [outputs' [last [Hrest Hlast]]].
    exists (outputs++outputs'), last. split.
    + change (lr_snapshot_expand Nat.eq_dec must_access must_join
        (lr_pipeline_round_word address round ++ lr_pipeline_round_word_list address tail) state =
        Some (outputs++outputs',last)).
      eapply pipeline_snapshot_expand_append; eauto.
    + replace (start + S length) with (S start + length) by lia. exact Hlast.
Qed.

Theorem pipeline_emission_snapshots_exist p t count endpoint rounds cache :
  pipeline_round_trace p t count -> pipeline_emission t count endpoint rounds ->
  exists outputs last,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      (lr_pipeline_round_word_list address rounds) (lr_snapshot_empty cache) = Some (outputs,last) /\
    pipeline_snapshot_before t count (S (pipeline_retire t endpoint)) last.
Proof.
  intros Htrace Hemission.
  exact (pipeline_snapshot_sequence_exists p t count 0 (S (pipeline_retire t endpoint))
    rounds (lr_snapshot_empty cache) Htrace Hemission (pipeline_snapshot_empty_before t count cache)).
Qed.
End SnapshotAdmission.

Print Assumptions pipeline_snapshot_round_exists.
Print Assumptions pipeline_snapshot_sequence_exists.
Print Assumptions pipeline_emission_snapshots_exist.
