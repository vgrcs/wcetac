(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Control observations consist of the ordinary prefix ending at the previous
   retirement, gated idle rounds, and selected retirement synchronization.
   The timing-indexed suffix is an observation specification. Correspondence
   with an operational control driver must be established separately. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEmission
  PipelineSnapshotAdmission LRPipelineTiming LRFetchSemantics LRFetchAlignment
  LRFetchSnapshots LRControlSnapshots.
Import ListNotations.

Section Words.
Context {Address : Type}.
Variable address : nat -> Address.
Definition lr_control_prefix selected rounds : list (@lr_snapshot_event nat Address) :=
  match selected with
  | 0 => [LRSnapshotIssue 0 (address 0)]
  | S _ => lr_pipeline_round_word_list address rounds
  end.
Definition lr_control_suffix_rounds t selected :=
  match selected with 0 => pipeline_retire t 0
  | S previous => pipeline_retire t selected - pipeline_retire t previous end.
Definition lr_control_prefix_coherent t count selected rounds : Prop :=
  selected < count /\ match selected with
  | 0 => rounds = []
  | S previous => lr_pipeline_coherent address t count previous rounds end.
Definition lr_control_raw_word t selected rounds :=
  lr_control_prefix selected rounds ++
  repeat LRSnapshotIdle (lr_control_suffix_rounds t selected) ++
  [LRSnapshotControl selected].

Theorem lr_control_prefix_common_word p t q u count selected actual calculated :
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  lr_control_prefix_coherent t count selected actual ->
  lr_control_prefix_coherent u count selected calculated ->
  lr_snapshot_resource_word (lr_control_prefix selected actual) =
  lr_snapshot_resource_word (lr_control_prefix selected calculated).
Proof.
  intros Ht Hu [Ha Hactual] [Hc Hcalculated]. destruct selected; simpl; [reflexivity|].
  exact (lr_pipeline_coherent_common_word address p t q u count selected actual calculated Ht Hu Hactual Hcalculated).
Qed.
Lemma lr_control_snapshot_idle_count n :
  @lr_snapshot_round_count nat Address (repeat LRSnapshotIdle n) = n.
Proof. induction n; simpl; auto. Qed.
Lemma lr_control_snapshot_resource_append left right :
  @lr_snapshot_resource_word nat Address (left ++ right) =
  lr_snapshot_resource_word left ++ lr_snapshot_resource_word right.
Proof. induction left as [|event rest IH]; simpl; auto. destruct event; simpl; now rewrite IH. Qed.
Lemma lr_control_snapshot_idle_word n :
  @lr_snapshot_resource_word nat Address (repeat LRSnapshotIdle n) = [].
Proof. induction n; simpl; auto. Qed.
Theorem lr_control_raw_common_word p t q u count selected actual calculated :
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  lr_control_prefix_coherent t count selected actual ->
  lr_control_prefix_coherent u count selected calculated ->
  lr_snapshot_resource_word (lr_control_raw_word t selected actual) =
  lr_snapshot_resource_word (lr_control_raw_word u selected calculated).
Proof.
  intros Ht Hu Ha Hc. unfold lr_control_raw_word.
  rewrite !lr_control_snapshot_resource_append, !lr_control_snapshot_idle_word. simpl.
  rewrite (lr_control_prefix_common_word p t q u count selected actual calculated Ht Hu Ha Hc).
  reflexivity.
Qed.
Theorem lr_control_raw_round_count p t count selected rounds :
  pipeline_round_trace p t count -> lr_control_prefix_coherent t count selected rounds ->
  lr_snapshot_round_count (lr_control_raw_word t selected rounds) = S (pipeline_retire t selected).
Proof.
  intros Htrace [Hselected Hcoherent]. unfold lr_control_raw_word.
  rewrite !lr_pipeline_snapshot_count_append, lr_control_snapshot_idle_count.
  destruct selected as [|previous]; simpl; [lia|].
  rewrite lr_pipeline_count_rounds.
  rewrite (lr_pipeline_coherent_rounds address t count previous rounds Hcoherent).
  pose proof (pipeline_retire_strict p t count Htrace previous (S previous) ltac:(lia) Hselected). lia.
Qed.
End Words.

Section Expansion.
Context {Address MustCache : Type}.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.
Variable address : nat -> Address.

Definition lr_control_expand t selected rounds (initial : @lr_snapshot_state nat MustCache) :=
  match lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_control_prefix address selected rounds) initial with
  | None => None
  | Some (prefix,last) =>
      match lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
        (lr_control_discard selected last) with
      | None => None
      | Some (event,final) => Some
        (prefix ++ repeat LRFetchIdle (lr_control_suffix_rounds t selected) ++ [event],final)
      end
  end.

Theorem lr_control_expand_result t selected rounds initial events final :
  lr_control_expand t selected rounds initial = Some (events,final) ->
  exists prefix last saved,
    lr_snapshot_expand Nat.eq_dec must_access must_join
      (lr_control_prefix address selected rounds) initial = Some (prefix,last) /\
    lr_snapshot_saved last selected = Some saved /\
    events = prefix ++ repeat LRFetchIdle (lr_control_suffix_rounds t selected) ++ [LRFetchControl saved] /\
    lr_snapshot_cache final = must_join (lr_snapshot_cache last) saved /\
    lr_snapshot_table_empty final.
Proof.
  unfold lr_control_expand.
  destruct (lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_control_prefix address selected rounds) initial) as [[prefix last]|] eqn:Hprefix; [|discriminate].
  destruct (lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
    (lr_control_discard selected last)) as [[event ending]|] eqn:Hstep; [|discriminate].
  intros H. inversion H; subst.
  destruct (lr_control_discard_retire_result must_access must_join _ _ _ _ Hstep)
    as [saved [Hsaved [-> [Hcache Hempty]]]].
  exists prefix,last,saved. repeat split; assumption || reflexivity.
Qed.
Lemma lr_control_fetch_idle_word n :
  @lr_fetch_resource_word Address MustCache (repeat LRFetchIdle n) = [].
Proof. induction n; simpl; auto. Qed.
Lemma lr_control_fetch_round_append left right :
  @lr_fetch_round_count Address MustCache (left ++ right) =
    lr_fetch_round_count left + lr_fetch_round_count right.
Proof. induction left as [|event rest IH]; simpl; auto. destruct event; simpl; now rewrite IH. Qed.
Lemma lr_control_fetch_idle_count n :
  @lr_fetch_round_count Address MustCache (repeat LRFetchIdle n) = n.
Proof. induction n; simpl; auto. Qed.

Theorem lr_control_expanded_word p t q u count selected actual calculated initial
    actualEvents actualLast calculatedEvents calculatedLast :
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  lr_control_prefix_coherent address t count selected actual ->
  lr_control_prefix_coherent address u count selected calculated ->
  lr_control_expand t selected actual initial = Some (actualEvents,actualLast) ->
  lr_control_expand u selected calculated initial = Some (calculatedEvents,calculatedLast) ->
  lr_fetch_resource_word actualEvents = lr_fetch_resource_word calculatedEvents /\
  actualLast = calculatedLast.
Proof.
  intros Ht Hu Ha Hc. unfold lr_control_expand.
  destruct (lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_control_prefix address selected actual) initial) as [[aEvents aLast]|] eqn:Hea; [|discriminate].
  destruct (lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_control_prefix address selected calculated) initial) as [[cEvents cLast]|] eqn:Hec; [|discriminate].
  destruct (lr_snapshot_common_word_expansion Nat.eq_dec must_access must_join _ _ _ _ _ _ _
    (lr_control_prefix_common_word address p t q u count selected actual calculated Ht Hu Ha Hc) Hea Hec)
    as [Hword Hlast]. subst cLast.
  destruct (lr_snapshot_step Nat.eq_dec must_access must_join (LRSnapshotControl selected)
    (lr_control_discard selected aLast)) as [[event final]|] eqn:Hstep; [|discriminate].
  intros He1 He2. inversion He1; inversion He2; subst. split; [|reflexivity].
  rewrite !lr_fetch_resource_word_append, !lr_control_fetch_idle_word. simpl. now rewrite Hword.
Qed.

Theorem lr_control_expanded_rounds p t count selected rounds initial events final :
  pipeline_round_trace p t count -> lr_control_prefix_coherent address t count selected rounds ->
  lr_control_expand t selected rounds initial = Some (events,final) ->
  lr_fetch_round_count events = S (pipeline_retire t selected).
Proof.
  intros Htrace Hcoherent Hexpand.
  destruct (lr_control_expand_result _ _ _ _ _ _ Hexpand)
    as [prefix [last [saved [Hprefix [Hsaved [-> [Hcache Hempty]]]]]]].
  rewrite !lr_control_fetch_round_append, lr_control_fetch_idle_count. simpl.
  rewrite (lr_snapshot_expanded_round_count Nat.eq_dec must_access must_join _ _ _ _ Hprefix).
  pose proof (lr_control_raw_round_count address p t count selected rounds Htrace Hcoherent) as Hcount.
  unfold lr_control_raw_word in Hcount.
  rewrite !lr_pipeline_snapshot_count_append, lr_control_snapshot_idle_count in Hcount. exact Hcount.
Qed.

Lemma lr_control_cache_fold_append cache left right :
  lr_fetch_cache_fold must_access must_join cache (left ++ right) =
  lr_fetch_cache_fold must_access must_join
    (lr_fetch_cache_fold must_access must_join cache left) right.
Proof.
  revert cache. induction left as [|event rest IH]; intros cache; simpl; [reflexivity|].
  destruct event; simpl; apply IH.
Qed.
Lemma lr_control_cache_fold_idle_prefix n cache rest :
  lr_fetch_cache_fold must_access must_join cache (repeat LRFetchIdle n ++ rest) =
  lr_fetch_cache_fold must_access must_join cache rest.
Proof. induction n; simpl; auto. Qed.
Theorem lr_control_expanded_cache t selected rounds initial events final :
  lr_control_expand t selected rounds initial = Some (events,final) ->
  lr_fetch_cache_fold must_access must_join (lr_snapshot_cache initial) events =
    lr_snapshot_cache final.
Proof.
  intros Hexpand. destruct (lr_control_expand_result _ _ _ _ _ _ Hexpand)
    as [prefix [last [saved [Hprefix [Hsaved [-> [Hcache Hempty]]]]]]].
  rewrite lr_control_cache_fold_append, lr_control_cache_fold_idle_prefix.
  rewrite (lr_snapshot_expanded_cache Nat.eq_dec must_access must_join _ _ _ _ Hprefix).
  simpl. symmetry. exact Hcache.
Qed.

Theorem lr_control_expand_from_saved t selected rounds initial prefix last saved :
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_control_prefix address selected rounds) initial = Some (prefix,last) ->
  lr_snapshot_saved last selected = Some saved ->
  exists events final, lr_control_expand t selected rounds initial = Some (events,final) /\
    lr_snapshot_table_empty final.
Proof.
  intros Hprefix Hsaved.
  destruct (lr_control_discard_retire must_access must_join _ _ _ Hsaved) as [final [Hstep [Hcache Hempty]]].
  unfold lr_control_expand. rewrite Hprefix,Hstep. eexists _,final. split; [reflexivity|assumption].
Qed.

Theorem lr_control_initial_expand_exists t cache :
  exists events final, lr_control_expand t 0 [] (lr_snapshot_empty cache) = Some (events,final) /\
    lr_snapshot_table_empty final.
Proof.
  eapply lr_control_expand_from_saved with
    (prefix := [LRFetch (address 0)])
    (last := {| lr_snapshot_cache := must_access cache (address 0);
      lr_snapshot_saved := lr_snapshot_write Nat.eq_dec (fun _ => None) 0 (Some (must_access cache (address 0))) |})
    (saved := must_access cache (address 0)).
  - reflexivity.
  - simpl. apply lr_snapshot_write_same.
Qed.

Theorem lr_control_emitted_expand_exists p t count previous rounds cache :
  pipeline_round_trace p t count -> S previous < count ->
  pipeline_emission t count previous rounds ->
  exists events final, lr_control_expand t (S previous) rounds (lr_snapshot_empty cache) = Some (events,final) /\
    lr_snapshot_table_empty final.
Proof.
  intros Htrace Hselected Hemission.
  destruct (pipeline_emission_snapshots_exist address must_access must_join p t count previous rounds cache Htrace Hemission)
    as [prefix [last [Hprefix Hsupport]]].
  assert (Hlive : exists saved, lr_snapshot_saved last (S previous) = Some saved).
  { apply (proj2 (Hsupport (S previous))).
    pose proof (pipeline_one_younger_before_retirement p t count Htrace previous Hselected).
    pose proof (pipeline_retire_strict p t count Htrace previous (S previous) ltac:(lia) Hselected).
    repeat split; lia. }
  destruct Hlive as [saved Hsaved]. eapply lr_control_expand_from_saved; eauto.
Qed.
End Expansion.
Print Assumptions lr_control_expanded_word.
Print Assumptions lr_control_expanded_rounds.
Print Assumptions lr_control_emitted_expand_exists.
Print Assumptions lr_control_expanded_cache.
