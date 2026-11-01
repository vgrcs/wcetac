(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Local round emission contains the selected retiring occurrence and its
   available fetch-ahead prefix. Snapshot expansion preserves each issue.
   Consequently the independently computed cache hit lists cover the selected
   endpoint; callers need not supply their length as classification evidence.
   This module assumes a successful snapshot expansion. It does not establish
   snapshot admission, schedule existence or request completion. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEmission
  LRPipelineTiming LRFetchSemantics LRFetchAlignment LRFetchSnapshots LRFetchClassification.
Import ListNotations.

Definition lr_observed_fetch_count {Address MustCache}
    (events : list (@lr_fetch_event Address MustCache)) :=
  length (filter (fun event => match event with LRFetch _ => true | _ => false end) events).
Fixpoint lr_observed_snapshot_ids {Address} (events : list (@lr_snapshot_event nat Address)) :=
  match events with
  | [] => []
  | LRSnapshotIssue occurrence _ :: rest => occurrence :: lr_observed_snapshot_ids rest
  | _ :: rest => lr_observed_snapshot_ids rest
  end.
Lemma lr_observed_actual_hits_length {Address ConcreteCache MustCache}
    hit access concrete (events : list (@lr_fetch_event Address MustCache)) :
  length (lr_fetch_actual_hits (ConcreteCache:=ConcreteCache) hit access concrete events) =
    lr_observed_fetch_count events.
Proof.
  revert concrete. induction events as [|event rest IH]; intros concrete; [reflexivity|].
  destruct event; simpl; unfold lr_observed_fetch_count in *; simpl; now rewrite IH.
Qed.
Lemma lr_observed_must_hits_length {Address MustCache}
    hit access join must (events : list (@lr_fetch_event Address MustCache)) :
  length (lr_fetch_must_hits hit access join must events) = lr_observed_fetch_count events.
Proof.
  revert must. induction events as [|event rest IH]; intros must; [reflexivity|].
  destruct event; simpl; unfold lr_observed_fetch_count in *; simpl; now rewrite IH.
Qed.
Lemma lr_observed_snapshot_ids_erase {Address} (events : list (@lr_snapshot_event nat Address)) :
  lr_observed_snapshot_ids (lr_snapshot_resource_word events) = lr_observed_snapshot_ids events.
Proof. induction events as [|event rest IH]; [reflexivity|]. destruct event; simpl; now rewrite IH. Qed.
Lemma lr_observed_tag_ids {Address} (address : nat -> Address) events :
  lr_observed_snapshot_ids (map (lr_pipeline_tag address) events) = pipeline_fetch_ids events.
Proof. induction events as [|event rest IH]; [reflexivity|]. destruct event; simpl; now rewrite IH. Qed.
Lemma lr_observed_round_issue_ids {Address} (address : nat -> Address) rounds :
  lr_observed_snapshot_ids (lr_pipeline_round_word_list address rounds) = pipeline_emitted_fetch_ids rounds.
Proof.
  rewrite <- lr_observed_snapshot_ids_erase, pipeline_emission_snapshot_observations.
  apply lr_observed_tag_ids.
Qed.

Section ExpansionCoverage.
Context {Address MustCache : Type}.
Variable address : nat -> Address.
Variable must_access : MustCache -> Address -> MustCache.
Variable must_join : MustCache -> MustCache -> MustCache.

Lemma lr_observed_expansion_fetch_count tags initial events last :
  lr_snapshot_expand Nat.eq_dec must_access must_join tags initial = Some (events,last) ->
  lr_observed_fetch_count events = length (lr_observed_snapshot_ids tags).
Proof.
  revert initial events last. induction tags as [|tag rest IH]; intros initial events last Hexpand.
  - inversion Hexpand; reflexivity.
  - destruct tag; simpl in Hexpand.
    + destruct (lr_snapshot_saved initial occurrence); [discriminate|].
      destruct (lr_snapshot_expand Nat.eq_dec must_access must_join rest _) as [[tail final]|] eqn:Hrest;
        [|discriminate]. inversion Hexpand; subst.
      change (S (lr_observed_fetch_count tail) = S (length (lr_observed_snapshot_ids rest))).
      now rewrite (IH _ _ _ Hrest).
    + destruct (lr_snapshot_expand Nat.eq_dec must_access must_join rest initial)
        as [[tail final]|] eqn:Hrest; [|discriminate]. inversion Hexpand; subst.
      exact (IH _ _ _ Hrest).
    + destruct (lr_snapshot_saved initial occurrence); [|discriminate].
      destruct (lr_snapshot_expand Nat.eq_dec must_access must_join rest _) as [[tail final]|] eqn:Hrest;
        [|discriminate]. inversion Hexpand; subst. exact (IH _ _ _ Hrest).
    + destruct (lr_snapshot_saved initial occurrence); [|discriminate].
      destruct (lr_snapshot_expand Nat.eq_dec must_access must_join rest _) as [[tail final]|] eqn:Hrest;
        [|discriminate]. inversion Hexpand; subst. exact (IH _ _ _ Hrest).
Qed.

Lemma lr_observed_expansion_issue_count rounds initial events last :
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address rounds) initial = Some (events,last) ->
  lr_observed_fetch_count events = length (pipeline_emitted_fetch_ids rounds).
Proof.
  intros Hexpand. rewrite (lr_observed_expansion_fetch_count _ _ _ _ Hexpand), lr_observed_round_issue_ids.
  reflexivity.
Qed.

Theorem lr_observed_actual_endpoint_covered {ConcreteCache}
    (concrete_hit : ConcreteCache -> Address -> bool)
    (concrete_access : ConcreteCache -> Address -> ConcreteCache)
    p t count endpoint rounds initial events last concrete :
  pipeline_round_trace p t count -> endpoint < count -> pipeline_emission t count endpoint rounds ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address rounds) initial = Some (events,last) ->
  endpoint < length (lr_fetch_actual_hits concrete_hit concrete_access concrete events).
Proof.
  intros Htrace Hend Hemit Hexpand. rewrite lr_observed_actual_hits_length.
  rewrite (lr_observed_expansion_issue_count _ _ _ _ Hexpand).
  exact (proj2 (pipeline_emitted_fetch_count p t count endpoint rounds Htrace Hend Hemit)).
Qed.
Theorem lr_observed_must_endpoint_covered must_hit
    p t count endpoint rounds initial events last must :
  pipeline_round_trace p t count -> endpoint < count -> pipeline_emission t count endpoint rounds ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address rounds) initial = Some (events,last) ->
  endpoint < length (lr_fetch_must_hits must_hit must_access must_join must events).
Proof.
  intros Htrace Hend Hemit Hexpand. rewrite lr_observed_must_hits_length.
  rewrite (lr_observed_expansion_issue_count _ _ _ _ Hexpand).
  exact (proj2 (pipeline_emitted_fetch_count p t count endpoint rounds Htrace Hend Hemit)).
Qed.

Theorem lr_observed_actual_ids_match {ConcreteCache}
    (concrete_hit : ConcreteCache -> Address -> bool)
    (concrete_access : ConcreteCache -> Address -> ConcreteCache)
    theta rho requestSize labels before after p t count endpoint rounds initial last :
  pipeline_round_trace p t count -> endpoint < count -> pipeline_emission t count endpoint rounds ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address rounds) initial = Some (lr_classified_erase_list labels,last) ->
  lr_classified_actual_run concrete_hit concrete_access theta rho requestSize 0 labels before after ->
  lr_classified_ids labels = pipeline_emitted_fetch_ids rounds.
Proof.
  intros Htrace Hend Hemit Hexpand Hrun.
  rewrite (lr_classified_actual_ids concrete_hit concrete_access _ _ _ _ _ _ _ Hrun).
  rewrite (lr_classified_actual_hits concrete_hit concrete_access _ _ _ _ _ _ _ Hrun), length_map,
    lr_observed_actual_hits_length, (lr_observed_expansion_issue_count _ _ _ _ Hexpand).
  rewrite (pipeline_emitted_fetch_ids_exact p t count endpoint rounds Htrace Hend Hemit), length_seq.
  reflexivity.
Qed.
Theorem lr_observed_must_ids_match must_hit charge labels before after p t count endpoint rounds initial last :
  pipeline_round_trace p t count -> endpoint < count -> pipeline_emission t count endpoint rounds ->
  lr_snapshot_expand Nat.eq_dec must_access must_join
    (lr_pipeline_round_word_list address rounds) initial = Some (lr_classified_erase_list labels,last) ->
  lr_classified_must_run must_hit must_access must_join charge 0 labels before after ->
  lr_classified_ids labels = pipeline_emitted_fetch_ids rounds.
Proof.
  intros Htrace Hend Hemit Hexpand Hrun.
  rewrite (lr_classified_must_ids must_hit must_access must_join _ _ _ _ _ Hrun).
  rewrite (lr_classified_must_hits must_hit must_access must_join _ _ _ _ _ Hrun), length_map,
    lr_observed_must_hits_length, (lr_observed_expansion_issue_count _ _ _ _ Hexpand).
  rewrite (pipeline_emitted_fetch_ids_exact p t count endpoint rounds Htrace Hend Hemit), length_seq.
  reflexivity.
Qed.
End ExpansionCoverage.

Print Assumptions lr_observed_actual_endpoint_covered.
Print Assumptions lr_observed_must_endpoint_covered.
Print Assumptions lr_observed_actual_ids_match.
Print Assumptions lr_observed_must_ids_match.
