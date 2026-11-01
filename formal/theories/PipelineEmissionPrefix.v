(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Restrict a completed observation to its actually issued prefix. The same
   locally emitted rounds remain valid, including both events on a tied round.
   No classification of an unobserved future fetch is supplied or inferred.
   This is an adapter for ordinary operational traces; it does not construct
   a schedule from cache classifications or interpret Haskell slot states. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEmission LRPipelineTiming.
Import ListNotations.
Open Scope nat_scope.

Definition pipeline_observed_count count endpoint := Nat.min count (endpoint+3).

Theorem pipeline_observed_count_bounds count endpoint :
  endpoint < count ->
  endpoint < pipeline_observed_count count endpoint /\
  pipeline_observed_count count endpoint <= count /\
  pipeline_observed_count count endpoint <= endpoint+3.
Proof. unfold pipeline_observed_count. intros H. lia. Qed.

Theorem pipeline_observed_trace p t count endpoint :
  pipeline_round_trace p t count ->
  pipeline_round_trace p t (pipeline_observed_count count endpoint).
Proof.
  intros H. apply lr_pipeline_trace_prefix with (count:=count); [exact H|].
  unfold pipeline_observed_count. apply Nat.le_min_l.
Qed.

Lemma pipeline_issued_before_endpoint_in_prefix p t count endpoint r i :
  pipeline_round_trace p t count -> endpoint<count -> r<=pipeline_retire t endpoint ->
  i<count -> pipeline_issue t i=r -> i<pipeline_observed_count count endpoint.
Proof.
  intros Htrace Hend Hr Hi Hissue.
  pose proof (proj1 (pipeline_issued_at_retirement p t count Htrace endpoint i Hend Hi)
    ltac:(lia)) as Hprefix.
  unfold pipeline_observed_count. lia.
Qed.
Lemma pipeline_retired_before_endpoint_in_prefix p t count endpoint r i :
  pipeline_round_trace p t count -> endpoint<count -> r<=pipeline_retire t endpoint ->
  i<count -> pipeline_retire t i=r -> i<pipeline_observed_count count endpoint.
Proof.
  intros Htrace Hend Hr Hi Hretire.
  assert (Hindex : i<=endpoint).
  { destruct (le_dec i endpoint); [assumption|].
    pose proof (pipeline_retire_strict p t count Htrace endpoint i ltac:(lia) Hi). lia. }
  unfold pipeline_observed_count. lia.
Qed.

Theorem pipeline_local_emission_restrict p t count endpoint r round :
  pipeline_round_trace p t count -> endpoint<count -> r<=pipeline_retire t endpoint ->
  pipeline_local_emission t count r round ->
  pipeline_local_emission t (pipeline_observed_count count endpoint) r round.
Proof.
  intros Htrace Hend Hr Hlocal. constructor.
  - intros i. rewrite (pipeline_local_issue _ _ _ _ Hlocal i). split.
    + intros [Hi Hissue]. split; [|exact Hissue].
      eapply pipeline_issued_before_endpoint_in_prefix; eauto.
    + unfold pipeline_observed_count. intros [Hi Hissue]. split; [lia|exact Hissue].
  - intros i. rewrite (pipeline_local_retire _ _ _ _ Hlocal i). split.
    + intros [Hi Hretire]. split; [|exact Hretire].
      eapply pipeline_retired_before_endpoint_in_prefix; eauto.
    + unfold pipeline_observed_count. intros [Hi Hretire]. split; [lia|exact Hretire].
  - exact (pipeline_local_retire_unique _ _ _ _ Hlocal).
Qed.

Lemma pipeline_emission_sequence_restrict p t count endpoint times rounds :
  pipeline_round_trace p t count -> endpoint<count ->
  Forall (fun r=>r<=pipeline_retire t endpoint) times ->
  Forall2 (pipeline_local_emission t count) times rounds ->
  Forall2 (pipeline_local_emission t (pipeline_observed_count count endpoint)) times rounds.
Proof.
  intros Htrace Hend Htimes Hemission. induction Hemission; [constructor|].
  inversion Htimes; subst. constructor.
  - eapply pipeline_local_emission_restrict; eauto.
  - apply IHHemission; assumption.
Qed.

Theorem pipeline_emission_restrict p t count endpoint rounds :
  pipeline_round_trace p t count -> endpoint<count -> pipeline_emission t count endpoint rounds ->
  pipeline_emission t (pipeline_observed_count count endpoint) endpoint rounds.
Proof.
  intros Htrace Hend Hemission. eapply pipeline_emission_sequence_restrict; eauto.
  apply Forall_forall. intros r Hr. apply in_seq in Hr. lia.
Qed.

Theorem pipeline_completed_word_restrict p t count endpoint :
  pipeline_round_trace p t count -> endpoint<count ->
  pipeline_completed_word t count endpoint =
  pipeline_completed_word t (pipeline_observed_count count endpoint) endpoint.
Proof.
  intros Htrace Hend.
  pose proof (pipeline_emit_sound p t count endpoint Htrace) as Hemission.
  pose proof (pipeline_emission_restrict p t count endpoint _ Htrace Hend Hemission) as Hrestricted.
  rewrite <- (pipeline_emitted_word_is_completed p t count endpoint _ Htrace Hemission).
  apply pipeline_emitted_word_is_completed with (p:=p); [apply pipeline_observed_trace, Htrace|exact Hrestricted].
Qed.

Theorem pipeline_emit_word_restrict p t count endpoint :
  pipeline_round_trace p t count -> endpoint<count ->
  pipeline_emitted_word (pipeline_emit t count endpoint) =
  pipeline_emitted_word (pipeline_emit t (pipeline_observed_count count endpoint) endpoint).
Proof.
  intros Htrace Hend.
  rewrite (pipeline_emitted_word_is_completed p t count endpoint _ Htrace
    (pipeline_emit_sound p t count endpoint Htrace)).
  rewrite (pipeline_emitted_word_is_completed p t (pipeline_observed_count count endpoint) endpoint _
    (pipeline_observed_trace p t count endpoint Htrace)
    (pipeline_emit_sound p t (pipeline_observed_count count endpoint) endpoint
      (pipeline_observed_trace p t count endpoint Htrace))).
  apply pipeline_completed_word_restrict with (p:=p); assumption.
Qed.

Print Assumptions pipeline_local_emission_restrict.
Print Assumptions pipeline_emission_restrict.
Print Assumptions pipeline_completed_word_restrict.
Print Assumptions pipeline_emit_word_restrict.
