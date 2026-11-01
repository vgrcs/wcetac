(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Control completion is a projection of an ordinary operational schedule.
   Selecting the final occurrence suppresses younger issues and discards their
   tasks, without introducing a predecessor in that occurrence's guards. The
   phase at selection is derived below, not chosen by a timing certificate.

   A finite ordinary extension supplies the issue/decode guards through the
   selected occurrence. This is not yet a source-level correspondence theorem:
   reachable Haskell slot/resource masks and the first selection round must
   realize this projection. In particular, arbitrary serialized tasks are not
   admitted here. Logical rounds are not instruction latency constants. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineControlTasks.
Import ListNotations.
Open Scope nat_scope.

Lemma pipeline_control_previous_retirements_prefix t u b :
  (forall j, j < b -> pipeline_retire t j = pipeline_retire u j) ->
  pipeline_previous_retirements t b = pipeline_previous_retirements u b.
Proof.
  induction b; intros H; simpl; [reflexivity|].
  rewrite H by lia. rewrite IHb by (intros; apply H; lia). reflexivity.
Qed.

Lemma pipeline_control_forallb_ext_in {A : Type} (f g : A -> bool) xs :
  (forall x, In x xs -> f x = g x) -> forallb f xs = forallb g xs.
Proof.
  induction xs as [|x xs IH]; intros H; simpl; [reflexivity|].
  rewrite H by (simpl; auto). rewrite IH by (intros; apply H; simpl; auto).
  reflexivity.
Qed.

(* No program or schedule entry with index greater than b is read by its
   issue/decode guards. This says nothing about a raw vector arbitration
   implementation until its reachable states realize these guards. *)
Theorem pipeline_control_guard_locality p q t u b :
  (forall j, j <= b -> pipeline_fetch_extra p j = pipeline_fetch_extra q j /\
    pipeline_resources p j = pipeline_resources q j) ->
  (forall j, j <= b -> pipeline_issue t j = pipeline_issue u j /\
    pipeline_decode t j = pipeline_decode u j /\ pipeline_retire t j = pipeline_retire u j) ->
  forall r, pipeline_issue_enabled t b r = pipeline_issue_enabled u b r /\
    pipeline_decode_enabled p t b r = pipeline_decode_enabled q u b r.
Proof.
  intros Hp Ht r.
  assert (Hready : forall j, j <= b -> pipeline_fetch_ready p t j = pipeline_fetch_ready q u j).
  { intros j Hj. unfold pipeline_fetch_ready, pipeline_extra.
    rewrite (proj1 (Hp j Hj)), (proj1 (Ht j Hj)). reflexivity. }
  assert (Hconflict : forall j, j <= b -> pipeline_conflict p j b = pipeline_conflict q j b).
  { intros j Hj. unfold pipeline_conflict.
    rewrite (proj2 (Hp j Hj)), (proj2 (Hp b ltac:(lia))). reflexivity. }
  split.
  - unfold pipeline_issue_enabled.
    rewrite (pipeline_control_previous_retirements_prefix t u b) by
      (intros j Hj; exact (proj2 (proj2 (Ht j ltac:(lia))))).
    unfold pipeline_port_ready. destruct b; [reflexivity|].
    rewrite (proj1 (Ht b ltac:(lia))). reflexivity.
  - unfold pipeline_decode_enabled. rewrite Hready by lia.
    assert (Holder : pipeline_older_decode_clear p t b r = pipeline_older_decode_clear q u b r).
    { unfold pipeline_older_decode_clear. apply pipeline_control_forallb_ext_in.
      intros j Hj. apply in_seq in Hj. rewrite Hready by lia.
      rewrite (proj1 (proj2 (Ht j ltac:(lia)))). reflexivity. }
    assert (Hfree : pipeline_reservations_free p t b r = pipeline_reservations_free q u b r).
    { unfold pipeline_reservations_free. apply pipeline_control_forallb_ext_in.
      intros j Hj. apply in_seq in Hj. rewrite Hconflict by lia.
      destruct (Ht j ltac:(lia)) as [_ [Hd Hw]]. now rewrite Hd,Hw. }
    now rewrite Holder,Hfree.
Qed.

Theorem pipeline_control_fetch_ready_at_selection p t count previous :
  pipeline_round_trace p t count -> S previous < count ->
  pipeline_fetch_ready p t (S previous) <= S (pipeline_retire t previous).
Proof.
  intros Htrace Hbound.
  pose proof (pipeline_one_younger_before_retirement p t count Htrace previous Hbound).
  pose proof (pipeline_extra_bounds p (S previous)). unfold pipeline_fetch_ready. lia.
Qed.

Theorem pipeline_control_older_released_at_selection p t count previous :
  pipeline_round_trace p t count -> S previous < count ->
  forall j, j < S previous -> pipeline_retire t j < S (pipeline_retire t previous).
Proof.
  intros Htrace Hbound j Hj. destruct (Nat.eq_dec j previous) as [->|Hneq]; [lia|].
  pose proof (pipeline_retire_strict p t count Htrace j previous ltac:(lia) ltac:(lia)). lia.
Qed.

Theorem pipeline_control_decode_by_selection p t count previous :
  pipeline_round_trace p t count -> S previous < count ->
  pipeline_decode t (S previous) <= S (pipeline_retire t previous).
Proof.
  intros Htrace Hbound. rewrite (pipeline_decode_recurrence p t count Htrace (S previous) Hbound).
  apply Nat.max_lub.
  - eapply pipeline_control_fetch_ready_at_selection; eauto.
  - apply Nat.max_lub.
    + unfold pipeline_previous_decode.
      pose proof (pipeline_retire_recurrence p t count Htrace previous ltac:(lia)). lia.
    + apply pipeline_dependency_release_le. intros j Hj _.
      eapply pipeline_control_older_released_at_selection; eauto.
Qed.

Theorem pipeline_control_selection_window p t count previous :
  pipeline_round_trace p t count -> S previous < count ->
  pipeline_retire t previous < pipeline_retire t (S previous) /\
  pipeline_decode t (S previous) <= S (pipeline_retire t previous) /\
  pipeline_retire t (S previous) <= pipeline_retire t previous + 3.
Proof.
  intros Htrace Hbound.
  pose proof (pipeline_retire_strict p t count Htrace previous (S previous) ltac:(lia) Hbound).
  pose proof (pipeline_control_decode_by_selection p t count previous Htrace Hbound).
  pose proof (pipeline_retire_recurrence p t count Htrace (S previous) Hbound).
  repeat split; lia.
Qed.

(* For the first occurrence, the drain starts immediately after its issue.
   For a later occurrence, it starts immediately after the preceding ordinary
   retirement. Its possible phases are DI/EX/MEM; it cannot still need FI.
   The first selected update has not been silently removed from this count. *)
Definition pipeline_control_stage p t b :=
  match b with
  | 0 => if pipeline_fetch_extra p 0 then ControlFI else ControlDI
  | S previous =>
    if pipeline_decode t b <=? pipeline_retire t previous
    then if S (pipeline_decode t b) <=? pipeline_retire t previous then ControlMEM else ControlEX
    else ControlDI
  end.
Definition pipeline_control_base t b :=
  match b with 0 => 1 | S previous => S (pipeline_retire t previous) end.
Definition pipeline_control_total p t b :=
  pipeline_control_base t b + control_stage_rank (pipeline_control_stage p t b).

Theorem pipeline_control_initial_timing p t count :
  pipeline_round_trace p t count -> 0 < count ->
  pipeline_issue t 0 = 0 /\ pipeline_decode t 0 = 1 + pipeline_extra p 0 /\
  pipeline_retire t 0 = 3 + pipeline_extra p 0.
Proof.
  intros Htrace Hbound.
  pose proof (pipeline_issue_recurrence p t count Htrace 0 Hbound) as Hi. simpl in Hi.
  pose proof (pipeline_decode_recurrence p t count Htrace 0 Hbound) as Hd.
  unfold pipeline_fetch_ready, pipeline_previous_decode, pipeline_dependency_release,
    pipeline_maximum in Hd. simpl in Hd. rewrite Hi in Hd.
  pose proof (pipeline_retire_recurrence p t count Htrace 0 Hbound).
  repeat split; lia.
Qed.

Theorem pipeline_control_later_phase p t count previous :
  pipeline_round_trace p t count -> S previous < count ->
  match pipeline_control_stage p t (S previous) with
  | ControlFI => False
  | ControlDI => pipeline_decode t (S previous) = S (pipeline_retire t previous)
  | ControlEX => pipeline_decode t (S previous) = pipeline_retire t previous
  | ControlMEM => S (pipeline_decode t (S previous)) = pipeline_retire t previous
  end.
Proof.
  intros Htrace Hbound.
  destruct (pipeline_control_selection_window p t count previous Htrace Hbound) as [Hafter [Hdecode Hend]].
  pose proof (pipeline_retire_recurrence p t count Htrace (S previous) Hbound).
  unfold pipeline_control_stage.
  destruct (pipeline_decode t (S previous) <=? pipeline_retire t previous) eqn:Hd.
  - apply Nat.leb_le in Hd.
    destruct (S (pipeline_decode t (S previous)) <=? pipeline_retire t previous) eqn:He.
    + apply Nat.leb_le in He. lia.
    + apply Nat.leb_gt in He. lia.
  - apply Nat.leb_gt in Hd. lia.
Qed.

Theorem pipeline_control_total_rounds p t count b :
  pipeline_round_trace p t count -> b < count ->
  pipeline_control_total p t b = S (pipeline_retire t b).
Proof.
  intros Htrace Hbound. unfold pipeline_control_total.
  destruct b as [|previous].
  - destruct (pipeline_control_initial_timing p t count Htrace Hbound) as [_ [_ Hw]].
    unfold pipeline_control_base, pipeline_control_stage, pipeline_extra in *.
    destruct (pipeline_fetch_extra p 0); simpl in *; lia.
  - pose proof (pipeline_control_later_phase p t count previous Htrace Hbound) as Hphase.
    pose proof (pipeline_retire_recurrence p t count Htrace (S previous) Hbound) as Hw.
    unfold pipeline_control_base.
    destruct (pipeline_control_stage p t (S previous)); simpl in *; lia.
Qed.

(* The metadata driver supplies genuine unit transitions and stops on Done.
   Its rank is connected to the derived scheduler phase, rather than assumed
   to bound elapsed model time. A source adapter must justify moving the first
   selection flush across its selected update before using this ideal drain. *)
Theorem pipeline_control_projected_driver {Snapshot History : Type}
    (advance_metadata : control_stage -> nat -> History -> nat * History)
    (currentCache : Snapshot) p t count b selected slots snapshot target history :
  pipeline_round_trace p t count -> b < count ->
  control_unique_layout selected
    (ControlPending (pipeline_control_stage p t b) selected snapshot target history) slots ->
  exists rounds final,
    control_driver advance_metadata currentCache selected (control_flush selected slots) rounds final /\
    control_selected_done selected final = true /\
    pipeline_control_base t b + rounds = S (pipeline_retire t b).
Proof.
  intros Htrace Hbound Hunique.
  destruct (control_flushed_pending_completes advance_metadata currentCache selected slots
    (pipeline_control_stage p t b) snapshot target history Hunique) as [final [Hdriver [Hdone _]]].
  exists (control_stage_rank (pipeline_control_stage p t b)),final.
  split; [exact Hdriver|]. split; [exact Hdone|].
  exact (pipeline_control_total_rounds p t count b Htrace Hbound).
Qed.

Theorem pipeline_control_completion_monotone p q t u count b :
  pipeline_round_trace p t count -> pipeline_round_trace q u count -> b < count ->
  (forall i, i < count -> pipeline_resources p i = pipeline_resources q i) ->
  (forall i, i < count -> pipeline_extra p i <= pipeline_extra q i) ->
  pipeline_control_total p t b <= pipeline_control_total q u b.
Proof.
  intros Ht Hu Hb Hresources Hextra.
  rewrite (pipeline_control_total_rounds p t count b Ht Hb),
    (pipeline_control_total_rounds q u count b Hu Hb).
  destruct (pipeline_same_resources_monotone p q t u count Ht Hu Hresources Hextra b Hb)
    as [_ [_ Hw]]. lia.
Qed.

Print Assumptions pipeline_control_guard_locality.
Print Assumptions pipeline_control_selection_window.
Print Assumptions pipeline_control_total_rounds.
Print Assumptions pipeline_control_projected_driver.
Print Assumptions pipeline_control_completion_monotone.
