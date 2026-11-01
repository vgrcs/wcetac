(* SPDX-License-Identifier: BSD-3-Clause *)
(* Logical-round operational scheduler for the restricted pipeline.
   An issue occupies one of three interchangeable live slots. A hit becomes
   decode-ready in the next round; a miss has one additional FI transition.
   Decode selects the oldest ready occurrence, reserves its fixed resource
   set, and EX/MEM subsequently take one round each. Resource release and
   reuse are visible on the round following writeback.

   The max/add equations below are consequences of these operational guards
   and unit transitions. They are not hypotheses about output timing bounds.
   This module models logical stages only; service duration, cache updates,
   architectural effects and the Haskell slot encoding require their own
   correspondence. No producer, certificate checker or search is defined. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Sorted.
Import ListNotations.
Open Scope nat_scope.

Record pipeline_timing := PipelineTiming {
  pipeline_issue : nat -> nat;
  pipeline_decode : nat -> nat;
  pipeline_retire : nat -> nat
}.
Record pipeline_program := PipelineProgram {
  pipeline_fetch_extra : nat -> bool;
  pipeline_resources : nat -> list nat
}.
Definition pipeline_extra (p : pipeline_program) i :=
  if pipeline_fetch_extra p i then 1 else 0.
Definition pipeline_fetch_ready (p : pipeline_program) (t : pipeline_timing) i :=
  pipeline_issue t i + 1 + pipeline_extra p i.
Definition pipeline_conflict (p : pipeline_program) j i :=
  existsb (fun resource => existsb (Nat.eqb resource) (pipeline_resources p i))
    (pipeline_resources p j).

(* A semantic sequence of blocked logical rounds, ending at the first round
   whose operational guard enables the transition. *)
Inductive pipeline_wait (enabled : nat -> bool) : nat -> nat -> Prop :=
| pipeline_wait_ready r : enabled r = true -> pipeline_wait enabled r r
| pipeline_wait_blocked r finish : enabled r = false ->
    pipeline_wait enabled (S r) finish -> pipeline_wait enabled r finish.

Lemma pipeline_wait_ready_at enabled start finish :
  pipeline_wait enabled start finish -> enabled finish = true.
Proof. intros H; induction H; assumption. Qed.
Lemma pipeline_wait_ge enabled start finish :
  pipeline_wait enabled start finish -> start <= finish.
Proof. intros H; induction H; lia. Qed.
Lemma pipeline_wait_before enabled start finish :
  pipeline_wait enabled start finish ->
  forall r, start <= r -> r < finish -> enabled r = false.
Proof.
  intros H; induction H; intros k Hstart Hfinish; [lia|].
  destruct (Nat.eq_dec r k) as [->|Hneq]; [exact H|]. apply IHpipeline_wait; lia.
Qed.
Theorem pipeline_wait_threshold enabled threshold finish :
  (forall r, enabled r = true <-> threshold <= r) ->
  pipeline_wait enabled 0 finish -> finish = threshold.
Proof.
  intros Hguard Hwait. pose proof (pipeline_wait_ready_at _ _ _ Hwait) as Hready.
  apply Hguard in Hready. destruct (Nat.eq_dec finish threshold); [assumption|].
  assert (Hbefore : enabled threshold = false) by
    (eapply pipeline_wait_before; eauto; lia).
  assert (Hat : enabled threshold = true) by (apply Hguard; lia).
  congruence.
Qed.
Lemma pipeline_wait_exists_before enabled start fuel :
  enabled (start + fuel) = true -> exists finish, pipeline_wait enabled start finish.
Proof.
  revert start. induction fuel; intros start Hend.
  - rewrite Nat.add_0_r in Hend. exists start; constructor; assumption.
  - destruct (enabled start) eqn:Hstart.
    + exists start; constructor; assumption.
    + replace (start + S fuel) with (S start + fuel) in Hend by lia.
      destruct (IHfuel _ Hend) as [finish Hwait]. exists finish.
      econstructor; eauto.
Qed.

(* These are actual stage transitions after successful decode, rather than
   a postulated retirement timestamp. There is no stage self-loop here. *)
Inductive pipeline_tail_stage := PipelineEX | PipelineMEM | PipelineWB.
Inductive pipeline_tail_step : nat -> pipeline_tail_stage -> nat -> pipeline_tail_stage -> Prop :=
| pipeline_execute_round r : pipeline_tail_step r PipelineEX (S r) PipelineMEM
| pipeline_memory_round r : pipeline_tail_step r PipelineMEM (S r) PipelineWB.
Definition pipeline_tail d w := exists middle,
  pipeline_tail_step d PipelineEX middle PipelineMEM /\
  pipeline_tail_step middle PipelineMEM w PipelineWB.
Lemma pipeline_tail_time d w : pipeline_tail d w -> w = d + 2.
Proof. intros [middle [H1 H2]]. inversion H1; subst. inversion H2; subst. lia. Qed.
Lemma pipeline_tail_exists d : pipeline_tail d (d + 2).
Proof. exists (S d). split; [constructor|replace (d + 2) with (S (S d)) by lia; constructor]. Qed.

(* Newest previous occurrence first. The number of unretired entries is the
   occupied-slot count when the single issue port is free. *)
Fixpoint pipeline_previous_retirements (t : pipeline_timing) i : list nat :=
  match i with 0 => [] | S j => pipeline_retire t j :: pipeline_previous_retirements t j end.
Definition pipeline_occupied r ends := List.length (filter (fun w => r <=? w) ends).
Definition pipeline_port_ready (t : pipeline_timing) i r :=
  match i with 0 => true | S j => pipeline_issue t j <? r end.
Definition pipeline_issue_enabled (t : pipeline_timing) i r :=
  pipeline_port_ready t i r &&
  (pipeline_occupied r (pipeline_previous_retirements t i) <? 3).

(* At the beginning of round r, an older DI occupant is fetch-ready but has
   not yet decoded (D_j >= r). The oldest-ready arbitration forbids bypassing
   such an occupant, including an older instruction stalled on a dependency. *)
Definition pipeline_older_decode_clear (p : pipeline_program) (t : pipeline_timing) i r :=
  forallb (fun j => if pipeline_fetch_ready p t j <=? r
                    then pipeline_decode t j <? r else true) (seq 0 i).
Definition pipeline_reservations_free (p : pipeline_program) (t : pipeline_timing) i r :=
  forallb (fun j => negb (pipeline_conflict p j i &&
    (pipeline_decode t j <? r) && (r <=? pipeline_retire t j))) (seq 0 i).
Definition pipeline_decode_enabled p t i r :=
  (pipeline_fetch_ready p t i <=? r) && pipeline_older_decode_clear p t i r &&
  pipeline_reservations_free p t i r.

Record pipeline_round_trace (p : pipeline_program) (t : pipeline_timing) (count : nat) : Prop := {
  pipeline_issue_operational : forall i, i < count ->
    pipeline_wait (pipeline_issue_enabled t i) 0 (pipeline_issue t i);
  pipeline_decode_operational : forall i, i < count ->
    pipeline_wait (pipeline_decode_enabled p t i) 0 (pipeline_decode t i);
  pipeline_tail_operational : forall i, i < count ->
    pipeline_tail (pipeline_decode t i) (pipeline_retire t i)
}.

Theorem pipeline_retire_recurrence p t count : pipeline_round_trace p t count ->
  forall i, i < count -> pipeline_retire t i = pipeline_decode t i + 2.
Proof. intros H i Hi. apply pipeline_tail_time. exact (pipeline_tail_operational _ _ _ H i Hi). Qed.
Theorem pipeline_issue_adjacent p t count : pipeline_round_trace p t count ->
  forall i, S i < count -> pipeline_issue t i < pipeline_issue t (S i).
Proof.
  intros H i Hi. pose proof (pipeline_wait_ready_at _ _ _
    (pipeline_issue_operational _ _ _ H (S i) Hi)) as Hg.
  unfold pipeline_issue_enabled, pipeline_port_ready in Hg.
  apply andb_true_iff in Hg as [Hg _]. now apply Nat.ltb_lt in Hg.
Qed.
Lemma pipeline_adjacent_strict (f : nat -> nat) count :
  (forall i, S i < count -> f i < f (S i)) ->
  forall j i, j < i -> i < count -> f j < f i.
Proof.
  intros Hadj j i. revert j. induction i; intros j Hji Hi; [lia|].
  destruct (Nat.eq_dec j i) as [->|Hneq]; [apply Hadj; exact Hi|].
  assert (Hprev : f j < f i) by (apply IHi; lia).
  specialize (Hadj i Hi); lia.
Qed.
Theorem pipeline_issue_strict p t count : pipeline_round_trace p t count ->
  forall j i, j < i -> i < count -> pipeline_issue t j < pipeline_issue t i.
Proof. intros H. apply pipeline_adjacent_strict. eapply pipeline_issue_adjacent; eauto. Qed.
Lemma pipeline_extra_bounds p i : pipeline_extra p i <= 1.
Proof. unfold pipeline_extra; destruct (pipeline_fetch_extra p i); lia. Qed.
Theorem pipeline_fetch_ready_order p t count : pipeline_round_trace p t count ->
  forall j i, j < i -> i < count -> pipeline_fetch_ready p t j <= pipeline_fetch_ready p t i.
Proof.
  intros H j i Hji Hi. pose proof (pipeline_issue_strict _ _ _ H _ _ Hji Hi).
  pose proof (pipeline_extra_bounds p j). unfold pipeline_fetch_ready; lia.
Qed.
Theorem pipeline_decode_after_fetch p t count : pipeline_round_trace p t count ->
  forall i, i < count -> pipeline_fetch_ready p t i <= pipeline_decode t i.
Proof.
  intros H i Hi. pose proof (pipeline_wait_ready_at _ _ _
    (pipeline_decode_operational _ _ _ H i Hi)) as Hg.
  unfold pipeline_decode_enabled in Hg. repeat rewrite andb_true_iff in Hg.
  destruct Hg as [[Hg _] _]. now apply Nat.leb_le in Hg.
Qed.
Theorem pipeline_decode_strict p t count : pipeline_round_trace p t count ->
  forall j i, j < i -> i < count -> pipeline_decode t j < pipeline_decode t i.
Proof.
  intros H j i Hji Hi. pose proof (pipeline_wait_ready_at _ _ _
    (pipeline_decode_operational _ _ _ H i Hi)) as Hg.
  unfold pipeline_decode_enabled in Hg. repeat rewrite andb_true_iff in Hg.
  destruct Hg as [[Hfetch Hclear] _]. apply Nat.leb_le in Hfetch.
  unfold pipeline_older_decode_clear in Hclear.
  apply forallb_forall with (x := j) in Hclear; [|apply in_seq; lia].
  pose proof (pipeline_fetch_ready_order _ _ _ H j i Hji Hi) as Hready.
  assert (Hjr : (pipeline_fetch_ready p t j <=? pipeline_decode t i) = true)
    by (apply Nat.leb_le; lia).
  rewrite Hjr in Hclear. now apply Nat.ltb_lt in Hclear.
Qed.
Theorem pipeline_retire_strict p t count : pipeline_round_trace p t count ->
  forall j i, j < i -> i < count -> pipeline_retire t j < pipeline_retire t i.
Proof.
  intros H j i Hji Hi. rewrite (pipeline_retire_recurrence _ _ _ H j) by lia.
  rewrite (pipeline_retire_recurrence _ _ _ H i) by lia.
  pose proof (pipeline_decode_strict _ _ _ H j i Hji Hi); lia.
Qed.
Theorem pipeline_retire_after_issue p t count : pipeline_round_trace p t count ->
  forall i, i < count -> pipeline_issue t i + 3 <= pipeline_retire t i.
Proof.
  intros H i Hi. rewrite (pipeline_retire_recurrence _ _ _ H i Hi).
  pose proof (pipeline_decode_after_fetch _ _ _ H i Hi). unfold pipeline_fetch_ready in *; lia.
Qed.

Lemma pipeline_previous_retirements_member t i w :
  In w (pipeline_previous_retirements t i) <->
  exists j, j < i /\ w = pipeline_retire t j.
Proof.
  induction i; simpl.
  - split; [contradiction|intros [j [H _]]; lia].
  - rewrite IHi. split.
    + intros [<-|[j [Hj Hw]]]; [exists i|exists j]; split; auto; lia.
    + intros [j [Hj Hw]]. destruct (Nat.eq_dec j i) as [->|Hneq]; [left; auto|].
      right. exists j. split; auto; lia.
Qed.
Lemma pipeline_previous_retirements_sorted p t count : pipeline_round_trace p t count ->
  forall i, i <= count ->
  StronglySorted (fun newer older : nat => older <= newer) (pipeline_previous_retirements t i).
Proof.
  intros H; induction i; intros Hi; simpl; [constructor|]. constructor.
  - apply IHi; lia.
  - apply Forall_forall. intros w Hw. apply pipeline_previous_retirements_member in Hw.
    destruct Hw as [j [Hj ->]]. pose proof (pipeline_retire_strict _ _ _ H j i Hj ltac:(lia)); lia.
Qed.
Lemma pipeline_occupied_cons r w rest :
  pipeline_occupied r (w :: rest) =
    (if r <=? w then 1 else 0) + pipeline_occupied r rest.
Proof. unfold pipeline_occupied. simpl. destruct (r <=? w); reflexivity. Qed.
Lemma pipeline_occupied_zero r ends :
  Forall (fun w => w < r) ends -> pipeline_occupied r ends = 0.
Proof.
  intros H; induction H; [reflexivity|]. rewrite pipeline_occupied_cons, IHForall.
  assert (Hb : (r <=? x) = false) by (apply Nat.leb_gt; lia). now rewrite Hb.
Qed.
Definition pipeline_slot_release ends :=
  match ends with _ :: _ :: third :: _ => S third | _ => 0 end.

(* Three interchangeable slots are available exactly when fewer than three
   previously issued instructions remain unretired. In-order retirement turns
   this cardinality condition into the third-predecessor release time. *)
Theorem pipeline_slot_release_exact ends r :
  StronglySorted (fun newer older : nat => older <= newer) ends ->
  (pipeline_occupied r ends <? 3) = true <-> pipeline_slot_release ends <= r.
Proof.
  intros Hsort. destruct ends as [|a [|b [|c tail]]].
  - change (true = true <-> 0 <= r). lia.
  - assert (Hsmall : pipeline_occupied r [a] <= 1) by
      (apply filter_length_le).
    unfold pipeline_slot_release. rewrite Nat.ltb_lt. lia.
  - assert (Hsmall : pipeline_occupied r [a;b] <= 2) by
      (apply filter_length_le).
    unfold pipeline_slot_release. rewrite Nat.ltb_lt. lia.
  - inversion Hsort as [|? ? Hbc Hab]; subst.
    inversion Hbc as [|? ? Hct Hbc']; subst.
    inversion Hct as [|? ? Htail Hct']; subst.
    pose proof (Forall_inv Hab) as Hba. pose proof (Forall_inv Hbc') as Hcb.
    simpl in Hba, Hcb.
    unfold pipeline_slot_release. rewrite !pipeline_occupied_cons.
    destruct (r <=? c) eqn:Hrc.
    + apply Nat.leb_le in Hrc.
      assert (Ha : (r <=? a) = true) by (apply Nat.leb_le; lia).
      assert (Hb : (r <=? b) = true) by (apply Nat.leb_le; lia).
      rewrite Ha, Hb. rewrite Nat.ltb_lt. lia.
    + apply Nat.leb_gt in Hrc.
      assert (Hempty : pipeline_occupied r tail = 0).
      { apply pipeline_occupied_zero. apply Forall_forall. intros w Hw.
        apply Forall_forall with (x := w) in Hct'; [simpl in Hct'; lia|assumption]. }
      rewrite Hempty. rewrite Nat.ltb_lt.
      destruct (r <=? a), (r <=? b); simpl; lia.
Qed.
Definition pipeline_previous_issue (t : pipeline_timing) i :=
  match i with 0 => 0 | S j => S (pipeline_issue t j) end.
Definition pipeline_third_retirement (t : pipeline_timing) i :=
  match i with S (S (S j)) => S (pipeline_retire t j) | _ => 0 end.
Lemma pipeline_previous_slot_release t i :
  pipeline_slot_release (pipeline_previous_retirements t i) = pipeline_third_retirement t i.
Proof. destruct i as [|[|[|i]]]; reflexivity. Qed.
Theorem pipeline_issue_guard_threshold p t count : pipeline_round_trace p t count ->
  forall i, i < count -> forall r,
  pipeline_issue_enabled t i r = true <->
  Nat.max (pipeline_previous_issue t i) (pipeline_third_retirement t i) <= r.
Proof.
  intros H i Hi r. unfold pipeline_issue_enabled. rewrite andb_true_iff.
  rewrite pipeline_slot_release_exact by (apply (pipeline_previous_retirements_sorted _ _ _ H); lia).
  rewrite pipeline_previous_slot_release, Nat.max_lub_iff.
  unfold pipeline_port_ready, pipeline_previous_issue.
  destruct i; [simpl; lia|rewrite Nat.ltb_lt; lia].
Qed.
Theorem pipeline_issue_recurrence p t count : pipeline_round_trace p t count ->
  forall i, i < count ->
  pipeline_issue t i = Nat.max
    (match i with 0 => 0 | S j => S (pipeline_issue t j) end)
    (match i with S (S (S j)) => S (pipeline_retire t j) | _ => 0 end).
Proof.
  intros H i Hi. apply pipeline_wait_threshold with (enabled := pipeline_issue_enabled t i).
  - exact (pipeline_issue_guard_threshold _ _ _ H i Hi).
  - exact (pipeline_issue_operational _ _ _ H i Hi).
Qed.

Definition pipeline_previous_decode (t : pipeline_timing) i :=
  match i with 0 => 0 | S j => S (pipeline_decode t j) end.
Definition pipeline_maximum (xs : list nat) := fold_right Nat.max 0 xs.
Definition pipeline_dependency_release (p : pipeline_program) (t : pipeline_timing) i :=
  pipeline_maximum (map (fun j => if pipeline_conflict p j i
    then S (pipeline_retire t j) else 0) (seq 0 i)).
Lemma pipeline_maximum_le xs r :
  pipeline_maximum xs <= r <-> forall x, In x xs -> x <= r.
Proof.
  induction xs; unfold pipeline_maximum in *; simpl in *; [intuition lia|].
  rewrite Nat.max_lub_iff, IHxs. firstorder subst; auto.
Qed.
Lemma pipeline_dependency_release_le p t i r :
  pipeline_dependency_release p t i <= r <->
  forall j, j < i -> pipeline_conflict p j i = true -> pipeline_retire t j < r.
Proof.
  unfold pipeline_dependency_release. rewrite pipeline_maximum_le. split.
  - intros H j Hj Hconflict. specialize (H (S (pipeline_retire t j))).
    assert (Hin : In (S (pipeline_retire t j))
      (map (fun k => if pipeline_conflict p k i then S (pipeline_retire t k) else 0) (seq 0 i))).
    { apply in_map_iff. exists j. split; [now rewrite Hconflict|apply in_seq; lia]. }
    specialize (H Hin). lia.
  - intros H x Hx. apply in_map_iff in Hx as [j [<- Hj]]. apply in_seq in Hj.
    destruct (pipeline_conflict p j i) eqn:Hconflict; [specialize (H j ltac:(lia) Hconflict)|]; lia.
Qed.
Lemma pipeline_older_decode_clear_spec p t count : pipeline_round_trace p t count ->
  forall i, i < count -> forall r, pipeline_fetch_ready p t i <= r ->
  (pipeline_older_decode_clear p t i r = true <->
    forall j, j < i -> pipeline_decode t j < r).
Proof.
  intros H i Hi r Hfetch. unfold pipeline_older_decode_clear. rewrite forallb_forall. split.
  - intros Hclear j Hj. specialize (Hclear j ltac:(apply in_seq; lia)).
    assert (Hready : (pipeline_fetch_ready p t j <=? r) = true).
    { apply Nat.leb_le. pose proof (pipeline_fetch_ready_order _ _ _ H j i Hj Hi); lia. }
    rewrite Hready in Hclear. now apply Nat.ltb_lt in Hclear.
  - intros Hclear j Hj. apply in_seq in Hj.
    destruct (pipeline_fetch_ready p t j <=? r); [apply Nat.ltb_lt, Hclear; lia|reflexivity].
Qed.
Lemma pipeline_previous_decode_spec p t count : pipeline_round_trace p t count ->
  forall i, i < count -> forall r,
  pipeline_previous_decode t i <= r <-> forall j, j < i -> pipeline_decode t j < r.
Proof.
  intros H i Hi r. destruct i as [|i]; simpl.
  - unfold pipeline_previous_decode. split; intros; lia.
  - unfold pipeline_previous_decode. split.
    + intros Hprev j Hj. destruct (Nat.eq_dec j i) as [->|Hneq]; [lia|].
      pose proof (pipeline_decode_strict _ _ _ H j i ltac:(lia) ltac:(lia)); lia.
    + intros Hall. specialize (Hall i ltac:(lia)); lia.
Qed.
Lemma pipeline_reservations_free_spec p t i r :
  (forall j, j < i -> pipeline_decode t j < r) ->
  (pipeline_reservations_free p t i r = true <->
   forall j, j < i -> pipeline_conflict p j i = true -> pipeline_retire t j < r).
Proof.
  intros Hdecoded. unfold pipeline_reservations_free. rewrite forallb_forall. split.
  - intros Hfree j Hj Hconflict. specialize (Hfree j ltac:(apply in_seq; lia)).
    assert (Hd : (pipeline_decode t j <? r) = true) by (apply Nat.ltb_lt, Hdecoded, Hj).
    rewrite Hconflict, Hd in Hfree. simpl in Hfree.
    apply negb_true_iff in Hfree. now apply Nat.leb_gt in Hfree.
  - intros Hfree j Hj. apply in_seq in Hj.
    destruct (pipeline_conflict p j i) eqn:Hconflict; [|reflexivity].
    assert (Hw : (r <=? pipeline_retire t j) = false)
      by (apply Nat.leb_gt, Hfree; [lia|exact Hconflict]).
    rewrite Hw, andb_false_r. reflexivity.
Qed.
Theorem pipeline_decode_guard_threshold p t count : pipeline_round_trace p t count ->
  forall i, i < count -> forall r,
  pipeline_decode_enabled p t i r = true <->
  Nat.max (pipeline_fetch_ready p t i)
    (Nat.max (pipeline_previous_decode t i) (pipeline_dependency_release p t i)) <= r.
Proof.
  intros H i Hi r. unfold pipeline_decode_enabled.
  rewrite !andb_true_iff, !Nat.max_lub_iff, Nat.leb_le. split.
  - intros [[Hfetch Hclear] Hfree]. split; [exact Hfetch|].
    pose proof (proj1 (pipeline_older_decode_clear_spec _ _ _ H i Hi r Hfetch) Hclear) as Hall.
    split.
    + apply (proj2 (pipeline_previous_decode_spec _ _ _ H i Hi r)), Hall.
    + apply pipeline_dependency_release_le.
      exact (proj1 (pipeline_reservations_free_spec p t i r Hall) Hfree).
  - intros [Hfetch [Hprev Hdeps]].
    pose proof (proj1 (pipeline_previous_decode_spec _ _ _ H i Hi r) Hprev) as Hall.
    split; [split; [exact Hfetch|]|].
    + apply (proj2 (pipeline_older_decode_clear_spec _ _ _ H i Hi r Hfetch)), Hall.
    + apply (proj2 (pipeline_reservations_free_spec p t i r Hall)).
      apply pipeline_dependency_release_le, Hdeps.
Qed.
Theorem pipeline_decode_recurrence p t count : pipeline_round_trace p t count ->
  forall i, i < count ->
  pipeline_decode t i = Nat.max (pipeline_fetch_ready p t i)
    (Nat.max (pipeline_previous_decode t i) (pipeline_dependency_release p t i)).
Proof.
  intros H i Hi. apply pipeline_wait_threshold with (enabled := pipeline_decode_enabled p t i).
  - exact (pipeline_decode_guard_threshold _ _ _ H i Hi).
  - exact (pipeline_decode_operational _ _ _ H i Hi).
Qed.

(* A unit EX and MEM stage introduces no further arbitration delay: strict
   decode order means neither stage can hold two occurrences in one round.
   The same argument gives a unique architectural writeback per round. *)
Theorem pipeline_distinct_stage_times p t count : pipeline_round_trace p t count ->
  forall i j, i < count -> j < count -> i <> j ->
  pipeline_decode t i <> pipeline_decode t j /\
  pipeline_decode t i + 1 <> pipeline_decode t j + 1 /\
  pipeline_retire t i <> pipeline_retire t j.
Proof.
  intros H i j Hi Hj Hneq. destruct (Nat.lt_ge_cases i j) as [Hij|Hji].
  - pose proof (pipeline_decode_strict _ _ _ H i j Hij Hj).
    pose proof (pipeline_retire_strict _ _ _ H i j Hij Hj). repeat split; lia.
  - assert (Hlt : j < i) by lia.
    pose proof (pipeline_decode_strict _ _ _ H j i Hlt Hi).
    pose proof (pipeline_retire_strict _ _ _ H j i Hlt Hi). repeat split; lia.
Qed.

Lemma pipeline_dependency_release_monotone p q t u i :
  (forall j, j < i -> pipeline_retire t j <= pipeline_retire u j) ->
  (forall j, j < i -> pipeline_conflict p j i = true -> pipeline_conflict q j i = true) ->
  pipeline_dependency_release p t i <= pipeline_dependency_release q u i.
Proof.
  intros Hw Hconflict. apply pipeline_dependency_release_le.
  intros j Hj Hc. specialize (Hw j Hj).
  pose proof (proj1 (pipeline_dependency_release_le q u i (pipeline_dependency_release q u i))
    (Nat.le_refl _) j Hj (Hconflict j Hj Hc)) as Hrelease. lia.
Qed.

(* Delaying fetch readiness or adding conservative dependencies cannot make
   any instruction issue, decode or retire earlier. This statement compares
   complete schedules and does not compare differences of retirement times. *)
Theorem pipeline_schedule_monotone p q t u count :
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  (forall i, i < count -> pipeline_extra p i <= pipeline_extra q i) ->
  (forall j i, j < i -> i < count ->
    pipeline_conflict p j i = true -> pipeline_conflict q j i = true) ->
  forall i, i < count ->
    pipeline_issue t i <= pipeline_issue u i /\
    pipeline_decode t i <= pipeline_decode u i /\
    pipeline_retire t i <= pipeline_retire u i.
Proof.
  intros Hp Hq Hextra Hconflict i. induction i using lt_wf_ind.
  intros Hi.
  assert (HI : pipeline_issue t i <= pipeline_issue u i).
  { rewrite (pipeline_issue_recurrence _ _ _ Hp i Hi),
      (pipeline_issue_recurrence _ _ _ Hq i Hi).
    apply Nat.max_le_compat.
    - destruct i as [|i]; [lia|]. destruct (H i ltac:(lia) ltac:(lia)) as [Hprev _]. lia.
    - destruct i as [|[|[|i]]]; try lia.
      destruct (H i ltac:(lia) ltac:(lia)) as [_ [_ Hprev]]. lia. }
  assert (HD : pipeline_decode t i <= pipeline_decode u i).
  { rewrite (pipeline_decode_recurrence _ _ _ Hp i Hi),
      (pipeline_decode_recurrence _ _ _ Hq i Hi).
    apply Nat.max_le_compat.
    - unfold pipeline_fetch_ready. specialize (Hextra i Hi); lia.
    - apply Nat.max_le_compat.
      + unfold pipeline_previous_decode. destruct i as [|i]; [lia|].
        destruct (H i ltac:(lia) ltac:(lia)) as [_ [Hprev _]]. lia.
      + apply pipeline_dependency_release_monotone.
        * intros j Hj. exact (proj2 (proj2 (H j Hj ltac:(lia)))).
        * intros j Hj. apply Hconflict; assumption. }
  split; [exact HI|]. split; [exact HD|].
  rewrite (pipeline_retire_recurrence _ _ _ Hp i Hi),
    (pipeline_retire_recurrence _ _ _ Hq i Hi). lia.
Qed.
Theorem pipeline_same_resources_monotone p q t u count :
  pipeline_round_trace p t count -> pipeline_round_trace q u count ->
  (forall i, i < count -> pipeline_resources p i = pipeline_resources q i) ->
  (forall i, i < count -> pipeline_extra p i <= pipeline_extra q i) ->
  forall i, i < count ->
    pipeline_issue t i <= pipeline_issue u i /\
    pipeline_decode t i <= pipeline_decode u i /\
    pipeline_retire t i <= pipeline_retire u i.
Proof.
  intros Hp Hq Hresources Hextra. eapply pipeline_schedule_monotone; eauto.
  intros j i Hj Hi Hconflict. unfold pipeline_conflict in *.
  rewrite <- (Hresources j ltac:(lia)), <- (Hresources i Hi). exact Hconflict.
Qed.
Theorem pipeline_schedule_unique p t u count :
  pipeline_round_trace p t count -> pipeline_round_trace p u count ->
  forall i, i < count ->
    pipeline_issue t i = pipeline_issue u i /\
    pipeline_decode t i = pipeline_decode u i /\
    pipeline_retire t i = pipeline_retire u i.
Proof.
  intros Ht Hu i Hi.
  destruct (pipeline_same_resources_monotone p p t u count Ht Hu
    ltac:(intros; reflexivity) ltac:(intros; lia) i Hi) as [H1 [H2 H3]].
  destruct (pipeline_same_resources_monotone p p u t count Hu Ht
    ltac:(intros; reflexivity) ltac:(intros; lia) i Hi) as [H4 [H5 H6]].
  repeat split; lia.
Qed.
