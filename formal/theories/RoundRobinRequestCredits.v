(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Stable original-request identities and partial credits on an infinite input
   stream. Every observation is computed on a finite prefix, without choice. *)
From Stdlib Require Import List Arith Lia QArith Lqa.
From WcetProof Require Import RoundRobinResource RoundRobinFIFO RoundRobinHistoryUnits
  RoundRobinObservedFIFO RoundRobinUnitAccounting RoundRobinStreamCredits LRUnitService.
Import ListNotations.
Local Open Scope nat_scope.

Definition rr_request_units stream others clock target order k :=
  match rr_observed_fifo (map stream (seq 0 (S k))) others clock target order with
  | None => None | Some (groups,_) => nth_error groups k end.
Definition rr_request_credit stream others clock target order k time :=
  match rr_request_units stream others clock target order k with
  | None => 0%Q | Some units => rr_group_credit units time end.

Theorem rr_request_units_prefix stream others clock target order n groups final k :
  k < n -> rr_observed_fifo (map stream (seq 0 n)) others clock target order = Some (groups,final) ->
  rr_request_units stream others clock target order k = nth_error groups k.
Proof.
  intros Hk Hrun. replace n with (S k+(n-S k)) in Hrun by lia.
  rewrite seq_app,map_app in Hrun.
  destruct (rr_observed_fifo_prefix _ _ _ _ _ _ _ _ Hrun)
    as [earlier [boundary [He Hfirst]]].
  unfold rr_request_units. rewrite He. rewrite length_map,length_seq in Hfirst.
  rewrite <- Hfirst. apply rr_nth_firstn; lia.
Qed.

Lemma rr_grouped_index clock requests finishes groups k request :
  rr_grouped_observations clock requests finishes groups -> nth_error requests k = Some request ->
  exists units finish,
    nth_error groups k = Some units /\ nth_error finishes k = Some finish /\
    length units = snd request /\ units <> [] /\ last units 0 = finish.
Proof.
  intros H. revert k request. induction H; intros k request E; destruct k; simpl in E |- *;
    try discriminate.
  - inversion E; subst request. exists units,finish. repeat split; auto.
    intros He; rewrite He in H; simpl in H; lia.
  - eapply IHrr_grouped_observations; exact E.
Qed.

Lemma rr_prefix_index {A} (stream : nat -> A) k :
  nth_error (map stream (seq 0 (S k))) k = Some (stream k).
Proof.
  rewrite nth_error_map.
  assert (E : forall start n, nth_error (seq start (S n)) n = Some (start+n)).
  { intros start n. revert start. induction n; intros start.
    - simpl. rewrite Nat.add_0_r; reflexivity.
    - change (nth_error (seq (S start) (S n)) n = Some (start+S n)).
      rewrite IHn. f_equal; lia. }
  rewrite E. reflexivity.
Qed.

Theorem rr_request_units_correct stream others clock target order k :
  NoDup order -> In target order -> (forall j, 0 < snd (stream j)) ->
  exists units finish,
    rr_request_units stream others clock target order k = Some units /\
    length units = snd (stream k) /\ units <> [] /\ last units 0 = finish /\
    rr_fifo_stream_departure stream others clock target order k finish.
Proof.
  intros Hnd Hin Hsizes.
  set (requests := map stream (seq 0 (S k))).
  assert (Hpositive : Forall (fun request => 0 < snd request) requests).
  { apply Forall_forall; intros request Hr. apply in_map_iff in Hr as [j [<- Hj]]. apply Hsizes. }
  destruct (rr_fifo_completion requests others clock target order (rr_qnat clock)
    Hnd Hin ltac:(apply Qle_refl)) as [finishes [final [Hrun [_ _]]]].
  destruct (rr_observed_fifo_from_execution requests others clock target order finishes final
    Hpositive Hnd Hin Hrun) as [groups [Hobs Hgroups]].
  destruct (rr_grouped_index _ _ _ _ k (stream k) Hgroups (rr_prefix_index stream k))
    as [units [finish [Hunit [Hfinish [Hlength [Hnonempty Hlast]]]]]].
  exists units,finish. split.
  - unfold rr_request_units. change (rr_observed_fifo requests others clock target order = Some (groups,final)) in Hobs.
    unfold requests in Hobs. rewrite Hobs; exact Hunit.
  - repeat split; try assumption. exists finishes,final; auto.
Qed.

Theorem rr_request_credit_accounting stream others clock target order :
  NoDup order -> In target order -> (forall j, 0 < snd (stream j)) ->
  forall k time, (0 <= rr_request_credit stream others clock target order k time <=
    rr_qnat (snd (stream k)))%Q.
Proof.
  intros Hnd Hin Hsizes k time.
  destruct (rr_request_units_correct stream others clock target order k Hnd Hin Hsizes)
    as [units [finish [E [Hlen _]]]].
  unfold rr_request_credit. rewrite E, <- Hlen. apply rr_group_credit_bounds.
Qed.

Theorem rr_request_credit_departure stream others clock target order k time :
  NoDup order -> In target order -> (forall j, 0 < snd (stream j)) ->
  (rr_request_credit stream others clock target order k time == rr_qnat (snd (stream k)))%Q ->
  exists finish, rr_fifo_stream_departure stream others clock target order k finish /\
    (rr_qnat finish <= time)%Q.
Proof.
  intros Hnd Hin Hsizes Hfull.
  destruct (rr_request_units_correct stream others clock target order k Hnd Hin Hsizes)
    as [units [finish [E [Hlen [Hnonempty [Hlast Hdeparture]]]]]].
  exists finish; split; [exact Hdeparture|].
  unfold rr_request_credit in Hfull. rewrite E, <- Hlen in Hfull.
  eapply rr_group_full_credit_departure; eauto.
Qed.
Print Assumptions rr_request_units_prefix.
Print Assumptions rr_request_units_correct.
Print Assumptions rr_request_credit_accounting.
Print Assumptions rr_request_credit_departure.

Lemma rr_prefix_at {A} (stream : nat -> A) n k :
  k < n -> nth_error (map stream (seq 0 n)) k = Some (stream k).
Proof.
  intros H. replace n with (S k+(n-S k)) by lia. rewrite seq_app,map_app.
  rewrite nth_error_app1; [apply rr_prefix_index|rewrite length_map,length_seq; lia].
Qed.
Lemma rr_group_fifo_indices groups k j older younger time :
  unit_fifo (fun units => rr_qnat (length units)) rr_group_credit groups -> k < j ->
  nth_error groups k = Some older -> nth_error groups j = Some younger ->
  (rr_group_credit older time < rr_qnat (length older))%Q ->
  (rr_group_credit younger time == 0)%Q.
Proof.
  revert k j. induction groups as [|units rest IH]; intros k j Hfifo Horder Ho Hy Hp.
  - destruct k; discriminate.
  - destruct k as [|k]; destruct j as [|j]; try lia.
    + simpl in Ho, Hy. inversion Ho; subst older.
      apply (Hfifo [] units rest time eq_refl Hp younger).
      eapply nth_error_In; exact Hy.
    + apply (IH k j); try (simpl in *; assumption); try lia.
      intros before r after t E Hpending q Hq.
      apply (Hfifo (units::before) r after t); simpl; [rewrite E; reflexivity|exact Hpending|exact Hq].
Qed.

Theorem rr_request_credit_fifo stream others clock target order older younger time :
  NoDup order -> In target order -> (forall j, 0 < snd (stream j)) -> older < younger ->
  (rr_request_credit stream others clock target order older time < rr_qnat (snd (stream older)))%Q ->
  (rr_request_credit stream others clock target order younger time == 0)%Q.
Proof.
  intros Hnd Hin Hsizes Horder Hpending.
  set (requests := map stream (seq 0 (S younger))).
  assert (Hpositive : Forall (fun request => 0 < snd request) requests).
  { apply Forall_forall; intros request Hr. apply in_map_iff in Hr as [j [<- Hj]]. apply Hsizes. }
  destruct (rr_fifo_completion requests others clock target order (rr_qnat clock)
    Hnd Hin ltac:(apply Qle_refl)) as [finishes [final [Hrun [_ _]]]].
  destruct (rr_observed_fifo_from_execution requests others clock target order finishes final
    Hpositive Hnd Hin Hrun) as [groups [Hobs Hgroups]].
  destruct (rr_grouped_index _ _ _ _ older (stream older) Hgroups
    (rr_prefix_at stream (S younger) older ltac:(lia)))
    as [ou [ofinish [Hou [_ [Holength _]]]]].
  destruct (rr_grouped_index _ _ _ _ younger (stream younger) Hgroups (rr_prefix_index stream younger))
    as [yu [yfinish [Hyu [_ _]]]].
  unfold rr_request_credit in Hpending |- *.
  rewrite (rr_request_units_prefix stream others clock target order (S younger)
    groups final older ltac:(lia) Hobs), Hou, <- Holength in Hpending.
  rewrite (rr_request_units_prefix stream others clock target order (S younger)
    groups final younger ltac:(lia) Hobs), Hyu.
  eapply rr_group_fifo_indices; eauto. eapply rr_grouped_fifo; exact Hgroups.
Qed.
Print Assumptions rr_request_credit_fifo.
