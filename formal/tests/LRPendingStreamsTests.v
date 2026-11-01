(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Qround ZArith Lqa Lia Lists.List Bool Arith.
From WcetProof Require Import LRService LRCompletion LRPendingEvents LRPendingOwnership LRPendingStreams.
Import ListNotations.
Local Open Scope Q_scope.

Lemma ps_qle_false_lt a b : Qle_bool a b = false -> b < a.
Proof.
  intros Hfalse. destruct (Qlt_le_dec b a); [exact q|].
  apply Qle_bool_iff in q. congruence.
Qed.

Definition ps_two_prefix {A : Type} (first second : A) lo hi time :=
  if Qle_bool lo time then if Qle_bool hi time then [first;second] else [first] else [].

Lemma ps_two_prefix_coherent {A : Type} (first second : A) lo hi earlier later :
  earlier <= later ->
  exists suffix, ps_two_prefix first second lo hi later =
    ps_two_prefix first second lo hi earlier ++ suffix.
Proof.
  intros Htime. unfold ps_two_prefix.
  destruct (Qle_bool lo earlier) eqn:He0; destruct (Qle_bool hi earlier) eqn:He1;
    destruct (Qle_bool lo later) eqn:Hl0; destruct (Qle_bool hi later) eqn:Hl1;
    try (exists []; reflexivity); try (exists [first]; reflexivity);
    try (exists [second]; reflexivity); try (exists [first;second]; reflexivity).
  all: repeat match goal with
    | H : Qle_bool _ _ = true |- _ => apply Qle_bool_iff in H
    | H : Qle_bool _ _ = false |- _ => apply ps_qle_false_lt in H
    end; exfalso; lra.
Qed.

Definition ps_first := LRPendingRequest 7 99 0 1.
Definition ps_second := LRPendingRequest 8 123 (1#2) 1.
Definition ps_first_departure := LRDepartureEvent 7 (1#2).
Definition ps_second_departure := LRDepartureEvent 8 1.
Definition ps_arrivals := ps_two_prefix ps_first ps_second 0 (1#2).
Definition ps_departures := ps_two_prefix ps_first_departure ps_second_departure (1#2) 1.

Lemma ps_arrivals_coherent : lr_arrival_prefix_coherent ps_arrivals.
Proof. intros earlier later Htime. apply ps_two_prefix_coherent, Htime. Qed.
Lemma ps_departures_coherent : lr_departure_prefix_coherent ps_departures.
Proof. intros earlier later Htime. apply ps_two_prefix_coherent, Htime. Qed.
Lemma ps_arrivals_positive : lr_stream_positive ps_arrivals.
Proof.
  intros time. unfold ps_arrivals, ps_two_prefix.
  destruct (Qle_bool 0 time), (Qle_bool (1#2) time); repeat constructor; cbv; easy.
Qed.
Lemma ps_arrivals_stable_ids : lr_stream_stable_ids ps_arrivals.
Proof.
  intros time. unfold ps_arrivals, ps_two_prefix.
  destruct (Qle_bool 0 time), (Qle_bool (1#2) time);
    repeat constructor; simpl; intuition discriminate.
Qed.

Lemma ps_arrivals_past : lr_stream_arrivals_past ps_arrivals.
Proof.
  intros time request Hin. unfold ps_arrivals, ps_two_prefix in Hin.
  destruct (Qle_bool 0 time) eqn:H0; [apply Qle_bool_iff in H0|contradiction].
  destruct (Qle_bool (1#2) time) eqn:Hhalf.
  - apply Qle_bool_iff in Hhalf. destruct Hin as [<-|[<-|[]]]; simpl; lra.
  - destruct Hin as [<-|[]]; simpl; lra.
Qed.
Lemma ps_arrivals_visible : lr_stream_arrivals_visible ps_arrivals.
Proof.
  intros horizon request Hin time Htime.
  unfold ps_arrivals, ps_two_prefix in Hin |- *.
  destruct (Qle_bool 0 horizon); [|contradiction].
  destruct (Qle_bool (1#2) horizon).
  - destruct Hin as [<-|[<-|[]]]; simpl in Htime.
    + assert (H0 : Qle_bool 0 time = true) by (apply Qle_bool_iff; exact Htime).
      rewrite H0. destruct (Qle_bool (1#2) time); simpl; auto.
    + assert (H0 : Qle_bool 0 time = true) by (apply Qle_bool_iff; lra).
      assert (Hhalf : Qle_bool (1#2) time = true) by (apply Qle_bool_iff; exact Htime).
      rewrite H0, Hhalf; simpl; auto.
  - destruct Hin as [<-|[]]; simpl in Htime.
    assert (H0 : Qle_bool 0 time = true) by (apply Qle_bool_iff; exact Htime).
    rewrite H0. destruct (Qle_bool (1#2) time); simpl; auto.
Qed.
Lemma ps_departures_causal : lr_stream_departures_causal ps_arrivals ps_departures.
Proof.
  intros horizon request Hin time departure Hdepart Hid.
  unfold ps_arrivals, ps_two_prefix in Hin.
  unfold ps_departures, ps_two_prefix in Hdepart.
  destruct (Qle_bool 0 horizon), (Qle_bool (1#2) horizon),
    (Qle_bool (1#2) time), (Qle_bool 1 time); simpl in Hin,Hdepart;
    repeat match goal with H : _ \/ _ |- _ => destruct H as [H|H] end;
    try contradiction; subst; cbv in Hid |- *; try discriminate; lra.
Qed.

Lemma ps_fifo_nil departures : lr_event_fifo [] departures.
Proof. intros before request after Hsplit. destruct before; discriminate. Qed.
Lemma ps_fifo_singleton request departures : lr_event_fifo [request] departures.
Proof.
  intros before selected after Hsplit later Hin time Hdone.
  destruct before as [|head rest]; simpl in Hsplit.
  - inversion Hsplit; subst. contradiction.
  - inversion Hsplit. destruct rest; discriminate.
Qed.
Lemma ps_fifo_two first second departures :
  (forall time, lr_event_completed departures second time = true ->
    lr_event_completed departures first time = true) ->
  lr_event_fifo [first;second] departures.
Proof.
  intros Hordered before selected after Hsplit later Hin time Hdone.
  destruct before as [|head [|next rest]]; simpl in Hsplit.
  - inversion Hsplit; subst. destruct Hin as [<-|[]]. apply Hordered; exact Hdone.
  - inversion Hsplit; subst. contradiction.
  - inversion Hsplit. destruct rest; discriminate.
Qed.

Lemma ps_departures_fifo : lr_stream_fifo 2 ps_arrivals ps_departures.
Proof.
  intros horizon owner. unfold lr_stream_catalogue, ps_arrivals, ps_two_prefix.
  destruct (Qle_bool 0 horizon); [|apply ps_fifo_nil].
  destruct (Qle_bool (1#2) horizon); cbn [lr_pending_catalogue lr_pending_annotate
    lr_pending_partition_empty lr_pending_partition_step lr_pending_current lr_pending_closed
    lr_pending_step_owner lr_pending_period_start lr_pending_period_owner lr_pending_first
    lr_pending_period_continues lr_pending_period_block lr_pending_period_requests lr_pending_rest
    lr_event_work lr_busy_end lr_pending_arrival lr_pending_size Qdiv Qplus Qmult Qinv
    lr_pending_period_add lr_pending_assign_owner lr_pending_id];
    unfold lr_event_owner_requests; simpl.
  - destruct (Nat.eqb 7 owner) eqn:Howner; cbn in Howner; rewrite Howner; [|apply ps_fifo_nil].
    apply ps_fifo_two. intros time Hdone.
    unfold lr_event_completed, ps_departures, ps_two_prefix in *.
    destruct (Qle_bool (1#2) time) eqn:Hfirst; [|discriminate].
    destruct (Qle_bool 1 time) eqn:Hsecond; simpl in *; [|discriminate].
    rewrite Hfirst; reflexivity.
  - destruct (Nat.eqb 7 owner) eqn:Howner; cbn in Howner; rewrite Howner;
      [apply ps_fifo_singleton|apply ps_fifo_nil].
Qed.

Lemma ps_first_selected : lr_stream_selection ps_arrivals [] ps_first.
Proof. exists []; reflexivity. Qed.
Lemma ps_second_selected : lr_stream_selection ps_arrivals [ps_first] ps_second.
Proof. exists []; reflexivity. Qed.

Lemma ps_service_before_half time : time < 1#2 -> lr_stream_service 2 ps_arrivals ps_departures 7 time == 0.
Proof.
  intros Htime. assert (Hfalse : Qle_bool (1#2) time = false).
  { destruct (Qle_bool (1#2) time) eqn:H; [apply Qle_bool_iff in H; lra|reflexivity]. }
  unfold lr_stream_service, lr_stream_catalogue, ps_arrivals, ps_two_prefix.
  destruct (Qle_bool 0 time); rewrite ?Hfalse; simpl; [|reflexivity].
  change ((if lr_event_completed ps_departures ps_first time then 1 else 0) + 0 == 0).
  unfold lr_event_completed, ps_departures, ps_two_prefix. rewrite Hfalse; reflexivity.
Qed.
Lemma ps_service_half_to_one time : 1#2 <= time -> time < 1 ->
  lr_stream_service 2 ps_arrivals ps_departures 7 time == 1.
Proof.
  intros Hlo Hhi.
  assert (H0 : Qle_bool 0 time = true) by (apply Qle_bool_iff; lra).
  assert (Hhalf : Qle_bool (1#2) time = true) by (apply Qle_bool_iff; exact Hlo).
  assert (Hone : Qle_bool 1 time = false).
  { destruct (Qle_bool 1 time) eqn:H; [apply Qle_bool_iff in H; lra|reflexivity]. }
  unfold lr_stream_service, lr_stream_catalogue, ps_arrivals, ps_two_prefix.
  rewrite H0, Hhalf.
  change ((if lr_event_completed ps_departures ps_first time then 1 else 0) +
    ((if lr_event_completed ps_departures ps_second time then 1 else 0) + 0) == 1).
  unfold lr_event_completed, ps_departures, ps_two_prefix.
  rewrite Hhalf, Hone. simpl. rewrite Hhalf; reflexivity.
Qed.
Lemma ps_service_after_one time : 1 <= time -> lr_stream_service 2 ps_arrivals ps_departures 7 time == 2.
Proof.
  intros Htime.
  assert (H0 : Qle_bool 0 time = true) by (apply Qle_bool_iff; lra).
  assert (Hhalf : Qle_bool (1#2) time = true) by (apply Qle_bool_iff; lra).
  assert (Hone : Qle_bool 1 time = true) by (apply Qle_bool_iff; exact Htime).
  unfold lr_stream_service, lr_stream_catalogue, ps_arrivals, ps_two_prefix.
  rewrite H0, Hhalf.
  change ((if lr_event_completed ps_departures ps_first time then 1 else 0) +
    ((if lr_event_completed ps_departures ps_second time then 1 else 0) + 0) == 2).
  unfold lr_event_completed, ps_departures, ps_two_prefix.
  rewrite Hhalf, Hone. simpl. rewrite Hhalf, Hone; reflexivity.
Qed.

Lemma ps_first_pending_contract : lr_pending_service (1#2) 2
    (lr_stream_selected_block 2 [] ps_first) (lr_stream_service 2 ps_arrivals ps_departures 7).
Proof.
  intros time Hbase Hpending.
  change (lr_stream_service 2 ps_arrivals ps_departures 7 time < 1) in Hpending.
  destruct (Qlt_le_dec time (1#2)) as [Hbefore|Hafter].
  - rewrite ps_service_before_half by assumption.
    change (Qmax 0 (2 * (time - 0 - (1#2))) <= 0).
    rewrite Q.max_l by lra. lra.
  - destruct (Qlt_le_dec time 1) as [Hmiddle|Hlate].
    + rewrite ps_service_half_to_one in Hpending by assumption. lra.
    + rewrite ps_service_after_one in Hpending by assumption. lra.
Qed.
Lemma ps_second_pending_contract : lr_pending_service (1#2) 2
    (lr_stream_selected_block 2 [ps_first] ps_second) (lr_stream_service 2 ps_arrivals ps_departures 7).
Proof.
  intros time Hbase Hpending.
  change (lr_stream_service 2 ps_arrivals ps_departures 7 time < 2) in Hpending.
  destruct (Qlt_le_dec time (1#2)) as [Hbefore|Hafter].
  - rewrite ps_service_before_half by assumption.
    change (Qmax 0 (2 * (time - 0 - (1#2))) <= 0).
    rewrite Q.max_l by lra. lra.
  - destruct (Qlt_le_dec time 1) as [Hmiddle|Hlate].
    + rewrite ps_service_half_to_one by assumption.
      change (Qmax 0 (2 * (time - 0 - (1#2))) <= 1).
      destruct (Qlt_le_dec 0 (2 * (time - 0 - (1#2)))).
      * rewrite Q.max_r by lra. lra.
      * rewrite Q.max_l by lra. lra.
    + rewrite ps_service_after_one in Hpending by assumption. lra.
Qed.

Example ps_selected_owner_is_recomputed : lr_stream_selected_owner 2 [] ps_first = 7%nat.
Proof. reflexivity. Qed.
Example ps_second_owner_extends_first : lr_stream_selected_owner 2 [ps_first] ps_second = 7%nat.
Proof. reflexivity. Qed.
Example ps_first_no_future_request_in_its_observation : ps_arrivals 0 = [ps_first].
Proof. reflexivity. Qed.
Example ps_later_observation_adds_request : ps_arrivals 1 = [ps_first;ps_second].
Proof. reflexivity. Qed.
Example ps_stream_service_uses_observed_prefix :
  lr_stream_service 2 ps_arrivals ps_departures 7 (1#4) == 0 /\
  lr_stream_service 2 ps_arrivals ps_departures 7 (3#4) == 1 /\
  lr_stream_service 2 ps_arrivals ps_departures 7 2 == 2.
Proof. repeat split; reflexivity. Qed.
Example ps_service_coherent :
  lr_stream_service 2 ps_arrivals ps_departures 7 (1#4) <=
  lr_stream_service 2 ps_arrivals ps_departures 7 2.
Proof. apply lr_stream_service_monotone;
  [exact ps_arrivals_coherent|exact ps_departures_coherent|exact ps_arrivals_positive|lra]. Qed.
Example ps_larger_observation_does_not_add_past_service :
  lr_event_owner_service 7 (lr_stream_catalogue 2 ps_arrivals 2) ps_departures (1#4) ==
    lr_stream_service 2 ps_arrivals ps_departures 7 (1#4).
Proof.
  apply lr_stream_service_larger_observation;
    [exact ps_arrivals_coherent|exact ps_arrivals_stable_ids|exact ps_arrivals_visible|
     exact ps_departures_causal|lra].
Qed.
Example ps_equal_rationals_have_equal_service :
  lr_stream_service 2 ps_arrivals ps_departures 7 (3#4) ==
    lr_stream_service 2 ps_arrivals ps_departures 7 (6#8).
Proof.
  apply lr_stream_service_rational_equivalence;
    [exact ps_arrivals_coherent|exact ps_departures_coherent|exact ps_arrivals_positive|reflexivity].
Qed.
Example ps_input_owner_field_is_not_authoritative :
  lr_stream_service 2 ps_arrivals ps_departures 99 2 == 0.
Proof. reflexivity. Qed.
Example ps_first_completed_from_stream_contract : lr_event_completed_by ps_departures ps_first 1.
Proof.
  pose proof (lr_stream_pending_deadline_completion (1#2) 2 ps_arrivals ps_departures [] ps_first
    ltac:(lra) ltac:(lra) ps_arrivals_coherent ps_arrivals_positive ps_departures_fifo
    ps_first_selected ps_first_pending_contract) as H.
  eapply lr_event_completion_time_equiv; [apply lr_departure_coherent_extensional, ps_departures_coherent| |exact H].
  reflexivity.
Qed.
Example ps_second_completed_from_stream_contract : lr_event_completed_by ps_departures ps_second (3#2).
Proof.
  pose proof (lr_stream_pending_deadline_completion (1#2) 2 ps_arrivals ps_departures [ps_first] ps_second
    ltac:(lra) ltac:(lra) ps_arrivals_coherent ps_arrivals_positive ps_departures_fifo
    ps_second_selected ps_second_pending_contract) as H.
  eapply lr_event_completion_time_equiv; [apply lr_departure_coherent_extensional, ps_departures_coherent| |exact H].
  reflexivity.
Qed.

Example ps_stream_contract_supplies_causal_event :
  exists departure, In departure (ps_departures 1) /\ lr_departure_id departure = 7%nat /\
    0 <= lr_departure_time departure /\ lr_departure_time departure <= 1.
Proof.
  destruct (lr_stream_pending_departure_witness (1#2) 2 ps_arrivals ps_departures [] ps_first
    ltac:(lra) ltac:(lra) ps_arrivals_coherent ps_arrivals_positive ps_departures_fifo
    ps_first_selected ps_departures_causal ps_first_pending_contract)
    as [departure [Hin [Hid [Harrival Htime]]]].
  exists departure. repeat split; try assumption.
  eapply Qle_trans; [exact Htime|]. vm_compute; easy.
Qed.

Example ps_later_departure_alone_violates_stream_fifo :
  ~ lr_stream_fifo 2 ps_arrivals (fun _ => [ps_second_departure]).
Proof.
  intros Hfifo. specialize (Hfifo 1 7%nat).
  pose proof (Hfifo [] (lr_pending_assign_owner 7 ps_first)
    [lr_pending_assign_owner 7 ps_second] eq_refl
    (lr_pending_assign_owner 7 ps_second) ltac:(simpl; auto) 1 eq_refl) as Hfalse.
  discriminate.
Qed.

Example ps_arbitrary_future_suffix_cannot_fund_pending_request future departures time :
  lr_event_fifo (lr_event_owner_requests 7 (lr_pending_catalogue 2 (ps_first :: future))) departures ->
  lr_event_completed departures ps_first time = false ->
  lr_event_owner_service 7 (lr_pending_catalogue 2 (ps_first :: future)) departures time == 0.
Proof.
  intros Hfifo Hpending.
  exact (lr_stream_pending_future_irrelevant 2 [] ps_first future departures time Hfifo Hpending).
Qed.

(* A genuinely unbounded arrival stream: every bounded time still has a
   finite prefix.  The size/identity/coherence proofs do not impose a bound
   on the total number of future requests. *)
Definition ps_unbounded_request n := LRPendingRequest n 999 (inject_Z (Z.of_nat n)) 1.
Definition ps_unbounded_count time := Z.to_nat (Z.max 0 (Qfloor time + 1)).
Definition ps_unbounded_arrivals time := map ps_unbounded_request (seq 0 (ps_unbounded_count time)).

Lemma ps_unbounded_count_monotone earlier later : earlier <= later ->
  (ps_unbounded_count earlier <= ps_unbounded_count later)%nat.
Proof.
  intros Htime. pose proof (Qfloor_resp_le _ _ Htime).
  unfold ps_unbounded_count. apply (proj1 (Z2Nat.inj_le
    (Z.max 0 (Qfloor earlier + 1)) (Z.max 0 (Qfloor later + 1))
    (Z.le_max_l _ _) (Z.le_max_l _ _))). lia.
Qed.
Lemma ps_unbounded_coherent : lr_arrival_prefix_coherent ps_unbounded_arrivals.
Proof.
  intros earlier later Htime. pose proof (ps_unbounded_count_monotone earlier later Htime) as Hcount.
  exists (map ps_unbounded_request
    (seq (ps_unbounded_count earlier) (ps_unbounded_count later - ps_unbounded_count earlier))).
  unfold ps_unbounded_arrivals.
  replace (ps_unbounded_count later) with
    (ps_unbounded_count earlier + (ps_unbounded_count later - ps_unbounded_count earlier))%nat at 1 by lia.
  rewrite seq_app, map_app. reflexivity.
Qed.
Lemma ps_unbounded_positive : lr_stream_positive ps_unbounded_arrivals.
Proof.
  intros time. unfold lr_event_positive. apply Forall_forall. intros request Hin.
  apply in_map_iff in Hin as [n [<- Hin]]. simpl. lra.
Qed.
Lemma ps_unbounded_stable_ids : lr_stream_stable_ids ps_unbounded_arrivals.
Proof.
  intros time. unfold lr_event_stable_ids, ps_unbounded_arrivals.
  rewrite map_map. change (NoDup (map (fun n : nat => n) (seq 0 (ps_unbounded_count time)))).
  rewrite map_id. apply seq_NoDup.
Qed.
Lemma ps_unbounded_at_natural n : ps_unbounded_count (inject_Z (Z.of_nat n)) = S n.
Proof.
  unfold ps_unbounded_count. rewrite Qfloor_Z, Z.max_r by lia.
  replace (Z.of_nat n + 1)%Z with (Z.of_nat (S n)) by lia. apply Nat2Z.id.
Qed.
Example ps_no_finite_global_catalogue : forall bound,
  exists time, (bound < length (ps_unbounded_arrivals time))%nat.
Proof.
  intros bound. exists (inject_Z (Z.of_nat bound)).
  unfold ps_unbounded_arrivals. rewrite length_map, length_seq, ps_unbounded_at_natural. lia.
Qed.
Example ps_unbounded_first_selected : lr_stream_selection ps_unbounded_arrivals [] (ps_unbounded_request 0).
Proof. exists []; reflexivity. Qed.
Example ps_unbounded_generated_ids_remain_unique time :
  lr_event_stable_ids (lr_stream_catalogue 1 ps_unbounded_arrivals time).
Proof. apply lr_stream_catalogue_stable_ids, ps_unbounded_stable_ids. Qed.
Example ps_unbounded_empty_departures_are_fifo :
  lr_stream_fifo 1 ps_unbounded_arrivals (fun _ => []).
Proof. intros horizon owner before request after Hsplit later Hin time Hdone. discriminate. Qed.
Example ps_unbounded_arrivals_cannot_mask_eternal_pending :
  ~ lr_pending_service 0 1 (lr_stream_selected_block 1 [] (ps_unbounded_request 0))
    (lr_stream_service 1 ps_unbounded_arrivals (fun _ => []) 0).
Proof.
  intros Hservice.
  destruct (lr_stream_pending_deadline_completion 0 1 ps_unbounded_arrivals (fun _ => [])
    [] (ps_unbounded_request 0) ltac:(lra) ltac:(lra) ps_unbounded_coherent
    ps_unbounded_positive ps_unbounded_empty_departures_are_fifo ps_unbounded_first_selected Hservice)
    as [departure [Hin _]]. contradiction.
Qed.
