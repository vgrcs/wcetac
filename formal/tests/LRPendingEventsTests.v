(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Bool Arith.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRPendingEvents.
Import ListNotations.
Local Open Scope Q_scope.

Definition pe_first := LRPendingRequest 7 2 0 1.
Definition pe_second := LRPendingRequest 8 2 (1#2) 2.
Definition pe_other := LRPendingRequest 9 3 0 100.
Definition pe_departure := LRDepartureEvent 7 (1#2).
Definition pe_later_departure := LRDepartureEvent 8 1.
Definition pe_other_departure := LRDepartureEvent 9 0.
Definition pe_trace (t : Q) : list lr_departure_event :=
  if Qle_bool (1#2) t then [pe_departure] else [].
Definition pe_catalogue := [pe_first; pe_other].

Lemma pe_trace_coherent : lr_departure_prefix_coherent pe_trace.
Proof.
  intros earlier later Htime. unfold pe_trace.
  destruct (Qle_bool (1#2) earlier) eqn:He;
    destruct (Qle_bool (1#2) later) eqn:Hl.
  - exists []; reflexivity.
  - apply Qle_bool_iff in He.
    assert (Qle_bool (1#2) later = true) by (apply Qle_bool_iff; lra). congruence.
  - exists [pe_departure]; reflexivity.
  - exists []; reflexivity.
Qed.

Lemma pe_trace_extensional : lr_departure_trace_extensional pe_trace.
Proof.
  intros first second Hequiv. unfold pe_trace.
  destruct (Qle_bool (1#2) first) eqn:Hfirst;
    destruct (Qle_bool (1#2) second) eqn:Hsecond; try reflexivity.
  - apply Qle_bool_iff in Hfirst.
    assert (Qle_bool (1#2) second = true) by (apply Qle_bool_iff; lra). congruence.
  - apply Qle_bool_iff in Hsecond.
    assert (Qle_bool (1#2) first = true) by (apply Qle_bool_iff; lra). congruence.
Qed.

Lemma pe_trace_causal : lr_event_departures_causal pe_catalogue pe_trace.
Proof.
  intros request Hin time departure Hdepart Hid.
  unfold pe_trace in Hdepart. destruct (Qle_bool (1#2) time); [|contradiction].
  destruct Hdepart as [<-|[]].
  destruct Hin as [<-|[<-|[]]]; cbv in Hid |- *; try discriminate; lra.
Qed.

Lemma pe_owner_positive : lr_event_positive (lr_event_owner_requests 2 pe_catalogue).
Proof. repeat constructor; cbv; easy. Qed.

Lemma pe_owner_fifo : lr_event_fifo (lr_event_owner_requests 2 pe_catalogue) pe_trace.
Proof.
  intros before request after Hsplit later Hin time Hcompleted.
  change ([pe_first] = before ++ request :: after) in Hsplit.
  destruct before as [|head rest]; simpl in Hsplit.
  - inversion Hsplit; subst. contradiction.
  - inversion Hsplit. destruct rest; discriminate.
Qed.

Lemma pe_pending_contract : lr_pending_service (1#2) 2
    {| lr_busy_base := 0; lr_busy_work := 1 |}
    (lr_event_owner_service 2 pe_catalogue pe_trace).
Proof.
  intros t Hbase Hpending.
  change ((if lr_event_completed pe_trace pe_first t then 1 else 0) + 0 < 1) in Hpending.
  unfold lr_event_completed, pe_trace in Hpending.
  destruct (Qle_bool (1#2) t) eqn:Hdone.
  - change ((if Qle_bool (1#2) t || false then 1 else 0) + 0 < 1) in Hpending.
    rewrite Hdone in Hpending. simpl in Hpending. lra.
  - assert (Hbefore : t < 1#2).
    { destruct (Qlt_le_dec t (1#2)); [assumption|].
      apply Qle_bool_iff in q. congruence. }
    change (Qmax 0 (2 * (t - 0 - (1#2))) <=
      lr_event_owner_service 2 pe_catalogue pe_trace t).
    unfold lr_event_owner_service, lr_event_owner_requests, pe_catalogue; simpl.
    unfold lr_event_completed, pe_trace. rewrite Hdone; simpl.
    rewrite Q.max_l by lra. lra.
Qed.

Example pe_pending_request_has_no_finish_field :
  lr_pending_arrival pe_first == 0 /\ lr_pending_size pe_first == 1.
Proof. split; reflexivity. Qed.

Example pe_no_completion_before_departure :
  lr_event_completed pe_trace pe_first (1#4) = false.
Proof. reflexivity. Qed.

Example pe_completion_at_departure :
  lr_event_completed pe_trace pe_first (1#2) = true.
Proof. reflexivity. Qed.

Example pe_completion_at_equivalent_rational :
  lr_event_completed_by pe_trace pe_first (2#4).
Proof.
  eapply lr_event_completion_time_equiv with (first := 1#2);
    [exact pe_trace_extensional| |].
  - change (1#2 == 2#4); reflexivity.
  - apply lr_event_completed_spec; reflexivity.
Qed.

Example pe_completion_persists : lr_event_completed_by pe_trace pe_first 10.
Proof.
  eapply lr_event_completion_persistent with (earlier := 1#2).
  - exact pe_trace_coherent.
  - lra.
  - apply lr_event_completed_spec; reflexivity.
Qed.

Example pe_other_owner_does_not_count :
  lr_event_owner_service 2 pe_catalogue (fun _ => [pe_other_departure]) 1 == 0.
Proof. reflexivity. Qed.

Example pe_unknown_id_does_not_count :
  lr_event_owner_service 2 pe_catalogue (fun _ => [LRDepartureEvent 99 0]) 1 == 0.
Proof. reflexivity. Qed.

Example pe_future_departure_does_not_count :
  lr_event_owner_service 2 pe_catalogue (fun _ => [pe_departure]) (1#4) == 0.
Proof. reflexivity. Qed.

Example pe_duplicate_departure_does_not_double_work :
  lr_event_owner_service 2 pe_catalogue
    (fun _ => [pe_departure; pe_departure]) 1 == 1.
Proof. reflexivity. Qed.

Example pe_duplicate_trace_has_same_service t :
  lr_event_owner_service 2 pe_catalogue (fun time => pe_trace time ++ pe_trace time) t ==
    lr_event_owner_service 2 pe_catalogue pe_trace t.
Proof. apply lr_event_duplicate_departures_no_extra_service. Qed.

Example pe_catalogue_ids_unique : lr_event_stable_ids pe_catalogue.
Proof. repeat constructor; simpl; intuition discriminate. Qed.

Example pe_duplicate_catalogue_id_invalid :
  ~ lr_event_stable_ids [pe_first; LRPendingRequest 7 3 0 100].
Proof. intros H; inversion H; subst. apply H2; simpl; auto. Qed.

Example pe_owner_membership_is_derived :
  In pe_first pe_catalogue /\ lr_pending_owner pe_first = 2%nat.
Proof. apply (lr_event_owner_member 2 pe_catalogue pe_first). simpl; auto. Qed.

Example pe_service_monotone :
  lr_event_owner_service 2 pe_catalogue pe_trace (1#4) <=
    lr_event_owner_service 2 pe_catalogue pe_trace (3#4).
Proof.
  apply lr_event_served_monotone; [exact pe_owner_positive|exact pe_trace_coherent|lra].
Qed.

Example pe_pending_contract_proves_departure :
  lr_event_completed_by pe_trace pe_first 1.
Proof.
  pose proof (lr_event_pending_deadline_completion (1#2) 2 2 pe_catalogue
    [] pe_first [] pe_trace 0 ltac:(lra) ltac:(lra) eq_refl
    pe_owner_positive pe_owner_fifo pe_pending_contract) as H.
  eapply lr_event_completion_time_equiv; [exact pe_trace_extensional| |exact H].
  reflexivity.
Qed.

Example pe_causal_bounded_departure :
  exists departure, In departure (pe_trace 1) /\
    lr_departure_id departure = 7%nat /\
    0 <= lr_departure_time departure /\ lr_departure_time departure <= 1.
Proof.
  destruct (lr_event_pending_departure_witness (1#2) 2 2 pe_catalogue
    [] pe_first [] pe_trace 0 ltac:(lra) ltac:(lra) eq_refl
    pe_owner_positive pe_owner_fifo pe_trace_causal pe_pending_contract)
    as [departure [Hin [Hid [Harrival Htime]]]].
  exists departure. repeat split; try assumption.
  eapply Qle_trans; [exact Htime|]. vm_compute; easy.
Qed.

Example pe_extended_recurrence_completion :
  lr_event_completed_by pe_trace pe_first
    (lr_finish (1#2) 2 0
      (lr_busy_deadline (1#2) 2 {| lr_busy_base := -(1#2); lr_busy_work := 0 |}) 1).
Proof.
  eapply lr_event_pending_extended_completion with
    (previous := {| lr_busy_base := -(1#2); lr_busy_work := 0 |})
    (owner := 2%nat) (requests := pe_catalogue) (before := []) (after := []).
  - lra.
  - lra.
  - reflexivity.
  - exact pe_owner_positive.
  - exact pe_owner_fifo.
  - exact pe_trace_extensional.
  - reflexivity.
  - exact pe_pending_contract.
Qed.

Example pe_fifo_prevents_later_packet_shortcut :
  ~ lr_event_fifo [pe_first; pe_second] (fun _ => [pe_later_departure]).
Proof.
  intros Hfifo.
  pose proof (Hfifo [] pe_first [pe_second] eq_refl pe_second
    ltac:(simpl; auto) 1 eq_refl) as H. discriminate.
Qed.

Example pe_zero_size_is_outside_positive_profile :
  ~ lr_event_positive [LRPendingRequest 7 2 0 0].
Proof. intros H; inversion H; subst; cbv in H2; easy. Qed.

Example pe_eternally_pending_zero_service_violates_contract :
  ~ lr_pending_service (1#2) 2
    {| lr_busy_base := 0; lr_busy_work := 1 |}
    (lr_event_owner_service 2 pe_catalogue (fun _ => [])).
Proof.
  intros Hservice.
  pose proof (lr_event_pending_deadline_completion (1#2) 2 2 pe_catalogue
    [] pe_first [] (fun _ => []) 0 ltac:(lra) ltac:(lra) eq_refl pe_owner_positive)
    as Hcomplete.
  assert (Hfifo : lr_event_fifo (lr_event_owner_requests 2 pe_catalogue) (fun _ => [])).
  { intros before request after Hsplit later Hin time Hdone. discriminate. }
  specialize (Hcomplete Hfifo Hservice).
  destruct Hcomplete as [departure [Hin _]]. contradiction.
Qed.
