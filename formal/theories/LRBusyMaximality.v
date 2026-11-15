(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Rational-time arrival busy periods, right-maximality at a strict restart.
   Uses the existing executable partition's virtual-period predicate and
   arrival-only image. No actual completion is assumed. Discrete Akesson
   indexing and full-stream left-boundary uniqueness remain separate. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List.
From WcetProof Require Import LRService LRHistory LRPendingEvents LRPendingOwnership.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_right_maximal rho base endpoint (demand : Q -> Q) :=
  (forall t, base <= t -> t <= endpoint -> rho*(t-base) <= demand t) /\
  (forall later, endpoint < later ->
    exists t, endpoint < t /\ t <= later /\ demand t < rho*(t-base)).

Lemma busy_arrived_nonnegative requests t :
  lr_history_positive requests -> 0 <= lr_history_arrived requests t.
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [lra|].
  inversion H; subst. specialize (IH H3).
  destruct (Qle_bool (lr_request_arrival r) t); lra.
Qed.
Lemma busy_arrived_upper requests t :
  lr_history_positive requests -> lr_history_arrived requests t <= lr_history_work requests.
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [lra|].
  inversion H; subst. specialize (IH H3).
  destruct (Qle_bool (lr_request_arrival r) t); lra.
Qed.
Lemma busy_no_arrivals requests t :
  (forall r, In r requests -> t < lr_request_arrival r) ->
  lr_history_arrived requests t == 0.
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [reflexivity|].
  assert (Hfirst := H r (or_introl eq_refl)).
  assert (E : Qle_bool (lr_request_arrival r) t = false).
  { destruct (Qle_bool (lr_request_arrival r) t) eqn:E; [|reflexivity].
    apply Qle_bool_iff in E. exfalso; lra. }
  rewrite E, IH; [ring|]. intros q Hq. apply H; right; exact Hq.
Qed.

Theorem busy_period_right_maximal rho period suffix nextArrival :
  0 < rho -> lr_virtual_busy_period rho period ->
  lr_history_positive (lr_period_requests period) -> lr_history_positive suffix ->
  lr_busy_end rho (lr_period_block period) < nextArrival ->
  (forall r, In r suffix -> nextArrival <= lr_request_arrival r) ->
  lr_right_maximal rho (lr_period_base period)
    (lr_busy_end rho (lr_period_block period))
    (lr_history_arrived (lr_period_requests period ++ suffix)).
Proof.
  intros Hr Hvirtual Hp Hsuffix Hgap Harrivals. split.
  - intros t Hb He. rewrite lr_history_arrived_app.
    pose proof (lr_virtual_period_busy_demand rho period Hr Hvirtual Hp t Hb He).
    pose proof (busy_arrived_nonnegative suffix t Hsuffix). lra.
  - intros later Hlater.
    assert (Hbetween : exists t,
      lr_busy_end rho (lr_period_block period) < t /\ t <= later /\ t < nextArrival).
    { destruct (Qlt_le_dec later nextArrival).
      - exists ((lr_busy_end rho (lr_period_block period)+later)*(1#2)). repeat split; lra.
      - exists ((lr_busy_end rho (lr_period_block period)+nextArrival)*(1#2)). repeat split; lra. }
    destruct Hbetween as [t [Ht [Hl Hnext]]]. exists t. split; [exact Ht|].
    split; [exact Hl|]. rewrite lr_history_arrived_app.
    rewrite (busy_no_arrivals suffix t) by (intros r Hin; specialize (Harrivals r Hin); lra).
    pose proof (busy_arrived_upper (lr_period_requests period) t Hp) as Hupper.
    assert (Hidentity : rho *
      (lr_busy_end rho (lr_period_block period) - lr_period_base period) ==
      lr_history_work (lr_period_requests period)).
    { unfold lr_busy_end, lr_period_block; simpl. field; lra. }
    nra.
Qed.

Theorem busy_last_period_right_maximal rho period :
  0 < rho -> lr_virtual_busy_period rho period ->
  lr_history_positive (lr_period_requests period) ->
  lr_right_maximal rho (lr_period_base period)
    (lr_busy_end rho (lr_period_block period))
    (lr_history_arrived (lr_period_requests period)).
Proof.
  intros Hr Hv Hp.
  rewrite <- (app_nil_r (lr_period_requests period)).
  eapply busy_period_right_maximal with
    (nextArrival := lr_busy_end rho (lr_period_block period) + 1);
    [exact Hr|exact Hv|exact Hp|constructor|lra|].
  intros r Hin; contradiction.
Qed.

(* An exact endpoint arrival must extend the same computed period. *)
Theorem busy_endpoint_tie_continues rho period request :
  lr_request_arrival request == lr_busy_end rho (lr_period_block period) ->
  lr_period_continues rho period request = true.
Proof. intros H. unfold lr_period_continues. apply Qle_bool_iff. lra. Qed.

Theorem busy_restart_right_maximal rho period request rest :
  0 < rho -> lr_virtual_busy_period rho period ->
  lr_history_positive (lr_period_requests period) ->
  lr_history_positive (request :: rest) ->
  lr_history_arrival_ordered (request :: rest) ->
  lr_period_continues rho period request = false ->
  lr_right_maximal rho (lr_period_base period)
    (lr_busy_end rho (lr_period_block period))
    (lr_history_arrived (lr_period_requests period ++ request :: rest)).
Proof.
  intros Hr Hv Hp Hs Ho Hrestart.
  eapply busy_period_right_maximal with (nextArrival := lr_request_arrival request); eauto.
  - exact (lr_period_restart_has_gap rho period request Hrestart).
  - intros r [<-|Hin]; [apply Qle_refl|].
    eapply (Ho [] request rest); [reflexivity|exact Hin].
Qed.

(* Pending requests contain no finish field; the existing partition-image
   proof transports validity for ANY dummy assignment, which is never used. *)
Theorem pending_period_virtual_image rho requests period :
  In period (lr_pending_partition rho requests) ->
  lr_virtual_busy_period rho (lr_pending_period_image (fun _ => 0) period).
Proof.
  intros Hin.
  pose proof (lr_history_partition_virtual rho
    (map (lr_pending_history_image (fun _ => 0)) requests)) as Hvirtual.
  rewrite <- lr_pending_partition_history_image in Hvirtual.
  apply Forall_forall with (x := lr_pending_period_image (fun _ => 0) period) in Hvirtual.
  - exact Hvirtual.
  - apply in_map; exact Hin.
Qed.
Print Assumptions busy_restart_right_maximal.
Print Assumptions pending_period_virtual_image.
