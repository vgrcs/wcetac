(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Request identity is the stream index. History records are projections for
   arrival demand only; equal projections do not identify occurrences. *)
From Stdlib Require Import List Arith ZArith Lia QArith Qminmax Lqa.
From WcetProof Require Import LRHistory LRIntervalDemand LRCycleBusy LRDiscreteService
  LRUnitService LRGrowingStream.
Import ListNotations.
Local Open Scope Q_scope.
Definition lr_indexed_owner stream n base last :=
  filter (fun id => Qle_bool (inject_Z base) (lr_request_arrival (stream id)) &&
    Qle_bool (lr_request_arrival (stream id)) (inject_Z last)) (seq 0 n).
Definition lr_indexed_stream_pending_service theta rho stream (delivered : nat -> Q -> Q) :=
  forall n tick, lr_stream_cut stream n tick ->
  forall base last, lr_cycle_maximal rho (lr_stream_prefix stream n) base last ->
    inject_Z base <= inject_Z tick ->
    (exists id, In id (lr_indexed_owner stream n base last) /\
      delivered id (inject_Z tick) < lr_request_size (stream id)) ->
    Qmax 0 (rho*(inject_Z tick-inject_Z base-theta)) <=
      unit_service delivered (lr_indexed_owner stream n base last) (inject_Z tick).

Lemma lr_indexed_owner_projection stream n base last :
  map stream (lr_indexed_owner stream n base last) =
    lr_requests_between (inject_Z base) (inject_Z last) (lr_stream_prefix stream n).
Proof.
  unfold lr_indexed_owner,lr_stream_prefix. generalize (seq 0 n) as ids.
  intros ids. induction ids as [|id ids IH]; [reflexivity|].
  unfold lr_requests_between,lr_requests_from in *. cbn [filter map].
  destruct (Qle_bool (inject_Z base) (lr_request_arrival (stream id))) eqn:El;
    destruct (Qle_bool (lr_request_arrival (stream id)) (inject_Z last)) eqn:Eh;
    simpl; try rewrite Eh; rewrite IH; reflexivity.
Qed.
Lemma lr_indexed_service_projection (stream : nat -> lr_history_request)
    (delivered : lr_history_request -> Q -> Q) (indexed : nat -> Q -> Q) ids t :
  (forall id time, indexed id time == delivered (stream id) time) ->
  unit_service indexed ids t == unit_service delivered (map stream ids) t.
Proof. intros H. induction ids; simpl; [reflexivity|]. rewrite H,IHids; reflexivity. Qed.

(* Compatibility is necessary: identical history records cannot carry distinct
   service values through a record-keyed function. No injectivity is silently
   assumed, and no finish field is repurposed as identity. *)
Theorem lr_indexed_legacy_service_equivalence theta rho stream delivered indexed :
  (forall id time, indexed id time == delivered (stream id) time) ->
  (lr_indexed_stream_pending_service theta rho stream indexed <->
   lr_stream_pending_service theta rho stream delivered).
Proof.
  intros Hcredit. split.
  - intros H n tick Hcut base last Hmax Hbase [r [Hin Hp]].
    rewrite <- lr_indexed_owner_projection in Hin.
    apply in_map_iff in Hin as [id [<- Hid]].
    assert (Hpending : indexed id (inject_Z tick) < lr_request_size (stream id))
      by (rewrite Hcredit; exact Hp).
    specialize (H n tick Hcut base last Hmax Hbase ltac:(exists id; auto)).
    rewrite (lr_indexed_service_projection stream delivered indexed _ _ Hcredit),
      lr_indexed_owner_projection in H. exact H.
  - intros H n tick Hcut base last Hmax Hbase [id [Hin Hp]].
    rewrite Hcredit in Hp.
    assert (Hmember : In (stream id) (lr_requests_between (inject_Z base) (inject_Z last)
      (lr_stream_prefix stream n))).
    { rewrite <- lr_indexed_owner_projection. apply in_map; exact Hin. }
    specialize (H n tick Hcut base last Hmax Hbase ltac:(exists (stream id); auto)).
    rewrite (lr_indexed_service_projection stream delivered indexed _ _ Hcredit),
      lr_indexed_owner_projection. exact H.
Qed.

Lemma lr_nonnegative_service {A} (delivered : A -> Q -> Q) requests time :
  (forall r, In r requests -> 0 <= delivered r time) -> 0 <= unit_service delivered requests time.
Proof.
  induction requests as [|r rest IH]; intros H; [apply Qle_refl|].
  change (0 <= delivered r time + unit_service delivered rest time).
  pose proof (H r (or_introl eq_refl)).
  assert (0 <= unit_service delivered rest time) by (apply IH; intros; apply H; right; assumption).
  lra.
Qed.

Theorem lr_cycle_to_boundary_owner {A} (size : A -> Q) (delivered : A -> Q -> Q)
    theta rho base requests :
  0 <= theta -> 0 <= rho -> (forall r t, In r requests -> 0 <= delivered r t) ->
  lr_cycle_owner_service size delivered theta rho base requests ->
  forall tick, (base <= tick)%Z ->
    (exists r, In r requests /\ delivered r (inject_Z tick) < size r) ->
    Qmax 0 (rho*(inject_Z tick-inject_Z base-theta)) <=
      unit_service delivered requests (inject_Z tick).
Proof.
  intros Htheta Hr Hnonnegative Hservice tick Htick Hp.
  destruct (Z.eq_dec base tick) as [E|E].
  - subst tick. assert (Hcurve : Qmax 0 (rho*(inject_Z base-inject_Z base-theta)) == 0).
    { apply Q.max_l. nra. }
    rewrite Hcurve. apply lr_nonnegative_service. intros; apply Hnonnegative; assumption.
  - specialize (Hservice (tick-1)%Z ltac:(lia)).
    replace (tick-1+1)%Z with tick in Hservice by lia. specialize (Hservice Hp).
    assert (Etime : inject_Z (tick-1-base+1) == inject_Z tick-inject_Z base).
    { replace (tick-1-base+1)%Z with (tick + -base)%Z by lia.
      rewrite inject_Z_plus,inject_Z_opp; reflexivity. }
    rewrite Etime in Hservice; exact Hservice.
Qed.
Print Assumptions lr_indexed_legacy_service_equivalence.
Print Assumptions lr_cycle_to_boundary_owner.
