(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Discrete-time pending-service contract. Unlike the literal busy-interval
   clause audited in LRPaperBusyBoundary, it continues while the selected
   owner prefix is unfinished. This additional scope is explicit, not derived
   from the printed interval clause. No service between integer ticks is
   assumed. Fractional deadlines are rounded outward once at observation. *)
From Stdlib Require Import QArith Qminmax Qround Lqa Lia Lists.List.
From WcetProof Require Import LRArithmetic LRService LRUnitService LROwnerContinuation.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_discrete_pending_service theta rho block (served : Q -> Q) :=
  forall tick : Z, lr_busy_base block <= inject_Z tick ->
    served (inject_Z tick) < lr_busy_work block ->
    Qmax 0 (rho * (inject_Z tick - lr_busy_base block - theta)) <=
      served (inject_Z tick).

Theorem lr_discrete_reaches_work theta rho block served :
  0 <= theta -> 0 < rho -> 0 <= lr_busy_work block ->
  lr_discrete_pending_service theta rho block served ->
  lr_busy_work block <=
    served (inject_Z (Qceiling (lr_busy_deadline theta rho block))).
Proof.
  intros Htheta Hr Hw Hservice.
  pose proof (Qle_ceiling (lr_busy_deadline theta rho block)) as Hround.
  assert (Hbase : lr_busy_base block <= lr_busy_deadline theta rho block).
  { unfold lr_busy_deadline, lr_busy_end, Qdiv.
    pose proof (Qinv_le_0_compat rho ltac:(lra)) as Hinv.
    pose proof (Qmult_le_0_compat _ _ Hw Hinv). lra. }
  assert (Hidentity : rho * (lr_busy_deadline theta rho block -
      lr_busy_base block - theta) == lr_busy_work block).
  { unfold lr_busy_deadline, lr_busy_end. field; lra. }
  assert (Hcurve : lr_busy_work block <= rho *
    (inject_Z (Qceiling (lr_busy_deadline theta rho block)) -
      lr_busy_base block - theta)).
  { rewrite <- Hidentity at 1. setoid_rewrite Qmult_comm; apply Qmult_le_compat_r; lra. }
  destruct (Qlt_le_dec
    (served (inject_Z (Qceiling (lr_busy_deadline theta rho block))))
    (lr_busy_work block)) as [Hpending|Hdone]; [|exact Hdone].
  specialize (Hservice (Qceiling (lr_busy_deadline theta rho block)) ltac:(lra) Hpending).
  pose proof (Q.le_max_r 0 (rho *
    (inject_Z (Qceiling (lr_busy_deadline theta rho block)) -
      lr_busy_base block - theta))). lra.
Qed.

Theorem lr_discrete_unit_recurrence {Request : Type}
    (size : Request -> Q) (delivered : Request -> Q -> Q)
    before r after theta rho previous arrival
    (departure : Request -> Q -> Prop) :
  0 <= theta -> 0 < rho -> 0 <= unit_work size (before ++ [r]) ->
  unit_accounting size delivered (before ++ r :: after) ->
  unit_fifo size delivered (before ++ r :: after) ->
  lr_busy_work (lr_busy_extend rho previous arrival (size r)) ==
    unit_work size (before ++ [r]) ->
  lr_discrete_pending_service theta rho
    (lr_busy_extend rho previous arrival (size r))
    (unit_service delivered (before ++ r :: after)) ->
  (forall tick : Z, delivered r (inject_Z tick) == size r ->
    exists f, departure r f /\ f <= inject_Z tick) ->
  exists f, departure r f /\
    f <= inject_Z (Qceiling
      (lr_finish theta rho arrival (lr_busy_deadline theta rho previous) (size r))).
Proof.
  intros Htheta Hr Hw Ha Hfifo Hwork Hservice Hdeparture.
  set (block := lr_busy_extend rho previous arrival (size r)).
  assert (Hnonneg : 0 <= lr_busy_work block).
  { unfold block; rewrite Hwork; exact Hw. }
  pose proof (lr_discrete_reaches_work theta rho block
    (unit_service delivered (before ++ r :: after))
    Htheta Hr Hnonneg Hservice) as Hthreshold.
  assert (Hprefix : unit_work size (before ++ [r]) <= unit_service delivered
    (before ++ r :: after) (inject_Z (Qceiling (lr_busy_deadline theta rho block)))).
  { unfold block in Hthreshold. rewrite Hwork in Hthreshold. exact Hthreshold. }
  destruct (Hdeparture (Qceiling (lr_busy_deadline theta rho block))
    (unit_prefix_threshold size delivered before r after _ Ha Hfifo Hprefix))
    as [f [Hf Htime]].
  exists f; split; [exact Hf|].
  unfold block in Htime. rewrite lr_busy_extend_deadline in Htime. exact Htime.
Qed.
Print Assumptions lr_discrete_reaches_work.
Print Assumptions lr_discrete_unit_recurrence.

(* Inclusive service cycles [base, cycle] are observed at boundary cycle+1.
   This contract credits ONLY the selected owner's delivered units and
   continues while any owned request remains pending. It deliberately does
   not assert that the paper's busy-interval-only clause implies continuation. *)
Definition lr_cycle_owner_service {Request : Type}
    (size : Request -> Q) (delivered : Request -> Q -> Q)
    theta rho (base : Z) requests :=
  forall cycle : Z, (base <= cycle)%Z ->
    (exists r, In r requests /\
       delivered r (inject_Z (cycle+1)) < size r) ->
    Qmax 0 (rho * (inject_Z (cycle-base+1) - theta)) <=
      unit_service delivered requests (inject_Z (cycle+1)).

Theorem lr_cycle_owner_prefix_pending {Request : Type}
    (size : Request -> Q) (delivered : Request -> Q -> Q)
    theta rho base block prefix suffix :
  0 <= theta -> 0 < rho ->
  lr_busy_base block == inject_Z base ->
  lr_busy_work block == unit_work size prefix ->
  unit_accounting size delivered (prefix ++ suffix) ->
  lr_cycle_owner_service size delivered theta rho base (prefix ++ suffix) ->
  lr_discrete_pending_service theta rho block
    (unit_service delivered (prefix ++ suffix)).
Proof.
  intros Htheta Hr Hbase Hwork Ha Howner tick Htick Hpending.
  assert (Hge : (base <= tick)%Z).
  { rewrite Zle_Qle. rewrite <- Hbase. exact Htick. }
  destruct (Z.eq_dec tick base) as [->|Hne].
  - assert (Hnonneg : 0 <= unit_service delivered (prefix ++ suffix) (inject_Z base)).
    { apply owner_service_nonnegative.
      intros r Hin. apply Ha; exact Hin. }
    apply Q.max_lub; [exact Hnonneg|].
    rewrite Hbase. assert (Hprod : rho * (inject_Z base - inject_Z base - theta) <= 0).
    { setoid_replace (rho * (inject_Z base - inject_Z base - theta))
        with ((-theta)*rho) by ring.
      pose proof (Qmult_le_0_compat theta rho Htheta ltac:(lra)); nra. }
    lra.
  - assert (Htail : 0 <= unit_service delivered suffix (inject_Z tick)).
    { apply owner_service_nonnegative.
      intros r Hin. apply Ha. apply in_or_app; right; exact Hin. }
    assert (Hwitness : exists r, In r (prefix ++ suffix) /\
        delivered r (inject_Z tick) < size r).
    { rewrite unit_service_app, Hwork in Hpending.
      destruct (owner_insufficient_service_witness size delivered prefix
        (inject_Z tick) ltac:(lra)) as [r [Hin Hless]].
      exists r; split; [apply in_or_app; left; exact Hin|exact Hless]. }
    specialize (Howner (tick-1)%Z ltac:(lia)).
    replace (tick-1+1)%Z with tick in Howner by lia.
    specialize (Howner Hwitness).
    replace (tick-1-base+1)%Z with (tick-base)%Z in Howner by lia.
    replace (tick-base)%Z with (tick + -base)%Z in Howner by lia. rewrite inject_Z_plus, inject_Z_opp in Howner. rewrite Hbase. exact Howner.
Qed.

Theorem lr_cycle_owner_unit_recurrence {Request : Type}
    (size : Request -> Q) (delivered : Request -> Q -> Q)
    before r after theta rho previous arrival base
    (departure : Request -> Q -> Prop) :
  0 <= theta -> 0 < rho -> 0 <= unit_work size (before ++ [r]) ->
  unit_accounting size delivered (before ++ r :: after) ->
  unit_fifo size delivered (before ++ r :: after) ->
  lr_busy_base (lr_busy_extend rho previous arrival (size r)) == inject_Z base ->
  lr_busy_work (lr_busy_extend rho previous arrival (size r)) ==
    unit_work size (before ++ [r]) ->
  lr_cycle_owner_service size delivered theta rho base (before ++ r :: after) ->
  (forall tick : Z, delivered r (inject_Z tick) == size r ->
    exists f, departure r f /\ f <= inject_Z tick) ->
  exists f, departure r f /\
    f <= inject_Z (Qceiling
      (lr_finish theta rho arrival (lr_busy_deadline theta rho previous) (size r))).
Proof.
  intros Htheta Hr Hw Ha Hfifo Hbase Hwork Howner Hdeparture.
  eapply lr_discrete_unit_recurrence; eauto.
  assert (Heq : before ++ r :: after = (before ++ [r]) ++ after).
  { rewrite <- app_assoc. reflexivity. }
  rewrite Heq in Ha, Howner |- *.
  eapply lr_cycle_owner_prefix_pending; eauto.
Qed.
Print Assumptions lr_cycle_owner_prefix_pending.
Print Assumptions lr_cycle_owner_unit_recurrence.
