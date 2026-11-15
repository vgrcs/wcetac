(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Discrete-time pending-service contract. Unlike the literal busy-interval
   clause audited in LRPaperBusyBoundary, it continues while the selected
   owner prefix is unfinished. This additional scope is explicit, not derived
   from the printed interval clause. No service between integer ticks is
   assumed. Fractional deadlines are rounded outward once at observation. *)
From Stdlib Require Import QArith Qminmax Qround Lqa Lists.List.
From WcetProof Require Import LRArithmetic LRService LRUnitService.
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
