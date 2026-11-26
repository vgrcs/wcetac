(* SPDX-License-Identifier: BSD-3-Clause
   An explicit conservative time adapter. One observation tick is added to
   latency; service credit is unchanged and no interpolation is assumed.
   This theorem does not change any analyzer model or certificate parameter. *)
From Stdlib Require Import QArith Qminmax Qround Lqa.
From WcetProof Require Import LRService LRCompletion LRDiscreteService.
Local Open Scope Q_scope.
Theorem lr_discrete_dense_one_tick theta rho block served :
 0<=theta -> 0<=rho ->
 (forall t,0<=served t) ->
 (forall a b,a<=b -> served a<=served b) ->
 lr_discrete_pending_service theta rho block served ->
 lr_pending_service (theta+1) rho block served.
Proof.
 intros Htheta Hr Hnonnegative Hmono Hdiscrete t Hbase Hpending.
 pose proof (Qfloor_le t) as Hfloor.
 pose proof (Qlt_floor t) as Hceil.
 rewrite inject_Z_plus in Hceil; change (inject_Z 1) with 1 in Hceil.
 pose proof (Hmono _ _ Hfloor) as Hcredit.
 destruct (Qlt_le_dec (inject_Z (Qfloor t)) (lr_busy_base block)) as [Hearly|Hstart].
 - apply Q.max_lub; [apply Hnonnegative|].
   pose proof (Hnonnegative t).
   assert (t-lr_busy_base block-(theta+1)<=0) by lra.
   assert (rho*(t-lr_busy_base block-(theta+1))<=0) by nra.
   lra.
 - specialize (Hdiscrete (Qfloor t) Hstart ltac:(lra)).
   apply Q.max_lub; [apply Hnonnegative|].
   pose proof (Q.le_max_r 0 (rho*(inject_Z (Qfloor t)-lr_busy_base block-theta))).
   assert (rho*(t-lr_busy_base block-(theta+1))<=
     rho*(inject_Z (Qfloor t)-lr_busy_base block-theta)) by nra.
   lra.
Qed.
Print Assumptions lr_discrete_dense_one_tick.
