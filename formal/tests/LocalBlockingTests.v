(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith Qminmax Lqa.
From WcetProof Require Import LocalBlockingService CfgBlockingService LocalRoundTiming.
Local Open Scope Q_scope.
Example blocking_fractional : blocking_completion (3#2) 7 10 (10+(3#2)).
Proof. do 2 eexists; repeat split; constructor; lra. Qed.
Example blocking_zero_delay : blocking_completion 0 7 10 (10+0).
Proof. do 2 eexists; repeat split; constructor; lra. Qed.
Example blocking_no_early_finish : ~blocking_completion (3#2) 7 10 11.
Proof. intro H; pose proof (blocking_completion_exact _ _ _ _ H) as Heq; vm_compute in Heq; discriminate. Qed.
Example blocking_no_negative_latency : ~blocking_completion (-1) 7 10 9.
Proof. intros [queued [ready [Ha [Hp Hd]]]]; inversion Ha; subst; inversion Hp; subst; lra. Qed.
Example blocking_no_wrong_identity :
 ~blocking_step (3#2) (BlockingReady 7 10 (10+(3#2)))
 (BlockingDepart 8 10 (10+(3#2))) (BlockingIdle (10+(3#2))).
Proof. intro H; inversion H. Qed.
Example blocking_no_concurrent_submit :
 ~blocking_step (3#2) (BlockingQueued 7 10) (BlockingSubmit 8 10) (BlockingQueued 8 10).
Proof. intro H; inversion H. Qed.
Example blocking_hit_uses_one_round : blocking_round_finish (3#2) 10 LocalCacheHit=10+1.
Proof. reflexivity. Qed.
Example blocking_miss_covers_service : (10+(3#2)) <= blocking_round_finish (3#2) 10 LocalCacheMiss.
Proof. apply Q.le_max_r. Qed.
