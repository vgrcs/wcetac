(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith.
From WcetProof Require Import LRSemantics LRCalculatedTiming LocalRoundTiming CfgLRTiming.
Local Open Scope Q_scope.
Example hit_and_miss_keep_distinct_service_cases :
 cfg_lr_label_event (3#2) LocalCacheHit <> cfg_lr_label_event (3#2) LocalCacheMiss.
Proof. discriminate. Qed.
Example idle_preserves_previous_envelope :
 snd(lr_calculated_next (2,1) (3,9) (cfg_lr_label_event 1 LocalNoAccess)) == 9.
Proof. reflexivity. Qed.
Example pending_envelope_affects_next_fetch :
 fst(lr_calculated_next (2,1) (3,9) (cfg_lr_label_event 1 LocalCacheMiss)) == 10.
Proof. vm_compute; reflexivity. Qed.
Example fractional_fetch_service :
 fst(lr_calculated_next (1#2,1#2) (0,0) (cfg_lr_label_event (3#2) LocalCacheMiss)) == (7#2).
Proof. vm_compute; reflexivity. Qed.
