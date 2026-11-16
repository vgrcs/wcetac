(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import LocalRoundTiming LRLabelCharges.
Import ListNotations.
Local Open Scope Q_scope.
Example understated_miss_charge_rejected :
 Qle_bool (local_round_charge (lr_label_delay 2 (1#2) 1) LocalCacheMiss) 3=false.
Proof. vm_compute; reflexivity. Qed.
Example hit_uses_no_shared_service_charge :
 local_round_charge (lr_label_delay 2 (1#2) 1) LocalCacheHit == 1.
Proof. reflexivity. Qed.
Example mixed_round_charges :
 local_round_charge_sum (lr_label_delay 2 (1#2) 1)
 [LocalNoAccess;LocalCacheMiss;LocalCacheHit;LocalCacheMiss] == 10.
Proof. vm_compute; reflexivity. Qed.
