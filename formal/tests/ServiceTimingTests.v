(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import ServiceInterfaces ServiceTiming LocalRoundTiming
 LocalServiceInterface LRSemantics LRCalculatedTiming CfgServiceTiming.
Import ListNotations.
Local Open Scope Q_scope.

Example local_fractional_charge : local_round_charge (3#2) LocalCacheMiss == (3#2).
Proof. vm_compute; reflexivity. Qed.
Example local_trace_unchanged :
 service_timed_trace local_service_timing 2 0
 (local_round_charge_sum 2 [LocalCacheMiss;LocalCacheHit]) 3.
Proof.
 apply local_service_trace_adapter.
 eapply local_round_trace_cons with (middle:=Qmax (0+1) 2).
 - constructor; lra.
 - replace 3 with (Qmax (0+1) 2 + 1) by reflexivity.
   econstructor; [constructor|constructor].
Qed.
Example lr_history_changes_charge :
 lr_calculated_charges (0,1) [LRServiceRequest 1] (0,0) == 1 /\
 lr_calculated_charges (0,1) [LRServiceRequest 1] (0,10) == 11.
Proof. split; vm_compute; reflexivity. Qed.
Example lr_idle_preserves_history : lr_calculated_next (0,1) (0,10) LRServiceIdle = (1,10).
Proof. reflexivity. Qed.
Example lr_fractional_charge :
 lr_calculated_charges (1#2,1#2) [LRServiceRequest 1] (0,0) == (5#2).
Proof. vm_compute; reflexivity. Qed.
Example lr_sequential_charge :
 lr_calculated_charges (1,1) [LRServiceRequest 1;LRServiceIdle;LRServiceRequest 1] (0,0) == 5.
Proof. vm_compute; reflexivity. Qed.
Example local_progress_not_vacuous :
 ~ @local_pending_service nat (fun _ _ => True) (fun _ _ _ => False) 2.
Proof. intros [_ [_ H]]; destruct (H 0%nat 0 I) as [finish Hfalse]; exact Hfalse. Qed.
Print Assumptions local_trace_unchanged.
Print Assumptions lr_history_changes_charge.
Print Assumptions local_progress_not_vacuous.
