(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith Lqa.
From WcetProof Require Import LRService LRSemantics LRResidualTiming.
Local Open Scope Q_scope.
Definition residual_ahead := {|lr_service_clock:=3;
 lr_service_block:={|lr_busy_base:=8;lr_busy_work:=1|}|}.
Example zero_residual_allows_envelope_ahead_of_actual_clock :
 lr_residual_gamma 0 1 9 0 residual_ahead.
Proof. split; vm_compute; discriminate. Qed.
Example actual_envelope_is_not_reset :
 lr_service_envelope 0 1 residual_ahead == 9.
Proof. vm_compute; reflexivity. Qed.
Example zero_residual_request_charge :
 lr_residual_charge 0 1 0 (LRServiceRequest 1) == 1.
Proof. vm_compute; reflexivity. Qed.
Example possible_response_exceeds_calculated_increment :
 10-lr_service_clock residual_ahead > lr_residual_charge 0 1 0 (LRServiceRequest 1).
Proof. vm_compute; reflexivity. Qed.
Example positive_residual_is_retained_before_idle :
 lr_residual_next 0 1 5 LRServiceIdle == 4.
Proof. vm_compute; reflexivity. Qed.
Example fractional_request_resets_calculated_residual :
 lr_residual_next (1#2) (1#2) (7#3) (LRServiceRequest (3#2)) == 0.
Proof. apply lr_residual_request_resets. Qed.
