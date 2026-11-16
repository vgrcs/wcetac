(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import LRService LRPendingEvents LRPendingOwnership LRPendingStreams
 LRSemantics LRRoundHistory MachineLRHistory.
Import ListNotations.
Local Open Scope Q_scope.
Definition history_test_request := LRPendingRequest 7 0 0 1.
Definition history_test_service := {|lr_service_clock:=1;lr_service_block:={|lr_busy_base:=0;lr_busy_work:=1|}|}.
Example nonempty_history_representation :
 lr_round_history_matches 1 1 [history_test_request] history_test_service.
Proof. repeat split; vm_compute; reflexivity || discriminate. Qed.
Example endpoint_tie_retains_previous_work :
 lr_busy_work (lr_pending_step_block 1 (lr_stream_selected_state 1 [history_test_request])
 (LRPendingRequest 8 0 1 1)) == 2.
Proof. vm_compute; reflexivity. Qed.
Example later_arrival_starts_new_work :
 lr_busy_work (lr_pending_step_block 1 (lr_stream_selected_state 1 [history_test_request])
 (LRPendingRequest 8 0 2 1)) == 1.
Proof. vm_compute; reflexivity. Qed.
Example idle_clock_does_not_erase_history :
 lr_round_history_matches 1 1 [history_test_request]
 {|lr_service_clock:=2;lr_service_block:=lr_service_block history_test_service|}.
Proof. apply (lr_round_history_idle 1 1 [history_test_request] history_test_service nonempty_history_representation). Qed.
Example selected_owner_work_derived : exists earlier,
 lr_busy_work (lr_busy_extend 1 (lr_service_block history_test_service) 1 1) ==
 lr_event_work (earlier++[LRPendingRequest 8 0 1 1]).
Proof.
 apply (machine_history_selected_work 1 1 [history_test_request] history_test_service
 (LRPendingRequest 8 0 1 1)); [vm_compute; discriminate|exact nonempty_history_representation|reflexivity].
Qed.
Print Assumptions nonempty_history_representation.
Print Assumptions selected_owner_work_derived.
