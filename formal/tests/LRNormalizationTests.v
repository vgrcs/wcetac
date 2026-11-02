(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRSemantics
  LRPendingEvents LRNormalization LRHistoryNormalization.
Import ListNotations.
Local Open Scope Q_scope.

Example normalized_history_can_precede_zero :
  lr_pending_arrival (lr_request_shift (-10) (LRPendingRequest 4 2 3 1)) == -7.
Proof. reflexivity. Qed.
Example normalized_busy_period_retains_work :
  lr_busy_base (lr_block_shift (-10) {| lr_busy_base := 3; lr_busy_work := 4 |}) == -7 /\
  lr_busy_work (lr_block_shift (-10) {| lr_busy_base := 3; lr_busy_work := 4 |}) == 4.
Proof. split; reflexivity. Qed.
Example normalized_pending_envelope_is_not_reset :
  lr_service_envelope 1 (1#2)
    (lr_state_shift (-10) {| lr_service_clock := 10;
      lr_service_block := {| lr_busy_base := 3; lr_busy_work := 4 |} |}) == 2.
Proof. reflexivity. Qed.
Example shifted_first_request_uses_shifted_sentinel :
  lr_finish 1 (1#2) (-7) (-10) 1 == -4.
Proof. vm_compute; reflexivity. Qed.
Example nonempty_history_translation :
  fst (lr_observation_run 1 (1#2) [LRServiceRequest 1; LRServiceIdle; LRServiceRequest 2] (-5) 2) ==
  fst (lr_observation_run 1 (1#2) [LRServiceRequest 1; LRServiceIdle; LRServiceRequest 2] 5 12)-10.
Proof. destruct (lr_observation_run_shift 1 (1#2)
  [LRServiceRequest 1; LRServiceIdle; LRServiceRequest 2] 5 12 (-10)); exact H. Qed.
Example pending_request_stays_pending :
  lr_event_completed (lr_trace_shift (-10) (fun _ => []))
    (lr_request_shift (-10) (LRPendingRequest 4 2 3 1)) 20 = false.
Proof. reflexivity. Qed.
Example unrelated_owner_still_contributes_no_work :
  lr_event_owner_service 2
    (map (lr_request_shift (-10)) [LRPendingRequest 4 1 3 1])
    (lr_trace_shift (-10) (fun _ => [LRDepartureEvent 4 5])) 0 == 0.
Proof. reflexivity. Qed.
Example shifted_endpoint_tie_is_completed :
  lr_event_completed (lr_trace_shift (-10) (fun _ => [LRDepartureEvent 4 5]))
    (lr_request_shift (-10) (LRPendingRequest 4 2 3 1)) (-5) = true.
Proof. reflexivity. Qed.
