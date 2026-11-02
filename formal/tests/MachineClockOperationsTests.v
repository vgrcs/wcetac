(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRHistoryNormalization
  MachineRoundCore MachineBlocking MachineClockNormalization MachineClockOperations
  MachineBlockingTests.
Local Open Scope Q_scope.

Definition clock_operation_entry := machine_round_set_service mb_initial
  {| lr_service_clock := 10; lr_service_block := {| lr_busy_base := 8; lr_busy_work := 2 |} |}.
Definition clock_operation_departure := LRDepartureEvent 0 (25#2).

Example clock_operation_cold_pending :
  machine_begin_round mb_model (machine_clock_normalize 10 clock_operation_entry) =
    RoundCoreSuccess (MachineAwait (machine_clock_normalize 10 clock_operation_entry)).
Proof. vm_compute; reflexivity. Qed.
Example clock_operation_request_has_shifted_arrival :
  match machine_prepare_round mb_model (machine_clock_normalize 10 clock_operation_entry) with
  | RoundCoreSuccess prepared => machine_round_prepared_request prepared
  | RoundCoreUnknown _ => None end = Some (LRPendingRequest 0 0 0 1).
Proof. vm_compute; reflexivity. Qed.
Example clock_operation_fractional_resume :
  match machine_resume_round mb_model clock_operation_entry clock_operation_departure,
    machine_resume_round mb_model (machine_clock_normalize 10 clock_operation_entry)
      (lr_departure_shift (-10) clock_operation_departure) with
  | Some original,Some normalized =>
      machine_core_observationally_equal normalized (machine_clock_normalize 10 original) /\
      lr_service_clock (round_core_service normalized) == 5#2 /\
      lr_service_envelope 1 1 (round_core_service normalized) == 2
  | _,_ => False end.
Proof. vm_compute; repeat split; reflexivity. Qed.
Example clock_operation_unshifted_departure_is_different :
  match machine_resume_round mb_model (machine_clock_normalize 10 clock_operation_entry)
      clock_operation_departure with
  | Some normalized => lr_service_clock (round_core_service normalized) == 25#2
  | None => False end.
Proof. vm_compute; reflexivity. Qed.
Example clock_operation_wrong_id_stays_unmatched :
  machine_resume_round mb_model (machine_clock_normalize 10 clock_operation_entry)
    (lr_departure_shift (-10) (LRDepartureEvent 1 (25#2))) = None.
Proof. vm_compute; reflexivity. Qed.
Example clock_operation_early_departure_stays_unmatched :
  machine_resume_round mb_model (machine_clock_normalize 10 clock_operation_entry)
    (lr_departure_shift (-10) (LRDepartureEvent 0 9)) = None.
Proof. vm_compute; reflexivity. Qed.
Example clock_operation_historical_base_retained :
  lr_busy_base (lr_service_block (round_core_service
    (machine_clock_normalize 10 clock_operation_entry))) == -2 /\
  lr_busy_work (lr_service_block (round_core_service
    (machine_clock_normalize 10 clock_operation_entry))) == 2.
Proof. split; reflexivity. Qed.
Example clock_operation_warm_tick :
  let entry := machine_round_set_service mb_warm (round_core_service clock_operation_entry) in
  match machine_begin_round mb_model (machine_clock_normalize 10 entry) with
  | RoundCoreSuccess (MachineBoundary after) =>
      lr_service_clock (round_core_service after) == 1 /\
      round_core_next_request after = 0%nat /\ round_core_next_issue after = 1%nat
  | _ => False end.
Proof. vm_compute; repeat split; reflexivity. Qed.
