(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import PipelineControlTasks LocalRoundTiming ControlRoundCharges.
Import ListNotations.
Open Scope Q_scope.
Definition charge_test_advance (_ : control_stage) (target history : nat) := (target,history).
Definition charge_test_slots : list (control_task nat nat) := [ControlPending ControlMEM 7 3%nat 0 9%nat].
Definition charge_test_final : list (control_task nat nat) := [ControlDone 7 3%nat 0 9%nat].
Definition charge_test_observes (_ : list (control_task nat nat)) (label : local_round_label) :=
  label = LocalNoAccess.
Example control_mem_round_charged :
  charged_control charge_test_advance 3%nat 7 5 charge_test_observes
    charge_test_slots 0 [LocalNoAccess] charge_test_final (0+1).
Proof.
  eapply charged_control_round with (middle := 0+1).
  - reflexivity.
  - reflexivity.
  - reflexivity.
  - constructor.
  - apply charged_control_stop. reflexivity.
Qed.
Example pending_control_not_zero_rounds :
  ~ charged_control charge_test_advance 3%nat 7 5 charge_test_observes
    charge_test_slots 0 [] charge_test_final 0.
Proof. apply charged_control_no_free_pending. reflexivity. Qed.
Example selection_miss_is_not_dropped :
  local_round_charge_sum 5 [LocalCacheMiss; LocalNoAccess] == 6.
Proof. vm_compute; reflexivity. Qed.
Example control_miss_keeps_fractional_delay :
  local_round_charge_sum (3#2) [LocalCacheMiss; LocalNoAccess] == (5#2).
Proof. vm_compute; reflexivity. Qed.
Example control_drain_cannot_invent_hit :
  ~ charged_control charge_test_advance 3%nat 7 5 charge_test_observes
    charge_test_slots 0 [LocalCacheHit] charge_test_final 1.
Proof. intro H. inversion H; subst. unfold charge_test_observes in *. discriminate. Qed.
