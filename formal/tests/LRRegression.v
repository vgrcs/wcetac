(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith Qminmax List.
From WcetProof Require Import LRRepresentation LRArithmetic LRService LRClock LRCache.
Local Open Scope Q_scope.

Example lr_valid_contract : lr_contract_valid 1 (1#2) = true.
Proof. vm_compute. reflexivity. Qed.

Example lr_invalid_zero_rate : lr_contract_valid 1 0 = false.
Proof. vm_compute. reflexivity. Qed.

Example lr_invalid_negative_latency : lr_contract_valid (-1) 1 = false.
Proof. vm_compute. reflexivity. Qed.

Example lr_fractional_rounding : lr_ceiling (1#3) (3#2) (2#5) = 1%Z.
Proof. vm_compute. reflexivity. Qed.

Example lr_exact_large_clock :
  lr_ceiling 9007199254740993 1 1 = 9007199254740994%Z.
Proof. vm_compute. reflexivity. Qed.

Definition lr_test_block := {| lr_busy_base := 0; lr_busy_work := 1 |}.

Example lr_keep_busy_history :
  lr_busy_deadline 1 (1#2) (lr_busy_extend (1#2) lr_test_block 1 1) == 5.
Proof. vm_compute. reflexivity. Qed.

Example lr_start_new_busy_period :
  lr_busy_deadline 1 (1#2) (lr_busy_extend (1#2) lr_test_block 7 1) == 10.
Proof. vm_compute. reflexivity. Qed.

Definition lr_early_state :=
  {| lr_actual_clock := Qmax (0 + 1) 1;
     lr_actual_envelope := lr_finish 1 (1#2) 0 0 1;
     lr_charged_clock := 0 + 3 |}.

Definition lr_late_state :=
  {| lr_actual_clock := Qmax (lr_actual_clock lr_early_state + 1) 5;
     lr_actual_envelope := lr_finish 1 (1#2)
       (lr_actual_clock lr_early_state) (lr_actual_envelope lr_early_state) 1;
     lr_charged_clock := lr_charged_clock lr_early_state + 3 |}.

Example lr_history_with_response_above_charge :
  lr_rounds 1 (1#2) 1 3 lr_zero_clock lr_late_state.
Proof.
  eapply lr_rounds_cons with (middle := lr_early_state).
  - unfold lr_early_state, lr_zero_clock.
    apply lr_round_miss; vm_compute; discriminate.
  - eapply lr_rounds_cons with (middle := lr_late_state).
    + unfold lr_late_state. apply lr_round_miss; vm_compute; discriminate.
    + apply lr_rounds_nil.
Qed.

Example lr_history_still_accumulates_soundly :
  lr_actual_clock lr_late_state <= 6 /\ lr_actual_envelope lr_late_state <= 6.
Proof. split; vm_compute; discriminate. Qed.

Print Assumptions representation_adjunction.
Print Assumptions lr_contract_valid_spec.
Print Assumptions lr_finish_translation.
Print Assumptions lr_ceiling_outward.
Print Assumptions lr_server_implies_recurrence.
Print Assumptions lr_service_round_preserves_joint_bound.
Print Assumptions lr_rounded_execution_bound.
Print Assumptions lr_coordinated_cache_history.
