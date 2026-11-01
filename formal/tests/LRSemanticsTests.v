(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRArithmetic LRService LRSemantics.
Import ListNotations.
Local Open Scope Q_scope.

(* A packet interpretation: one unit becomes available when the packet
   finishes at time one.  Latency one and rate one satisfy the service curve
   throughout its owning period's required interval. *)
Definition lr_test_packet_service time := if Qle_bool 1 time then 1 else 0.
Lemma lr_test_packet_contract : lr_server_service 1 1 0 1 lr_test_packet_service.
Proof.
  intros time Hbase Hlast. unfold lr_test_packet_service.
  rewrite Q.max_l by lra.
  destruct (Qle_bool 1 time); apply Qle_bool_iff; reflexivity.
Qed.
Lemma lr_test_packet_completion : lr_completion_semantics 1 lr_test_packet_service 1.
Proof.
  intros time Hwork. unfold lr_test_packet_service in Hwork.
  destruct (Qle_bool 1 time) eqn:Htime.
  - apply Qle_bool_iff, Htime.
  - lra.
Qed.

Definition lr_test_initial := lr_service_initial 1.
Definition lr_test_after_request : lr_service_state :=
  {| lr_service_clock := Qmax (lr_service_clock lr_test_initial + 1) 1;
     lr_service_block := lr_busy_extend 1 (lr_service_block lr_test_initial)
                           (lr_service_clock lr_test_initial) 1 |}.
Example lr_request_transition_from_service_amount :
  lr_service_step 1 1 (LRServiceRequest 1) lr_test_initial lr_test_after_request.
Proof.
  apply lr_service_request_step with (lastFinish:=1) (served:=lr_test_packet_service).
  - apply Qle_bool_iff. reflexivity.
  - apply lr_service_initial_work_nonnegative.
  - apply Qle_refl.
  - change (lr_server_service 1 1 0 1 lr_test_packet_service).
    exact lr_test_packet_contract.
  - change (lr_completion_semantics 1 lr_test_packet_service 1).
    exact lr_test_packet_completion.
Qed.
Example lr_initial_empty_sentinel_has_zero_envelope :
  lr_service_envelope 1 1 lr_test_initial == 0.
Proof. apply (proj2 (lr_service_initial_observation 1 1)). Qed.
Example lr_request_retains_virtual_history :
  lr_service_clock lr_test_after_request == 1 /\
  lr_service_envelope 1 1 lr_test_after_request == 2.
Proof. split; reflexivity. Qed.

Definition lr_test_after_idle : lr_service_state :=
  {| lr_service_clock := lr_service_clock lr_test_after_request + 1;
     lr_service_block := lr_service_block lr_test_after_request |}.
Example lr_idle_keeps_service_prefix :
  lr_service_step 1 1 LRServiceIdle lr_test_after_request lr_test_after_idle /\
  lr_service_block lr_test_after_idle = lr_service_block lr_test_after_request.
Proof. split; [constructor|reflexivity]. Qed.
Example lr_service_run_two_events :
  lr_service_run 1 1 [LRServiceRequest 1; LRServiceIdle]
    lr_test_initial lr_test_after_idle.
Proof.
  econstructor; [exact lr_request_transition_from_service_amount|].
  econstructor; [constructor|constructor].
Qed.
Example lr_finite_observation_from_actual_service :
  lr_service_clock lr_test_after_idle <= 3 /\
  lr_service_envelope 1 1 lr_test_after_idle <= 2.
Proof.
  exact (lr_service_initial_run_observation 1 1
    [LRServiceRequest 1; LRServiceIdle] lr_test_after_idle
    ltac:(apply Qle_bool_iff; reflexivity) ltac:(vm_compute; reflexivity)
    lr_service_run_two_events).
Qed.
Example lr_nonleast_initial_observation_is_allowed :
  lr_service_clock lr_test_after_request <= lr_event_clock 1 1 (LRServiceRequest 1) 2 4 /\
  lr_service_envelope 1 1 lr_test_after_request <= lr_event_envelope 1 1 (LRServiceRequest 1) 2 4.
Proof.
  eapply lr_service_step_observation.
  - apply Qle_bool_iff. reflexivity.
  - vm_compute. reflexivity.
  - exact lr_request_transition_from_service_amount.
  - change ((0:Q) <= 2). apply Qle_bool_iff. reflexivity.
  - rewrite lr_initial_empty_sentinel_has_zero_envelope. apply Qle_bool_iff. reflexivity.
Qed.
Example lr_fractional_abstract_service_step :
  lr_event_clock (1#2) 2 (LRServiceRequest (1#2)) 3 5 == 21#4 /\
  lr_event_envelope (1#2) 2 (LRServiceRequest (1#2)) 3 5 == 21#4.
Proof. split; reflexivity. Qed.

Print Assumptions lr_request_transition_from_service_amount.
Print Assumptions lr_finite_observation_from_actual_service.
Print Assumptions lr_nonleast_initial_observation_is_allowed.
