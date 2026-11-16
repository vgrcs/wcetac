(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore LRPendingEvents LRSemantics
 MachineServiceEvents MachineLRExecution MemoryPipelineRoundTests.
Import ListNotations.
Local Open Scope Q_scope.
Example data_access_does_not_introduce_shared_request :
 match memory_round_test_first with
 |RoundCoreSuccess(_,prepared)=>machine_service_request 7 prepared
 |_=>Some(LRPendingRequest 99 0 7 1) end=None.
Proof. reflexivity. Qed.
Example data_access_uses_idle_service_event :
 match memory_round_test_second with
 |RoundCoreSuccess(_,prepared)=>machine_service_event prepared
 |_=>LRServiceRequest 99 end=LRServiceIdle.
Proof. reflexivity. Qed.
Definition stale_request_preparation := MachineRoundPrepared memory_round_test_core memory_round_test_core
 (Some(LRPendingRequest 4 0 999 2)) [].
Example arrival_uses_execution_clock :
 machine_service_request (3#2) stale_request_preparation=Some(LRPendingRequest 4 0 (3#2) 2).
Proof. reflexivity. Qed.
Example request_size_is_not_instruction_cost :
 machine_service_event stale_request_preparation=LRServiceRequest 2.
Proof. reflexivity. Qed.
Example control_finish_keeps_emitted_fetch clock selected retiring next prepared :
 machine_service_request clock (CfgRound.cfg_control_finish selected retiring next prepared)=
 machine_service_request clock prepared.
Proof. apply (proj1 (machine_service_control_preserved _ _ _ _ _)). Qed.
Print Assumptions data_access_does_not_introduce_shared_request.
Print Assumptions arrival_uses_execution_clock.
