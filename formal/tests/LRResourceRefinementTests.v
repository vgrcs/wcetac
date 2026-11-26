(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import MachineRoundCore MachineRoundCoreTests LRPendingEvents
 LRService LRSemantics LRIndexedPendingStep LRResidualTiming MachineServiceEvents
 MachineResourceTrace CfgRound CfgCountdownTests CollectingTimedRound LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.

Definition resource_test_prepared id := MachineRoundPrepared countdown_core countdown_core
 (Some (LRPendingRequest id 9 123 (3#2))) [].

Example request_uses_actual_clock_and_original_owner :
 machine_service_request 7 (resource_test_prepared 4)=Some (LRPendingRequest 4 9 7 (3#2)).
Proof. reflexivity. Qed.

Example equal_arrival_size_does_not_merge_identities :
 machine_service_request 7 (resource_test_prepared 4)<>
 machine_service_request 7 (resource_test_prepared 5).
Proof. discriminate. Qed.

Example fractional_recorded_departure :
 machine_resource_round (1#2) (fun id time=>id=4%nat /\ time==(7#2))
 (lr_service_initial (1#2)) (resource_test_prepared 4)
 (indexed_request_after (1#2) (lr_service_initial (1#2)) (3#2) (7#2)).
Proof. exists (7#2); repeat split; reflexivity. Qed.

Example wrong_request_departure_rejected service middle :
 ~machine_resource_round 1 (fun id _=>id=5%nat) service (resource_test_prepared 4) middle.
Proof. intros [finish [Hid _]]; discriminate. Qed.

Example no_request_does_not_reset_history core service :
 machine_resource_round 1 (fun _ _=>False) service
 (MachineRoundPrepared core core None [])
 {|lr_service_clock:=lr_service_clock service+1;lr_service_block:=lr_service_block service|}.
Proof. reflexivity. Qed.

(* The raw observation alone deliberately supplies no bound. The theorem must
   actually use the resource guarantee to exclude this late departure. *)
Example raw_late_departure_needs_resource_contract :
 machine_resource_round 1 (fun id time=>id=4%nat /\ time==100)
 (lr_service_initial 0) (resource_test_prepared 4)
 (indexed_request_after 1 (lr_service_initial 0) (3#2) 100).
Proof. exists 100; repeat split; reflexivity. Qed.

Example countdown_preparation_emits_its_own_miss :
 match cfg_prepare countdown_program round_test_model countdown_state countdown_core with
 | RoundCoreSuccess (next,prepared) =>
   machine_local_prepared_label prepared=LocalCacheMiss /\
   option_map lr_pending_id (machine_service_request 7 prepared)=Some 0%nat /\
   option_map lr_pending_arrival (machine_service_request 7 prepared)=Some 7
 | _=>False end.
Proof. vm_compute; auto. Qed.

Example miss_cannot_be_paired_with_idle clock prepared request :
 machine_service_request clock prepared=Some request ->
 machine_service_event prepared<>LRServiceIdle.
Proof.
 intro Hr; destruct (machine_resource_request_origin _ _ _ Hr)
 as [emitted [_ [_ [_ [_ [_ [He _]]]]]]]. rewrite He; discriminate.
Qed.
