(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import CfgRoundRobinTermination CfgRoundRobinProgress
 CfgRoundRobinMaximal MachineRoundRobin CfgLocalClosure AssemblyOrderSemantics
 RoundRobinMachineService.
Import ListNotations.
Local Open Scope nat_scope.

Example rr_terminal_zero_rounds p state resource units others target :
 cfg_local_program p (order_pc (fst state))=None ->
 cfg_rr_trace p units others target state resource [] [] state resource /\
 cfg_rr_finite_maximal p units others target state resource.
Proof. intro H; split; [constructor|apply cfg_rr_absent_maximal; exact H]. Qed.

Example rr_empty_preserves_rotation_and_last p units others target before resource events after finish :
 cfg_rr_trace p units others target before resource [] events after finish ->
 before=after /\ rr_machine_order resource=rr_machine_order finish /\
 rr_machine_last resource=rr_machine_last finish /\ rr_machine_now resource=rr_machine_now finish.
Proof.
 intro H; destruct (rr_trace_empty _ _ _ _ _ _ _ _ _ _ _ H eq_refl) as [-> ->].
 auto.
Qed.

(* Adversarial readiness requires no independent fairness premise. *)
Example rr_always_competing_still_completes units :
 exists after,rr_machine_service units (fun _ _=>true) 0 true
 (rr_machine_initial [1;0]) after.
Proof.
 apply rr_machine_service_total; simpl.
 - repeat constructor; simpl; intuition discriminate.
 - auto.
Qed.

Example rr_two_units_need_four_grants :
 rr_machine_service 2 (fun _ _=>true) 0 true
 (rr_machine_initial [1;0]) (RRMachineClock 4 4 [1;0]).
Proof. change 4%nat with (Nat.max (S 0) 4) at 1; constructor; reflexivity. Qed.
