(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Bool ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 MachineRoundOrdering AssemblyValueSemantics AssemblyOrderSemantics CfgRound
 CfgFreshness CfgPipelineOrder CfgCountdownTests CfgBranchDecisionTests.
Import ListNotations.
Open Scope Z_scope.
Theorem cfg_countdown_prefix_remains_in_order after :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after -> cfg_pipeline_order_invariant (snd after).
Proof.
 intro Hrun; eapply cfg_prefix_pipeline_order; [exact Hrun|apply cfg_initial_pipeline_order].
Qed.
Definition cfg_test_order_result (result:machine_round_result (order_state * machine_round_prepared)) :=
 match result with RoundCoreUnknown _=>None | RoundCoreSuccess (_,p)=>
 Some (machine_round_orderedb (machine_round_prepared_after p)) end.
Example cfg_branch_and_nonflag_retirement_preserve_order :
 cfg_test_order_result branch_lifetime_first=Some true.
Proof. vm_compute. reflexivity. Qed.
Example cfg_branch_flush_preserves_order :
 cfg_test_order_result (branch_lifetime_next branch_lifetime_program branch_lifetime_first)=Some true.
Proof. vm_compute. reflexivity. Qed.
Definition cfg_repeated_address_core := round_test_core round_test_zero (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 10 0 round_test_zero []))
 (RoundActive (round_test_task RoundDI 11 0 round_test_zero []))
 (RoundReusable RoundReady)) 12 4.
Example cfg_order_allows_repeated_instruction_addresses :
 machine_round_orderedb cfg_repeated_address_core=true.
Proof. vm_compute. reflexivity. Qed.
Definition cfg_backward_address_core := round_test_core round_test_zero (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 10 8 round_test_zero []))
 (RoundActive (round_test_task RoundDI 11 0 round_test_zero []))
 (RoundReusable RoundReady)) 12 4.
Example cfg_order_does_not_require_increasing_addresses :
 machine_round_orderedb cfg_backward_address_core=true.
Proof. vm_compute. reflexivity. Qed.
Definition cfg_overtaken_core := round_test_core round_test_zero (MachineRoundSlots
 (RoundActive (round_test_task RoundDI 10 0 round_test_zero []))
 (RoundActive (round_test_task RoundMEM 11 4 round_test_zero []))
 (RoundReusable RoundReady)) 12 8.
Example cfg_younger_task_cannot_overtake_older : machine_round_orderedb cfg_overtaken_core=false.
Proof. vm_compute. reflexivity. Qed.
