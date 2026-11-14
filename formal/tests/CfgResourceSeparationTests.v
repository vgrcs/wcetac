(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 AssemblyValueSemantics AssemblyOrderSemantics ComparisonRound CfgRound
 CfgResourceSeparation CfgOperandProtectionTests.
Import ListNotations.
Open Scope Z_scope.
Definition separation_core := round_test_core protection_file (MachineRoundSlots
 (RoundActive (round_test_task RoundEX 0 0 protection_file []))
 (RoundActive (round_test_task RoundDI 1 4 round_test_zero []))
 (RoundReusable RoundReady)) 2 8.
Definition separation_observe (result:machine_round_result (order_state * machine_round_prepared)) := match result with
 | RoundCoreUnknown _=>None
 | RoundCoreSuccess (_,prepared)=>let after:=machine_round_prepared_after prepared in
 Some (round_test_phase (round_core_slot0 (round_core_slots after)),
 round_test_phase (round_core_slot1 (round_core_slots after)),
 round_test_results (round_core_slot0 (round_core_slots after))) end.
Example cfg_disjoint_tasks_overlap_in_execution :
 separation_observe (cfg_prepare (protection_program R2) round_test_model protection_state separation_core)=
 Some (Some RoundMEM,Some RoundEX,Some [(R0,2)]).
Proof. vm_compute. reflexivity. Qed.
Example cfg_shared_source_stalls_new_decode :
 separation_observe (cfg_prepare (protection_program R0) round_test_model protection_state separation_core)=
 Some (Some RoundMEM,Some RoundDI,Some [(R0,2)]).
Proof. vm_compute. reflexivity. Qed.
Definition separation_comparison_program pc := if Z.eqb pc 0 then Some (OrderBase (LoopCompareZero R0))
 else if Z.eqb pc 4 then Some (OrderBase (LoopCompareZero R2)) else None.
Example cfg_comparisons_reserve_shared_flags :
 separation_observe (cfg_prepare separation_comparison_program round_test_model protection_state separation_core)=
 Some (Some RoundMEM,Some RoundDI,Some []).
Proof. vm_compute. reflexivity. Qed.
Example cfg_empty_initial_resources_separated :
 cfg_base_resources_separated (protection_program R2)
 (machine_round_initial round_test_model protection_file 0).
Proof. apply cfg_initial_resource_separation. Qed.
Theorem cfg_overlapping_execution_result_is_separated next prepared :
 cfg_prepare (protection_program R2) round_test_model protection_state separation_core=RoundCoreSuccess (next,prepared) ->
 cfg_base_resources_separated (protection_program R2) (machine_round_prepared_after prepared).
Proof. apply cfg_prepare_establishes_resource_separation. Qed.
From Stdlib Require Import Relation_Operators.
From WcetProof Require Import MachineInstructions CfgFreshness CfgProgressTests CfgCountdownTests.
Theorem cfg_initialized_prefix_keeps_operands program after :
 clos_refl_trans _ (cfg_successful_step program round_test_model)
 (protection_state,machine_round_initial round_test_model protection_file 0) after ->
 cfg_base_operand_invariant program after.
Proof.
 intro Hrun. eapply cfg_prefix_base_operand_invariant; [exact Hrun|].
 apply cfg_initialized_base_operand_invariant.
Qed.
Example cfg_stale_saved_operand_violates_proved_invariant :
 ~cfg_base_operands_current countdown_program cfg_stale_operand_core.
Proof.
 intro H.
 specialize (H (round_test_task RoundMEM 0 0 (register_write round_test_zero R0 100) [(R0,99)])
 (LoopSub R0 R0 1) (machine_dependency_keys (MachineBinary MachineSub R0 R0 (MachineConstant 1)))
 (or_introl eq_refl) (or_intror eq_refl) eq_refl eq_refl (register_key R0)).
 vm_compute in H. assert (E:100=3) by (apply H; simpl; auto; lia). discriminate.
Qed.
