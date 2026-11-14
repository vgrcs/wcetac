(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 AssemblyValueSemantics AssemblyOrderSemantics CfgRound CfgFreshness CfgBranchDecision
 CfgCountdownTests.
Import ListNotations.
Open Scope Z_scope.
Definition branch_lifetime_program pc := if Z.eqb pc 0 then Some (OrderBase (LoopSub R0 R0 1))
 else if Z.eqb pc 4 then Some (OrderBranch SignedGT 0) else None.
Definition branch_lifetime_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 countdown_file [(R0,2)]))
 (RoundActive (round_test_task RoundDI 1 4 round_test_zero []))
 (RoundReusable RoundReady)) 2 8.
Definition branch_lifetime_observe (result:machine_round_result (order_state * machine_round_prepared)) := match result with
 | RoundCoreUnknown _=>None
 | RoundCoreSuccess (next,prepared)=>let after:=machine_round_prepared_after prepared in
 Some (order_pc next,round_core_fetch_pc after,
 round_test_phase (round_core_slot1 (round_core_slots after)),
 round_test_results (round_core_slot1 (round_core_slots after))) end.
Definition branch_lifetime_next program result := match result with
 | RoundCoreUnknown reason=>RoundCoreUnknown reason
 | RoundCoreSuccess (next,prepared)=>cfg_prepare program round_test_model next (machine_round_prepared_after prepared) end.
Definition branch_lifetime_first := cfg_prepare branch_lifetime_program round_test_model countdown_state branch_lifetime_core.
Example cfg_branch_decodes_with_older_nonflag_retirement :
 branch_lifetime_observe branch_lifetime_first=Some (4,8,Some RoundEX,Some [(R15,0)]).
Proof. vm_compute. reflexivity. Qed.
Example cfg_branch_execution_preserves_saved_target :
 branch_lifetime_observe (branch_lifetime_next branch_lifetime_program branch_lifetime_first)=
 Some (4,8,Some RoundMEM,Some [(R15,0)]).
Proof. vm_compute. reflexivity. Qed.
Example cfg_branch_retirement_publishes_saved_target :
 branch_lifetime_observe (branch_lifetime_next branch_lifetime_program
 (branch_lifetime_next branch_lifetime_program branch_lifetime_first))=Some (0,0,None,None).
Proof. vm_compute. reflexivity. Qed.
Definition branch_comparison_program pc := if Z.eqb pc 0 then Some (OrderBase (LoopCompareZero R0))
 else branch_lifetime_program pc.
Definition branch_comparison_core := round_test_core round_test_zero (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 round_test_zero []))
 (RoundActive (round_test_task RoundDI 1 4 round_test_zero []))
 (RoundReusable RoundReady)) 2 8.
Definition branch_comparison_first := cfg_prepare branch_comparison_program round_test_model
 (OrderState (LoopState 0 round_test_zero false) false false) branch_comparison_core.
Example cfg_branch_waits_for_older_flag_publication :
 branch_lifetime_observe branch_comparison_first=Some (4,8,Some RoundDI,Some []).
Proof. vm_compute. reflexivity. Qed.
Example cfg_branch_uses_published_flags_after_wait :
 branch_lifetime_observe (branch_lifetime_next branch_comparison_program branch_comparison_first)=
 Some (4,8,Some RoundEX,Some [(R15,8)]).
Proof. vm_compute. reflexivity. Qed.
Theorem cfg_countdown_prefix_branch_decisions after :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after -> cfg_branch_invariant countdown_program after.
Proof.
 intro Hrun. eapply cfg_prefix_branch_invariant; [exact Hrun|]. apply cfg_initialized_branch_invariant.
Qed.
Definition branch_stale_state := OrderState (LoopState 8 countdown_file false) false false.
Definition branch_stale_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 2 8 round_test_zero [(R15,12)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 3 12.
Example cfg_stale_target_violates_proved_branch_invariant :
 ~cfg_branch_decisions countdown_program branch_stale_state branch_stale_core.
Proof.
 intro H. destruct (H (round_test_task RoundMEM 2 8 round_test_zero [(R15,12)])
 (or_introl eq_refl) (or_intror eq_refl) eq_refl) as [target [Hresults [Htarget _]]].
 inversion Hresults; subst target. vm_compute in Htarget; discriminate.
Qed.
