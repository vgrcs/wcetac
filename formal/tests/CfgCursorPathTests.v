(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 AssemblyValueSemantics AssemblyOrderSemantics CfgRound CfgCursorPath CfgCountdownTests
 CfgBranchDecisionTests.
Import ListNotations.
Open Scope Z_scope.
Example cfg_pending_branch_allows_fetch_ahead :
 cfg_cursor_path branch_lifetime_program 4 [InstructionOccurrence 1 4] 12.
Proof. apply CfgCursorBranch; reflexivity. Qed.
Example cfg_oldest_branch_pc_is_not_fetch_pc :
 exists fetch, cfg_cursor_path branch_lifetime_program 4 [InstructionOccurrence 1 4] fetch /\ fetch<>4.
Proof. exists 12. split; [apply cfg_pending_branch_allows_fetch_ahead|discriminate]. Qed.
Example cfg_empty_pipeline_requires_cursor_agreement :
 ~cfg_cursor_path branch_lifetime_program 4 [] 12.
Proof. intro H. apply cfg_cursor_empty_agreement in H; discriminate. Qed.
Example cfg_sequential_prefix_links_to_pending_branch :
 cfg_cursor_path branch_lifetime_program 0 [InstructionOccurrence 0 0;InstructionOccurrence 1 4] 12.
Proof. apply CfgCursorSequential; [reflexivity|reflexivity|apply cfg_pending_branch_allows_fetch_ahead]. Qed.
Example cfg_retire_preserves_cursor_with_branch_waiting :
 cfg_cursor_path branch_lifetime_program 4 [InstructionOccurrence 1 4] 12.
Proof.
 eapply cfg_cursor_sequential_retire with (pc:=0); [exact cfg_sequential_prefix_links_to_pending_branch|reflexivity].
Qed.
Example cfg_branch_redirect_can_move_backwards :
 cfg_cursor_update branch_lifetime_program
 (4,[InstructionOccurrence 7 4],12) (0,[],0).
Proof. apply CfgCursorRedirect; reflexivity. Qed.
Example cfg_repeated_address_with_new_identity_can_be_fetched :
 cfg_cursor_path branch_lifetime_program 0 [InstructionOccurrence 8 0] 4.
Proof. apply cfg_cursor_fetch_append with (queue:=[]) (fetch:=0); [constructor|reflexivity]. Qed.
Example cfg_incorrect_sequential_head_is_not_a_cursor_path :
 ~cfg_cursor_path branch_lifetime_program 0 [InstructionOccurrence 1 4] 8.
Proof. intro H. apply cfg_cursor_head_address in H; discriminate. Qed.
Theorem cfg_actual_numeric_retirement_advances_cursor next retired :
 cfg_retirement branch_lifetime_program (ComparisonRound.comparison_round_model branch_lifetime_program round_test_model)
 countdown_state branch_lifetime_core 0=Some (next,retired) -> order_pc next=4.
Proof. intro H; exact (cfg_retirement_sequential_cursor _ _ _ _ _ _ _ H eq_refl). Qed.
