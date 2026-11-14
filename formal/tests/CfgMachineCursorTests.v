(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 AssemblyValueSemantics AssemblyOrderSemantics CollectingBranchBoundary
 CfgCursorPath CfgMachineCursor CfgRound CfgBranchDecisionTests CfgCountdownTests.
Import ListNotations.
Open Scope Z_scope.
Definition cursor_program pc := if Z.eqb pc 8 then Some (OrderBase (LoopAdd R2 R2 1)) else branch_lifetime_program pc.
Definition cursor_pending_state := OrderState (LoopState 4 countdown_file false) false false.
Definition cursor_pending_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundDI 2 8 countdown_file []))
 (RoundActive (round_test_task RoundEX 1 4 countdown_file [(R15,0)]))
 (RoundReusable RoundReady)) 3 12.
Example cfg_pending_cursor_uses_issue_order_not_slot_order :
 cfg_machine_cursor cursor_program cursor_pending_state cursor_pending_core.
Proof.
 exists [InstructionOccurrence 1 4; InstructionOccurrence 2 8].
 split; [apply perm_swap|]. split.
 - repeat constructor.
 - apply CfgCursorBranch; reflexivity.
Qed.
Example cfg_selected_update_handles_live_younger_work published prepared :
 cfg_prepare cursor_program round_test_model cursor_pending_state cursor_pending_core=
 RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor cursor_program published (machine_round_prepared_after prepared).
Proof.
 intro H. eapply cfg_prepare_control_wait_cursor with (selected:=1%nat) (state:=cursor_pending_state) (core:=cursor_pending_core); [reflexivity|reflexivity|exact H].
Qed.
Example cfg_selected_update_is_successful :
 exists published prepared,
 cfg_prepare cursor_program round_test_model cursor_pending_state cursor_pending_core=
 RoundCoreSuccess (published,prepared).
Proof. vm_compute; eexists; eexists; reflexivity. Qed.
Example cfg_cursor_does_not_equate_fetch_and_retired_pc :
 order_pc cursor_pending_state<>round_core_fetch_pc cursor_pending_core.
Proof. discriminate. Qed.
Example cfg_empty_cursor_requires_pc_agreement :
 ~cfg_machine_cursor cursor_program cursor_pending_state
 (machine_round_initial round_test_model countdown_file 12).
Proof.
 intros [queue [Hperm [_ Hcursor]]]. simpl in Hperm.
 apply Permutation_nil in Hperm; subst queue.
 apply cfg_cursor_empty_agreement in Hcursor; discriminate.
Qed.
Example cfg_initial_cursor_arbitrary_entry :
 cfg_machine_cursor countdown_program
 (OrderState (LoopState 8 countdown_file false) false false)
 (machine_round_initial round_test_model countdown_file 8).
Proof. apply cfg_initial_machine_cursor; reflexivity. Qed.
Definition cursor_retiring_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundDI 2 8 countdown_file []))
 (RoundActive (round_test_task RoundMEM 1 4 countdown_file [(R15,0)]))
 (RoundReusable RoundReady)) 3 12.
Definition cursor_result_valid program result := match result with
 | RoundCoreUnknown _=>False
 | RoundCoreSuccess (published,prepared)=>cfg_machine_cursor program published (machine_round_prepared_after prepared) end.
Example cfg_backward_redirect_closes_actual_cursor :
 cursor_result_valid cursor_program
 (cfg_prepare cursor_program round_test_model cursor_pending_state cursor_retiring_core).
Proof. vm_compute. exists []; repeat constructor. Qed.
Example cfg_pending_branch_update_closes_actual_cursor :
 cursor_result_valid cursor_program
 (cfg_prepare cursor_program round_test_model cursor_pending_state cursor_pending_core).
Proof.
 destruct (cfg_selected_update_is_successful) as [published [prepared Hstep]].
 unfold cursor_result_valid; rewrite Hstep. apply cfg_selected_update_handles_live_younger_work; exact Hstep.
Qed.
