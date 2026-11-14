(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValues AssemblyOrderValues
 AssemblyOrderSemantics MachineRoundCore CollectingSlots CollectingBranchBoundary.
Import ListNotations.
Open Scope Z_scope.
Definition boundary_test_program pc := if Z.eqb pc 4 then Some (OrderBranch SignedGT 0) else None.
Definition boundary_test_core := CollectingCore (fun _=>SignedInterval 0 10) 4
 (CollectingSlots (CollectingReusable RoundReady) (CollectingReusable RoundOldDone)
 (CollectingReusable RoundReady)) 19 3 (fun _=>None).
Definition boundary_test_value signed := OrderValue (ValueState 4 (fun _=>SignedInterval 0 10) false)
 signed (Some false).
Definition boundary_targets (result : option (list branch_abstract_state)) := option_map (map (fun a=>collecting_fetch_pc (snd a))) result.
Example taken_backedge : boundary_targets (branch_continuations boundary_test_program
 (boundary_test_value (Some false),boundary_test_core)) = Some [0].
Proof. vm_compute; reflexivity. Qed.
Example untaken_fallthrough : boundary_targets (branch_continuations boundary_test_program
 (boundary_test_value (Some true),boundary_test_core)) = Some [8].
Proof. vm_compute; reflexivity. Qed.
Example uncertain_guard_preserves_both : boundary_targets (branch_continuations boundary_test_program
 (boundary_test_value None,boundary_test_core)) = Some [0;8].
Proof. vm_compute; reflexivity. Qed.
Example mismatched_address_not_accepted : branch_continuations boundary_test_program
 (boundary_test_value None,branch_abstract_redirect 12 boundary_test_core) = None.
Proof. vm_compute; reflexivity. Qed.
Definition boundary_test_pending := CollectingCore (collecting_registers boundary_test_core) 4
 (CollectingSlots (CollectingActive (CollectingTask (InstructionOccurrence 18 4) 8 RoundDI
 (collecting_registers boundary_test_core) [] (fun _=>None)))
 (CollectingReusable RoundReady) (CollectingReusable RoundReady)) 19 3 (fun _=>None).
Example pending_branch_not_skipped : branch_continuations boundary_test_program
 (boundary_test_value None,boundary_test_pending) = None.
Proof. vm_compute; reflexivity. Qed.
Example source_exit_not_a_branch : branch_continuations (fun _=>None)
 (boundary_test_value None,boundary_test_core) = None.
Proof. vm_compute; reflexivity. Qed.
Example backedge_keeps_fresh_counter : option_map (map (fun a=>collecting_next_issue (snd a)))
 (branch_continuations boundary_test_program (boundary_test_value (Some false),boundary_test_core)) = Some [19%nat].
Proof. vm_compute; reflexivity. Qed.
