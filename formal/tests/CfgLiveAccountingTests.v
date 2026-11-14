(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 AssemblyOrderSemantics CfgRound CfgLiveAccounting CfgBranchDecisionTests.
Import ListNotations.
Open Scope Z_scope.
Definition cfg_observe_live (result:machine_round_result (order_state * machine_round_prepared)) :=
 match result with RoundCoreUnknown _=>None | RoundCoreSuccess (_,prepared)=>
 Some (map cfg_live_occurrence (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared)))) end.
Example cfg_retirement_keeps_other_live_instruction :
 cfg_observe_live branch_lifetime_first=Some [None;Some (InstructionOccurrence 1 4);None].
Proof. vm_compute. reflexivity. Qed.
Example cfg_stalled_branch_is_not_lost :
 cfg_observe_live branch_comparison_first=Some [None;Some (InstructionOccurrence 1 4);None].
Proof. vm_compute. reflexivity. Qed.
Example cfg_selected_branch_remains_until_retirement :
 cfg_observe_live (branch_lifetime_next branch_lifetime_program branch_lifetime_first)=
 Some [None;Some (InstructionOccurrence 1 4);None].
Proof. vm_compute. reflexivity. Qed.
Example cfg_branch_retirement_removes_live_occurrence :
 cfg_observe_live (branch_lifetime_next branch_lifetime_program
 (branch_lifetime_next branch_lifetime_program branch_lifetime_first))=Some [None;None;None].
Proof. vm_compute. reflexivity. Qed.
Example cfg_repeated_address_fetch_has_new_identity :
 cfg_observe_live (branch_lifetime_next branch_lifetime_program
 (branch_lifetime_next branch_lifetime_program
 (branch_lifetime_next branch_lifetime_program branch_lifetime_first)))=
 Some [None;Some (InstructionOccurrence 2 0);None].
Proof. vm_compute. reflexivity. Qed.
Example cfg_flush_drops_only_unselected_slots :
 map cfg_live_occurrence (machine_round_slot_list (cfg_flush_slots (Some 1%nat)
 (MachineRoundSlots
 (RoundActive (round_test_task RoundDI 2 8 round_test_zero []))
 (RoundActive (round_test_task RoundEX 1 4 round_test_zero []))
 (RoundActive (round_test_task RoundMissFI 3 12 round_test_zero [])))))=
 [None;Some (InstructionOccurrence 1 4);None].
Proof. reflexivity. Qed.
