(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
 AssemblyOrderSemantics AssemblyOrderValues MachineRoundCore CollectingSlots
 CollectingBranchBoundary MachineComparisonCommit MachineComparisonCommitTests MachineRoundCoreTests BranchFlagDependencies CollectingComparisonCommit BranchDecodeValues.
Import ListNotations.
Open Scope Z_scope.
Definition publication_program pc := if pc =? 0 then Some (OrderBase (LoopCompareZero R0))
 else if pc =? 4 then Some (OrderBranch SignedGT 0) else None.
Definition publication_registers := register_write (fun _=>SignedInterval (-1) 1) R1 (SignedInterval 99 99).
Definition publication_operands := fun _ : nat => SignedInterval (-1) 1.
Definition publication_cache address := if address =? 0 then Some (0%nat,0) else None.
Definition publication_compare := CollectingTask (InstructionOccurrence 2 0) 4 RoundMEM publication_operands [] publication_cache.
Definition publication_branch := CollectingTask (InstructionOccurrence 3 4) 8 RoundDI publication_operands [] publication_cache.
Definition publication_slots := CollectingSlots (CollectingActive publication_compare)
 (CollectingActive publication_branch) (CollectingReusable RoundReady).
Definition publication_core := CollectingCore publication_registers 12 publication_slots 4 7 publication_cache.
Definition publication_value := OrderValue (ValueState 0 publication_registers false) None None.
Definition publication_result := collecting_comparison_commit publication_program (publication_value,publication_core) 0.
Example publication_keeps_comparison_partitions :
 option_map (map (fun a=>(value_zero (order_value_core (fst a)),order_value_signed (fst a),order_value_unsigned (fst a)))) publication_result =
 Some [(true,Some false,Some false);(false,Some true,Some false);(false,Some false,Some false)].
Proof. vm_compute. reflexivity. Qed.
Example publication_preserves_unrelated_committed_register :
 option_map (map (fun a=>register_read (collecting_registers (snd a)) R1)) publication_result =
 Some [SignedInterval 99 99;SignedInterval 99 99;SignedInterval 99 99].
Proof. vm_compute. reflexivity. Qed.
Example publication_keeps_younger_live_branch :
 option_map (map (fun a=>collecting_slot1 (collecting_core_slots (snd a)))) publication_result =
 Some [CollectingActive publication_branch;CollectingActive publication_branch;CollectingActive publication_branch].
Proof. vm_compute. reflexivity. Qed.
Example publication_retired_pc_distinct_from_fetch :
 option_map (map (fun a=>(register_read (collecting_registers (snd a)) R15,collecting_fetch_pc (snd a)))) publication_result =
 Some [(SignedInterval 4 4,12);(SignedInterval 4 4,12);(SignedInterval 4 4,12)].
Proof. vm_compute. reflexivity. Qed.
Example publication_preserves_cache_and_counters :
 option_map (map (fun a=>(collecting_cache (snd a) 0,collecting_next_issue (snd a),collecting_next_request (snd a)))) publication_result =
 Some [(Some (0%nat,0),4%nat,7%nat);(Some (0%nat,0),4%nat,7%nat);(Some (0%nat,0),4%nat,7%nat)].
Proof. vm_compute. reflexivity. Qed.
Example publication_then_calculated_branch_targets :
 option_map (map (fun a=>option_map (map (fun b=>value_pc (order_value_core b)))
 (branch_value_targets publication_program (collecting_task_occurrence publication_branch) (fst a)))) publication_result =
 Some [Some [8];Some [8];Some [0]].
Proof. vm_compute. reflexivity. Qed.
Example publication_cannot_repeat_in_consumed_slot :
 option_map (map (fun a=>collecting_comparison_commit publication_program a 0)) publication_result = Some [None;None;None].
Proof. vm_compute. reflexivity. Qed.
Example publication_does_not_treat_di_as_retirement :
 collecting_comparison_commit publication_program (publication_value,publication_core) 1 = None.
Proof. vm_compute. reflexivity. Qed.
Example publication_invalid_index_is_unsupported :
 collecting_comparison_commit publication_program (publication_value,publication_core) 3 = None.
Proof. vm_compute. reflexivity. Qed.
Example publication_slot_one_preserves_other_slots :
 collecting_comparison_replace publication_slots 1 =
 Some (CollectingSlots (CollectingActive publication_compare) (CollectingReusable RoundOldDone) (CollectingReusable RoundReady)).
Proof. reflexivity. Qed.

Example publication_concrete_fixture_ready :
 comparison_retirement_ready commit_program commit_state commit_core 0.
Proof.
 exists commit_compare,(LoopCompareZero R0),R0,0.
 repeat split; try reflexivity.
 intros other Hin. cbn [branch_pending_occurrences machine_round_slot_list round_core_slots
 commit_core round_test_core commit_slots round_core_slot0 round_core_slot1 round_core_slot2
 flat_map app round_core_task_occurrence commit_compare commit_branch round_test_task] in Hin.
 destruct Hin as [E|[E|[]]]; subst other; vm_compute; auto.
Qed.
Example publication_ready_has_actual_successor :
 exists next after event, machine_comparison_commit commit_program commit_state commit_core 0 = Some (next,after,event).
Proof. apply machine_comparison_commit_progress. exact publication_concrete_fixture_ready. Qed.
