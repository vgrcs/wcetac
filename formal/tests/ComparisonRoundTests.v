(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
 AssemblyValueSemantics AssemblyOrderSemantics MachineRoundCore MachineRoundCoreTests
 BranchFlagDependencies MachineComparisonCommit ComparisonRound CollectingTimedRound LocalRoundTiming.
Import ListNotations.
Open Scope Z_scope.
Definition simultaneous_program pc :=
 if pc =? 0 then Some (OrderBase (LoopCompareZero R0))
 else if pc =? 4 then Some (OrderBase (LoopAdd R1 R1 1))
 else if pc =? 8 then Some (OrderBranch SignedGT 0)
 else if pc =? 12 then Some (OrderBase (LoopSub R2 R2 1)) else None.
Definition simultaneous_file := register_write round_test_zero R1 99.
Definition simultaneous_state := OrderState (LoopState 0 simultaneous_file false) false false.
Definition simultaneous_compare := round_test_task RoundMEM 2 0 round_test_zero [].
Definition simultaneous_numeric := round_test_task RoundEX 3 4 simultaneous_file [].
Definition simultaneous_branch := round_test_task RoundDI 4 8 round_test_zero [].
Definition simultaneous_core := round_test_core simultaneous_file
 (MachineRoundSlots (RoundActive simultaneous_compare) (RoundActive simultaneous_numeric)
 (RoundActive simultaneous_branch)) 5 12.
Definition simultaneous_result := comparison_round_prepare simultaneous_program round_test_model simultaneous_state simultaneous_core.
Definition simultaneous_observe {A : Type} (f : order_state -> machine_round_prepared -> A) result :=
 match result with RoundCoreSuccess (state,p)=>Some (f state p) | _=>None end.
Example simultaneous_retirement_execute_and_decode_stall :
 simultaneous_observe (fun state p=>
 (order_flags state,round_test_phase (round_core_slot0 (round_core_slots (machine_round_prepared_after p))),
 round_test_phase (round_core_slot1 (round_core_slots (machine_round_prepared_after p))),
 round_test_phase (round_core_slot2 (round_core_slots (machine_round_prepared_after p))))) simultaneous_result =
 Some ((true,false,false),None,Some RoundMEM,Some RoundDI).
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_preserves_numeric_buffer_without_early_commit :
 simultaneous_observe (fun state p=>
 (round_test_results (round_core_slot1 (round_core_slots (machine_round_prepared_after p))),
 register_read (round_core_registers (machine_round_prepared_after p)) R1)) simultaneous_result =
 Some (Some [(R1,100)],99).
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_branch_reads_published_flags_next_round :
 simultaneous_observe (fun state p=>match machine_branch_decode_slot simultaneous_program state
 (machine_round_prepared_after p) 2 with
 | Some (BranchDecoded captured next)=>Some (order_pc captured,order_pc next)
 | _=>None end) simultaneous_result = Some (Some (8,12)).
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_single_retirement_event :
 simultaneous_observe (fun state p=>machine_round_prepared_events p) simultaneous_result =
 Some [RoundRetireObservation (InstructionOccurrence 2 0) 4 (fun _=>None)].
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_retired_slot_not_reissued :
 simultaneous_observe (fun state p=>(round_core_next_issue (machine_round_prepared_after p),
 round_core_fetch_pc (machine_round_prepared_after p))) simultaneous_result = Some (5%nat,12).
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_no_access_has_one_round_charge :
 simultaneous_observe (fun state p=>local_round_charge 7 (machine_local_prepared_label p)) simultaneous_result = Some 1%Q.
Proof. vm_compute. reflexivity. Qed.
Definition simultaneous_fetch_core := round_test_core simultaneous_file
 (MachineRoundSlots (RoundActive simultaneous_compare) (RoundActive simultaneous_numeric)
 (RoundReusable RoundReady)) 4 12.
Definition simultaneous_fetch_result := comparison_round_prepare simultaneous_program round_test_model simultaneous_state simultaneous_fetch_core.
Example simultaneous_fetch_miss_cache_published_with_cmp_flags :
 simultaneous_observe (fun state p=>(order_flags state,round_core_cache (machine_round_prepared_after p) 12,
 round_test_phase (round_core_slot2 (round_core_slots (machine_round_prepared_after p))),machine_local_prepared_label p)) simultaneous_fetch_result =
 Some ((true,false,false),Some (0%nat,12),Some RoundMissFI,LocalCacheMiss).
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_fetch_miss_one_charge_not_sum_of_stage_costs :
 simultaneous_observe (fun state p=>local_round_charge 7 (machine_local_prepared_label p)) simultaneous_fetch_result = Some 7%Q.
Proof. vm_compute. reflexivity. Qed.
Definition simultaneous_warm_core := MachineRoundCore simultaneous_file 12 (round_core_slots simultaneous_fetch_core)
 4 7 (fun pc=>if pc =? 12 then Some (0%nat,12) else None) (round_core_service simultaneous_fetch_core).
Example simultaneous_fetch_hit :
 simultaneous_observe (fun state p=>(machine_local_prepared_label p,
 round_test_phase (round_core_slot2 (round_core_slots (machine_round_prepared_after p)))))
 (comparison_round_prepare simultaneous_program round_test_model simultaneous_state simultaneous_warm_core) =
 Some (LocalCacheHit,Some RoundDI).
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_branch_fetch_supported :
 simultaneous_observe (fun state p=>round_test_phase (round_core_slot2 (round_core_slots (machine_round_prepared_after p))))
 (comparison_round_prepare simultaneous_program round_test_model simultaneous_state
 (round_test_core simultaneous_file (round_core_slots simultaneous_fetch_core) 4 8)) = Some (Some RoundMissFI).
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_invalid_provenance_not_accepted :
 comparison_round_prepare simultaneous_program round_test_model
 (OrderState (LoopState 0 (register_write simultaneous_file R0 1) false) false false) simultaneous_core =
 RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute. reflexivity. Qed.
Example simultaneous_retirement_selection_slot_two :
 simultaneous_observe (fun state p=>round_test_phase (round_core_slot2 (round_core_slots (machine_round_prepared_after p))))
 (comparison_round_prepare simultaneous_program round_test_model simultaneous_state
 (round_test_core simultaneous_file (MachineRoundSlots (RoundActive simultaneous_branch)
 (RoundActive simultaneous_numeric) (RoundActive simultaneous_compare)) 5 12)) = Some None.
Proof. vm_compute. reflexivity. Qed.
