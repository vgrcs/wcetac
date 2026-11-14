(* SPDX-License-Identifier: BSD-3-Clause
   Fixed-length traces below are regression fixtures, not analyzer unfolding. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
 AssemblyValueSemantics AssemblyOrderSemantics MachineRoundCore MachineRoundCoreTests
 ComparisonRound BranchFlagDependencies CollectingSlots CollectingComparisonStages.
Import ListNotations.
Open Scope Z_scope.
Definition phases_program pc := if pc =? 0 then Some (OrderBase (LoopCompareZero R0)) else None.
Definition phases_state := OrderState (LoopState 0 round_test_zero false) false false.
Definition phases_core := machine_round_initial round_test_model round_test_zero 0.
Fixpoint phases_run rounds state core := match rounds with
 | O=>Some (state,core)
 | S n=>match comparison_pipeline_prepare phases_program round_test_model state core with
   | RoundCoreSuccess (next,prepared)=>phases_run n next (machine_round_prepared_after prepared)
   | RoundCoreUnknown _=>None end end.
Definition phases_observe rounds := option_map (fun pair=>
 (order_flags (fst pair),round_test_phase (round_core_slot0 (round_core_slots (snd pair)))))
 (phases_run rounds phases_state phases_core).
Example comparison_cold_fetch_to_retirement :
 map phases_observe [1%nat;2%nat;3%nat;4%nat;5%nat] =
 [Some ((false,false,false),Some RoundMissFI);
 Some ((false,false,false),Some RoundDI);
 Some ((false,false,false),Some RoundEX);
 Some ((false,false,false),Some RoundMEM);
 Some ((true,false,false),None)].
Proof. vm_compute. reflexivity. Qed.
Example comparison_fetch_cache_published_once :
 option_map (fun pair=>(round_core_next_request (snd pair),round_core_next_issue (snd pair),round_core_cache (snd pair) 0))
 (phases_run 5 phases_state phases_core) = Some (1%nat,1%nat,Some (0%nat,0)).
Proof. vm_compute. reflexivity. Qed.
Example comparison_pc_commits_at_retirement :
 option_map (fun pair=>(order_pc (fst pair),register_read (round_core_registers (snd pair)) R15))
 (phases_run 4 phases_state phases_core) = Some (0,0) /\
 option_map (fun pair=>(order_pc (fst pair),register_read (round_core_registers (snd pair)) R15))
 (phases_run 5 phases_state phases_core) = Some (4,4).
Proof. split; vm_compute; reflexivity. Qed.
Definition phases_di_task := round_test_task RoundDI 2 0 round_test_zero [].
Definition phases_di_core := round_test_core (register_write round_test_zero R0 7)
 (MachineRoundSlots (RoundActive phases_di_task) (RoundReusable RoundReady) (RoundReusable RoundReady)) 3 4.
Example comparison_decode_recaptures_current_operand :
 match comparison_round_other_slot phases_program (comparison_round_model phases_program round_test_model)
 phases_di_core (Some 0%nat) 0 (RoundActive phases_di_task) with
 | RoundCoreSuccess output=>round_test_operand (machine_round_output_slot output) R0
 | _=>None end = Some 7.
Proof. vm_compute. reflexivity. Qed.
Definition phases_hazard_program pc := if pc =? 0 then Some (OrderBase (LoopCompareZero SL))
 else Some (OrderBase (LoopAdd R10 R10 1)).
Definition phases_cmp_ex := round_test_task RoundEX 2 0 round_test_zero [].
Definition phases_num_di := round_test_task RoundDI 3 4 round_test_zero [].
Definition phases_hazard_core := round_test_core round_test_zero
 (MachineRoundSlots (RoundActive phases_cmp_ex) (RoundActive phases_num_di) (RoundReusable RoundReady)) 4 8.
Example comparison_alias_reservation_blocks_numeric_decode :
 comparison_round_other_slot phases_hazard_program (comparison_round_model phases_hazard_program round_test_model)
 phases_hazard_core (Some 1%nat) 1 (RoundActive phases_num_di) =
 RoundCoreSuccess (MachineRoundSlotOutput (RoundActive phases_num_di) None).
Proof. vm_compute. reflexivity. Qed.
Example comparison_numeric_writer_blocks_comparison_decode :
 comparison_round_clear phases_hazard_program
 (round_test_core round_test_zero (MachineRoundSlots (RoundActive (round_test_task RoundDI 3 0 round_test_zero []))
 (RoundActive (round_test_task RoundEX 2 4 round_test_zero [])) (RoundReusable RoundReady)) 4 8)
 [register_key SL;register_key CPSR] = false.
Proof. vm_compute. reflexivity. Qed.
Example comparison_unknown_reservation_blocks_decode :
 comparison_round_clear (fun _=>None) phases_hazard_core [register_key R0] = false.
Proof. vm_compute. reflexivity. Qed.
Example comparison_pc_operand_is_unsupported :
 comparison_round_fetch_supported (OrderBase (LoopCompareZero PC)) = false.
Proof. reflexivity. Qed.
Definition phases_abstract_task := CollectingTask (InstructionOccurrence 2 0) 4 RoundEX
 (fun _=>SignedInterval (-10) 10) [] (fun _=>None).
Definition phases_abstract_core := CollectingCore (fun _=>SignedInterval (-20) 20) 4
 (CollectingSlots (CollectingActive phases_abstract_task) (CollectingReusable RoundReady)
 (CollectingReusable RoundReady)) 3 7 (fun _=>None).
Example comparison_collecting_execute_preserves_operand_interval :
 match collecting_comparison_stage phases_program phases_abstract_core None 0 phases_abstract_task
 [register_key R0;register_key CPSR] with
 | RoundCoreSuccess output=>match collecting_output_slot output with
   | CollectingActive task=>Some (collecting_task_phase task,register_read (collecting_task_operands task) R0)
   | _=>None end
 | _=>None end = Some (RoundMEM,SignedInterval (-10) 10).
Proof. reflexivity. Qed.
Example comparison_collecting_own_resource_blocks_other_decode :
 collecting_comparison_clear phases_program phases_abstract_core [register_key R0] = false.
Proof. vm_compute. reflexivity. Qed.
