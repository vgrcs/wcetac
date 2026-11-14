(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 WordMemory MachineInstructions
 AssemblyValues AssemblyOrderValues AssemblyWordMemory AssemblyMemoryCFG AssemblyMemoryCFGTests
 MachineRoundCore CollectingSlots CollectingRound MemoryPipelineCollecting MemoryPipelineCollectingSound
 MemoryPipelineRoundTests.
Import ListNotations.
Definition memory_collecting_file := value_registers(order_value_core memory_cfg_test_value).
Definition memory_collecting_store := CollectingTask (InstructionOccurrence 0 0) 4 RoundMEM
 memory_collecting_file [] memory_round_test_cache.
Definition memory_collecting_load := CollectingTask (InstructionOccurrence 1 4) 8 RoundEX
 memory_collecting_file [] memory_round_test_cache.
Definition memory_collecting_core := CollectingCore memory_collecting_file 8
 (CollectingSlots (CollectingActive memory_collecting_store)(CollectingActive memory_collecting_load)(CollectingReusable RoundReady))
 2 0 memory_round_test_cache.
Definition memory_collecting_first := amemory_prepare memory_cfg_test_problem memory_round_test_model
 memory_cfg_test_initial memory_collecting_core.
Definition memory_collecting_second := match memory_collecting_first with
 | RoundCoreSuccess [(state,prepared)]=>amemory_prepare memory_cfg_test_problem memory_round_test_model state
   (collecting_prepared_after prepared)
 | _=>RoundCoreUnknown RoundInvalidTask end.
Example memory_collecting_store_and_load_overlap :
 match memory_collecting_first with
 | RoundCoreSuccess [(state,prepared)]=>
 (snd state,match collecting_slot1(collecting_core_slots(collecting_prepared_after prepared)) with
 | CollectingActive task=>collecting_task_phase task | _=>RoundDI end)
 | _=>([],RoundDI) end=([InitializedWord(SignedInterval 5 5)],RoundMEM).
Proof. reflexivity. Qed.
Example memory_collecting_load_sees_store :
 match memory_collecting_second with
 | RoundCoreSuccess [(state,prepared)]=>
 (register_read(value_registers(order_value_core(fst state))) R2,
 register_read(collecting_registers(collecting_prepared_after prepared)) R2)
 | _=>(SignedInterval 0 0,SignedInterval 0 0) end=(SignedInterval 5 5,SignedInterval 5 5).
Proof. reflexivity. Qed.
Definition memory_collecting_fetch := CollectingCore memory_collecting_file 0
 (CollectingSlots(CollectingReusable RoundReady)(CollectingReusable RoundReady)(CollectingReusable RoundReady))
 0 0 memory_round_test_cache.
Example memory_fetch_uncertainty_keeps_both_outcomes :
 match amemory_issue memory_cfg_test_problem memory_round_test_model memory_collecting_fetch with
 | RoundCoreSuccess outputs=>map collecting_issue_hit outputs | _=>[] end=[true;false].
Proof. reflexivity. Qed.
