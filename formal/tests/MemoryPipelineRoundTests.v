(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 WordMemory MachineInstructions
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyWordMemory AssemblyMemoryCFG
 MemoryPipelineRound MachineRoundCore LRSemantics AssemblyMemoryCFGTests.
Import ListNotations.
Definition memory_round_test_file : register_file Z := fun k=>if Nat.eqb k 1 then 5%Z else 0%Z.
Definition memory_round_test_state : memory_cfg_state :=
 (OrderState (LoopState 0 memory_round_test_file false) false false,fun _=>0%Z).
Definition memory_round_test_cache : machine_round_cache := fun _=>None.
Definition memory_round_test_store := MachineRoundTask (InstructionOccurrence 0 0) 4 RoundMEM
 memory_round_test_file [] memory_round_test_cache.
Definition memory_round_test_load := MachineRoundTask (InstructionOccurrence 1 4) 8 RoundEX
 memory_round_test_file [] memory_round_test_cache.
Definition memory_round_test_model := MachineRoundModel (fun _=>None) 3 0 1 1.
Definition memory_round_test_core := MachineRoundCore memory_round_test_file 8
 (MachineRoundSlots (RoundActive memory_round_test_store) (RoundActive memory_round_test_load) (RoundReusable RoundReady))
 2 0 memory_round_test_cache (lr_service_initial 0).
Definition memory_round_test_first := memory_pipeline_prepare memory_cfg_test_problem memory_round_test_model
 memory_round_test_state memory_round_test_core.
Example memory_store_and_younger_load_advance_together :
 match memory_round_test_first with
 | RoundCoreSuccess(state,prepared)=>
 (snd state 0%nat, match round_core_slot1(round_core_slots(machine_round_prepared_after prepared)) with
 | RoundActive task=>round_core_task_phase task | _=>RoundDI end)
 | _=>(0%Z,RoundDI) end=(5%Z,RoundMEM).
Proof. reflexivity. Qed.
Definition memory_round_test_second := match memory_round_test_first with
 | RoundCoreSuccess(state,prepared)=>memory_pipeline_prepare memory_cfg_test_problem memory_round_test_model
 state (machine_round_prepared_after prepared)
 | RoundCoreUnknown reason=>RoundCoreUnknown reason end.
Example younger_load_sees_older_store :
 match memory_round_test_second with
 | RoundCoreSuccess(state,prepared)=>
 (register_read (loop_registers(order_core(fst state))) R2,
 register_read (round_core_registers(machine_round_prepared_after prepared)) R2,order_pc(fst state))
 | _=>(0%Z,0%Z,0%Z) end=(5%Z,5%Z,8%Z).
Proof. reflexivity. Qed.
Example data_store_keeps_instruction_cache :
 match memory_round_test_first with
 | RoundCoreSuccess(_,prepared)=>round_core_cache(machine_round_prepared_after prepared) 0%Z
 | _=>Some (99%nat,0%Z) end=None.
Proof. reflexivity. Qed.
Definition memory_round_private_file : register_file Z := fun key=>
 if Nat.eqb key 16 then 99%Z else memory_round_test_file key.
Definition memory_round_private_core := MachineRoundCore memory_round_private_file 8
 (round_core_slots memory_round_test_core) 2 0 memory_round_test_cache (lr_service_initial 0).
Example memory_commit_preserves_core_private_slot :
 match memory_pipeline_prepare memory_cfg_test_problem memory_round_test_model memory_round_test_state memory_round_private_core with
 |RoundCoreSuccess(_,prepared)=>round_core_registers(machine_round_prepared_after prepared) 16%nat
 |_=>0%Z end=99%Z.
Proof. reflexivity. Qed.
