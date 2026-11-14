(* SPDX-License-Identifier: BSD-3-Clause
   Independent input admission cannot be replaced by a live-entry certificate. *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 WordMemory AssemblyValues AssemblyWordMemory AssemblyMemoryCFG
 MemoryPipelineInput MemoryPipelineRoundTests MemoryPipelineBoundTests MemoryPipelineInvariantTests
 AssemblyMemoryCFGTests AssemblyMemoryPotentialTests.
Import ListNotations.
Definition memory_input_test_code :=
 [(0%Z,MemoryCfgAccess(WordMemoryInstruction R0 0 (WordStore R1)));
  (4%Z,MemoryCfgAccess(WordMemoryInstruction R0 0 (WordLoad R2)))].
Definition memory_input_test_registers := map
 (fun k=>if Nat.eqb k 1 then SignedInterval 5 5 else SignedInterval 0 0) (seq 0 16).
Example memory_input_word_code_admitted : memory_code_supported memory_input_test_code=true.
Proof. reflexivity. Qed.
Example memory_input_pc_load_rejected :
 memory_code_supported [(0%Z,MemoryCfgAccess(WordMemoryInstruction R0 0 (WordLoad PC)))]=false.
Proof. reflexivity. Qed.
Example memory_input_unaligned_instruction_rejected :
 memory_code_supported [(1%Z,MemoryCfgAccess(WordMemoryInstruction R0 0 (WordLoad R2)))]=false.
Proof. reflexivity. Qed.
Example memory_input_rejects_live_entry_evidence :
 memory_input_bound_check memory_input_test_code memory_round_test_model 8 memory_input_test_registers
 0 false None None [UninitializedWord] 8 memory_pipeline_test_evidence memory_bound_delay
 memory_bound_graph memory_bound_witness (fun n=>n) memory_bound_dims
 memory_cfg_test_evidence [0%Z;4%Z] [] memory_test_offsets 2 [] 0=false.
Proof. vm_compute; reflexivity. Qed.

From WcetProof Require Import Flow.
Local Open Scope Q_scope.
(* A deliberately coarse timing graph for the cold-entry extraction test.
   Exact LP optimum is 14 self-transitions plus the single exit transition. *)
Definition memory_cold_test_graph := FlowGraph 2 0 1 [FlowEdge 0 0 14 1;FlowEdge 0 1 14 1].
Definition memory_cold_test_witness := FlowWitness [0%nat;1%nat] [14;1] [1;0] [0;0] [1;0] 15.
