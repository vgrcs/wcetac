(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import WordMemory LocalMachineProgram CfgFiniteCertificate
 MemoryPipelineFinite MemoryPipelineInputTests MemoryPipelineBoundTests.
Import ListNotations.
Definition memory_finite_cold_input := MemoryFiniteInput memory_input_test_code
 (LocalMachineParameters 3 1) 8
 (CfgFiniteValue 0 memory_input_test_registers false None None,[UninitializedWord]) 8.
Definition memory_finite_empty_certificate := MemoryFiniteCertificate 0 [] [] [] [] 0 [] []
 [0%Z;4%Z] [] [(0%Z,2%Z);(4%Z,1%Z);(8%Z,0%Z)] 2 [] 0 memory_cold_test_graph memory_cold_test_witness.
Example memory_finite_empty_evidence_rejected :
 memory_check_finite memory_finite_cold_input memory_finite_empty_certificate=None.
Proof. reflexivity. Qed.
