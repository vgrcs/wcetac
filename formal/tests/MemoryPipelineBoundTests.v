(* SPDX-License-Identifier: BSD-3-Clause
   Component checks for the existing overlapping store/load annotation fixture.
   This starts with live pipeline work; independent initialized input admission
   is not claimed by this fixture. *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import Invariant Flow AssemblyMemoryCFGTests AssemblyMemoryPotentialTests
 MemoryPipelineInvariantTests MemoryPipelineClosure MemoryPipelineFlowBinding MemoryPipelineBound.
Import ListNotations.
Local Open Scope Q_scope.
Definition memory_bound_delay : Q := 1.
Definition memory_bound_graph := FlowGraph 3 0 2 [FlowEdge 0 1 14 1;FlowEdge 1 2 14 1].
Definition memory_bound_witness := FlowWitness [0%nat;1%nat] [1;1] [2;1;0] [0;0] [0;0] 2.
Definition memory_bound_dims i := nth_error [[0%nat];[1%nat];[]] i.
Example memory_overlap_bound_components_accept :
 memory_bound_components_check memory_pipeline_test_problem memory_pipeline_test_evidence 1
 memory_bound_graph memory_bound_witness (fun n=>n) memory_bound_dims
 memory_cfg_test_evidence [0%Z;4%Z] [] memory_test_offsets 2 [] 0=true.
Proof. vm_compute; reflexivity. Qed.
Example memory_undercharged_round_rejected :
 memory_flow_binding_ok memory_pipeline_test_problem memory_pipeline_test_evidence 1
 (FlowGraph 3 0 2 [FlowEdge 0 1 14 0;FlowEdge 1 2 14 1]) (fun n=>n) memory_bound_dims=false.
Proof. vm_compute; reflexivity. Qed.
Example memory_missing_flow_dimension_rejected :
 memory_flow_binding_ok memory_pipeline_test_problem memory_pipeline_test_evidence 1
 memory_bound_graph (fun n=>n) (fun _=>Some [])=false.
Proof. vm_compute; reflexivity. Qed.
Definition memory_inconsistent_exit_problem := MemoryLocalProblem
 memory_cfg_test_problem (memory_local_model memory_pipeline_test_problem)
 (memory_local_addresses memory_pipeline_test_problem) 12 (memory_local_entry memory_pipeline_test_problem).
Example memory_inconsistent_exit_rejected :
 memory_bound_components_check memory_inconsistent_exit_problem memory_pipeline_test_evidence 1
 memory_bound_graph memory_bound_witness (fun n=>n) memory_bound_dims
 memory_cfg_test_evidence [0%Z;4%Z] [] memory_test_offsets 2 [] 0=false.
Proof. vm_compute; reflexivity. Qed.
