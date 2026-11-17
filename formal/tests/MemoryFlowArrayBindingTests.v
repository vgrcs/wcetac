(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MemoryFlowArrayBinding MemoryPipelineBoundTests
 MemoryPipelineInvariantTests Flow LabelledFlowArray LabelledFlowWork.
Import ListNotations.
Example memory_indexed_overlap_timing :
 memory_flow_binding_indexed_ok memory_pipeline_test_problem memory_pipeline_test_evidence 1
 memory_bound_graph (fun n=>n) memory_bound_dims = true.
Proof. vm_compute; reflexivity. Qed.
Example memory_indexed_undercharged :
 memory_flow_binding_indexed_ok memory_pipeline_test_problem memory_pipeline_test_evidence 1
 (FlowGraph 3 0 2 [FlowEdge 0 1 14 0;FlowEdge 1 2 14 1])
 (fun n=>n) memory_bound_dims = false.
Proof. vm_compute; reflexivity. Qed.
Example memory_indexed_missing_dimensions :
 memory_flow_binding_indexed_ok memory_pipeline_test_problem memory_pipeline_test_evidence 1
 memory_bound_graph (fun n=>n) (fun _=>Some []) = false.
Proof. vm_compute; reflexivity. Qed.
