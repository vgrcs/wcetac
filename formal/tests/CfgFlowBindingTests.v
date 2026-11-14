(* SPDX-License-Identifier: BSD-3-Clause
   The first-row fixture tests binding only, not a complete WCET certificate. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import Invariant Flow LabelledFlow LocalRoundTiming
 CfgLocalClosure CfgTimingCoverage CfgFlowBinding CfgCollectingTests.
Import ListNotations.
Definition cfg_flow_fixture : invariant_evidence cfg_annotation :=
 {| annotation_count:=3; entry_reference:=0;
 annotation_at:=fun _=>Some (cfg_local_entry cfg_demo);
 coverage_at:=fun _=>Some [Some 1%nat;Some 2%nat] |}.
Definition cfg_flow_fixture_graph := FlowGraph 3 0 2
 [FlowEdge 0 1 1 1;FlowEdge 0 2 1 2].
Definition cfg_flow_fixture_dims := fun _:nat=>Some [0%nat;1%nat].
Example cfg_flow_first_row_fractional_delay :
 cfg_flow_row_ok cfg_demo cfg_flow_fixture (3#2) cfg_flow_fixture_graph (fun n=>n) cfg_flow_fixture_dims 0=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_flow_understated_miss_rejected :
 cfg_flow_row_ok cfg_demo cfg_flow_fixture (3#2)
 (FlowGraph 3 0 2 [FlowEdge 0 1 1 1;FlowEdge 0 2 1 1]) (fun n=>n) cfg_flow_fixture_dims 0=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_flow_swapped_dimensions_rejected :
 cfg_flow_row_ok cfg_demo cfg_flow_fixture (3#2) cfg_flow_fixture_graph (fun n=>n)
 (fun _=>Some [1%nat;0%nat]) 0=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_flow_omitted_dimension_rejected :
 cfg_flow_row_ok cfg_demo cfg_flow_fixture (3#2) cfg_flow_fixture_graph (fun n=>n)
 (fun _=>Some [0%nat]) 0=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_flow_out_of_range_dimension_rejected :
 cfg_flow_row_ok cfg_demo cfg_flow_fixture (3#2) cfg_flow_fixture_graph (fun n=>n)
 (fun _=>Some [0%nat;2%nat]) 0=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_flow_wrong_source_rejected :
 cfg_flow_row_ok cfg_demo cfg_flow_fixture (3#2)
 (FlowGraph 3 0 2 [FlowEdge 1 1 1 1;FlowEdge 0 2 1 2]) (fun n=>n) cfg_flow_fixture_dims 0=false.
Proof. vm_compute; reflexivity. Qed.
Definition cfg_flow_terminal_problem := CfgLocalProblem (fun _=>None) cfg_demo_model [] 0 (cfg_local_entry cfg_demo).
Definition cfg_flow_terminal_fixture : invariant_evidence cfg_annotation :=
 {| annotation_count:=1; entry_reference:=0;
 annotation_at:=fun _=>Some (cfg_local_entry cfg_demo); coverage_at:=fun _=>Some [] |}.
Example cfg_flow_false_terminal_vertex_rejected :
 cfg_flow_row_ok cfg_flow_terminal_problem cfg_flow_terminal_fixture 1 cfg_flow_fixture_graph
 (fun n=>n) (fun _=>Some []) 0=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_flow_wrong_entry_rejected :
 cfg_flow_binding_ok cfg_demo cfg_flow_fixture 1 cfg_flow_fixture_graph
 (fun _=>1%nat) cfg_flow_fixture_dims=false.
Proof. vm_compute; reflexivity. Qed.
Definition cfg_flow_fixture_delay : Q := 3#2.
