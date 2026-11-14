(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import Flow LabelledFlowArray CfgFlowArrayBinding CfgFlowBindingTests CfgCollectingTests.
Import ListNotations.
Definition cfg_test_array_row graph dimensions :=
 match labelled_flow_edges graph with
 | None=>false
 | Some edges=>cfg_flow_array_row_ok cfg_demo cfg_flow_fixture (3#2) graph edges
 (fun n=>n) (fun _=>Some dimensions) 0 end.
Example cfg_array_timing_fractional : cfg_test_array_row cfg_flow_fixture_graph [0%nat;1%nat]=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_array_timing_swapped : cfg_test_array_row cfg_flow_fixture_graph [1%nat;0%nat]=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_array_timing_omitted : cfg_test_array_row cfg_flow_fixture_graph [0%nat]=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_array_timing_out_of_range : cfg_test_array_row cfg_flow_fixture_graph [0%nat;2%nat]=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_array_timing_understated : cfg_test_array_row
 (FlowGraph 3 0 2 [FlowEdge 0 1 1 1;FlowEdge 0 2 1 1]) [0%nat;1%nat]=false.
Proof. vm_compute; reflexivity. Qed.
