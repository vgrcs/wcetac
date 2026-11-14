(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import Flow FlowArray FlowTests CfgFlowCapacity.
Import ListNotations.
Definition cfg_capacity_graph := FlowGraph 3 0 2
 [FlowEdge 0 1 89 1;FlowEdge 1 2 89 2;FlowEdge 0 2 89 3].
Example cfg_capacity_covers_checked_total_rounds : cfg_flow_capacities_ok cfg_capacity_graph 5 2=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_capacity_understated_edge_rejected :
 cfg_flow_capacities_ok (FlowGraph 3 0 2 [FlowEdge 0 1 89 1;FlowEdge 1 2 88 2;FlowEdge 0 2 89 3]) 5 2=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_capacity_negative_edge_rejected :
 cfg_flow_capacities_ok (FlowGraph 3 0 2 [FlowEdge 0 1 (-1) 1]) 5 2=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_capacity_preserves_fractional_lp_witness : check_flow cfg_capacity_graph flow_test_witness=true.
Proof. vm_compute; reflexivity. Qed.

Example cfg_capacity_sparse_fractional_lp : check_flow_indexed cfg_capacity_graph flow_test_witness=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_capacity_sparse_edge_visits : snd (check_flow_indexed_with_work cfg_capacity_graph flow_test_witness)=3%nat.
Proof. vm_compute; reflexivity. Qed.

Example cfg_capacity_scan_once : snd (cfg_flow_capacities_work cfg_capacity_graph 5 2)=3%nat.
Proof. vm_compute; reflexivity. Qed.
