(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import WireFlowWork Flow.
Import ListNotations.
Local Open Scope Z_scope.
Example flow_work_empty_vectors_fraction :
 read_flow_witness_work [0;0;0;0;0;1;2;9] =
 (Some(FlowWitness [] [] [] [] [] (Qmake 1 2),[9]),25%nat).
Proof. reflexivity. Qed.
Example flow_work_invalid_claim_denominator :
 read_flow_witness_work [0;0;0;0;0;1;0] = (None,24%nat).
Proof. reflexivity. Qed.
Example flow_work_invalid_vector_length :
 read_flow_witness_work [-1] = (None,3%nat).
Proof. reflexivity. Qed.
Example flow_work_truncated : read_flow_witness_work [0;0] = (None,10%nat).
Proof. reflexivity. Qed.

Example graph_work_one_edge :
 read_flow_graph_work [2;0;1;1;0;1;3;5;9] =
 (Some(FlowGraph 2 0 1 [FlowEdge 0 1 3 5],[9]),27%nat).
Proof. reflexivity. Qed.
Example graph_work_empty_edges :
 read_flow_graph_work [2;0;1;0] = (Some(FlowGraph 2 0 1 [],[]),14%nat).
Proof. reflexivity. Qed.
Example graph_work_negative_vertices : read_flow_graph_work [-1] = (None,3%nat).
Proof. reflexivity. Qed.
Example graph_work_truncated_edge : read_flow_graph_work [2;0;1;1;0] = (None,19%nat).
Proof. reflexivity. Qed.
