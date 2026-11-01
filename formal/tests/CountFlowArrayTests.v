From Stdlib Require Import Lists.List ZArith QArith Lia.
From WcetProof Require Import Count Flow CountArray FlowArray CountFlow CountFlowArray CountFlowTests.
Import ListNotations.
Open Scope Q_scope.

Example projection_indexed_accepts : check_count_flow_indexed projection_counts projection_flow projection_nodes = true.
Proof. vm_compute; reflexivity. Qed.
Example projection_indexed_exact_work : check_count_flow_indexed_with_work projection_counts projection_flow projection_nodes = (true,8%nat).
Proof. vm_compute; reflexivity. Qed.
Example projection_indexed_bad_shape_no_visits : check_count_flow_indexed_with_work projection_counts projection_flow [] = (false,0%nat).
Proof. vm_compute; reflexivity. Qed.
Example projection_indexed_invalid_node_visits : check_count_flow_indexed_with_work projection_counts projection_flow
  [0%nat;0%nat;1%nat;3%nat] = (false,8%nat).
Proof. vm_compute; reflexivity. Qed.
Example projection_indexed_epsilon_mismatch : check_count_flow_indexed projection_counts projection_flow
  [0%nat;1%nat;1%nat;2%nat] = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_indexed_wrong_edge : check_count_flow_indexed
  (CountGraph 4 2 [0%nat] [projection_eps; CountEdge 1 2 (Some 1%nat); projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_indexed_out_of_bounds_edge : check_count_flow_indexed
  (CountGraph 4 2 [0%nat] [projection_eps; CountEdge 1 2 (Some 200%nat); projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_indexed_out_of_bounds_node : check_count_flow_indexed
  (CountGraph 4 2 [0%nat] [CountEdge 200 1 None; projection_first; projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_indexed_graph_bound : count_flow_charge projection_flow projection_final_count <= flow_claimed projection_flow_witness.
Proof.
  eapply (checked_count_flow_indexed_completed_bound projection_counts projection_count_witness projection_flow
    projection_flow_witness projection_nodes 3 projection_final_count 3).
  - vm_compute; reflexivity.
  - exact projection_indexed_accepts.
  - vm_compute; reflexivity.
  - split; [reflexivity|]. intros i Hi; destruct i as [|[|i]]; try reflexivity; cbn in Hi; lia.
  - exact projection_count_path.
  - reflexivity.
Qed.
Print Assumptions check_count_flow_indexed_refines.
Print Assumptions check_count_flow_indexed_with_work_exact_visits.
Print Assumptions checked_count_flow_indexed_completed_bound.
