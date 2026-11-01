From Stdlib Require Import Lists.List ZArith QArith Lia.
From WcetProof Require Import Count Flow CountFlow.
Import ListNotations.
Open Scope Q_scope.

Definition projection_eps := CountEdge 0%nat 1%nat None.
Definition projection_first := CountEdge 1%nat 2%nat (Some 0%nat).
Definition projection_last := CountEdge 2%nat 3%nat (Some 1%nat).
Definition projection_counts := CountGraph 4 2 [0%nat]
  [projection_eps; projection_first; projection_last].
Definition projection_flow := FlowGraph 3 0 2
  [FlowEdge 0 1 1 3; FlowEdge 1 2 1 5].
Definition projection_nodes := [0%nat;0%nat;1%nat;2%nat].
Definition projection_count_witness := CountWitness
  [[0%Z;0%Z];[0%Z;0%Z];[1%Z;0%Z];[1%Z;1%Z]] [1%Z;1%Z].
Definition projection_flow_witness := FlowWitness [0%nat;1%nat] [1;1] [8;5;0] [0;0] [0;0] 8.

Example projection_reference_accepts : check_count_flow projection_counts projection_flow projection_nodes = true.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_short_table : check_count_flow projection_counts projection_flow [0%nat;1%nat;2%nat] = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_invalid_vertex : check_count_flow projection_counts projection_flow [0%nat;0%nat;1%nat;3%nat] = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_wrong_entry : check_count_flow projection_counts projection_flow [1%nat;0%nat;1%nat;2%nat] = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_epsilon_movement : check_count_flow projection_counts projection_flow [0%nat;1%nat;1%nat;2%nat] = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_dimension_swap : check_count_flow
  (CountGraph 4 2 [0%nat] [projection_eps; CountEdge 1 2 (Some 1%nat); projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_dimension_out_of_range : check_count_flow
  (CountGraph 4 2 [0%nat] [projection_eps; CountEdge 1 2 (Some 2%nat); projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_count_source_out_of_range : check_count_flow
  (CountGraph 4 2 [0%nat] [CountEdge 4 1 None; projection_first; projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_count_target_out_of_range : check_count_flow
  (CountGraph 4 2 [0%nat] [CountEdge 0 4 None; projection_first; projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_entry_out_of_range : check_count_flow
  (CountGraph 4 2 [4%nat] [projection_eps; projection_first; projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_count_dimensions : check_count_flow
  (CountGraph 4 3 [0%nat] [projection_eps; projection_first; projection_last])
  projection_flow projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_flow_entry_out_of_range : check_count_flow projection_counts
  (FlowGraph 3 3 2 [FlowEdge 0 1 1 3; FlowEdge 1 2 1 5]) projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_flow_exit_out_of_range : check_count_flow projection_counts
  (FlowGraph 3 0 3 [FlowEdge 0 1 1 3; FlowEdge 1 2 1 5]) projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.
Example projection_rejects_flow_endpoint : check_count_flow projection_counts
  (FlowGraph 3 0 2 [FlowEdge 0 3 1 3; FlowEdge 1 2 1 5]) projection_nodes = false.
Proof. vm_compute; reflexivity. Qed.

Definition projection_after_epsilon i := (0 + count_increment projection_eps i)%Z.
Definition projection_after_first i := (projection_after_epsilon i + count_increment projection_first i)%Z.
Definition projection_final_count i := (projection_after_first i + count_increment projection_last i)%Z.
Example projection_count_path : count_prefix projection_counts 3 projection_final_count 3.
Proof.
  unfold projection_final_count; apply (CountStep projection_counts projection_last projection_after_first 2).
  - unfold projection_after_first; apply (CountStep projection_counts projection_first projection_after_epsilon 1).
    + unfold projection_after_epsilon; apply (CountStep projection_counts projection_eps (fun _ => 0%Z) 0).
      * apply CountInitial; cbn; auto.
      * cbn; auto.
    + cbn; auto.
  - cbn; auto.
Qed.
Example projection_path_charge : count_flow_charge projection_flow projection_final_count == 8.
Proof. vm_compute; reflexivity. Qed.
Example projection_graph_bound : count_flow_charge projection_flow projection_final_count <= flow_claimed projection_flow_witness.
Proof.
  eapply (checked_count_flow_completed_bound projection_counts projection_count_witness projection_flow
    projection_flow_witness projection_nodes 3 projection_final_count 3).
  - vm_compute; reflexivity.
  - exact projection_reference_accepts.
  - vm_compute; reflexivity.
  - split; [reflexivity|]. intros i Hi; destruct i as [|[|i]]; try reflexivity; cbn in Hi; lia.
  - exact projection_count_path.
  - reflexivity.
Qed.
Print Assumptions checked_count_prefix_projects.
Print Assumptions checked_count_flow_completed_bound.
