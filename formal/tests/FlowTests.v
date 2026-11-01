From Stdlib Require Import Lists.List QArith.
From WcetProof Require Import Flow.
Import ListNotations.
Open Scope Q_scope.

Definition flow_test_graph := FlowGraph 3 0 2
  [FlowEdge 0 1 1 1; FlowEdge 1 2 1 2; FlowEdge 0 2 1 3].
Definition flow_test_witness := FlowWitness [0%nat; 1%nat; 2%nat]
  [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3.
Example flow_accepts_fractional_optimum : check_flow flow_test_graph flow_test_witness = true.
Proof. vm_compute; reflexivity. Qed.
Example flow_rejects_understated_claim : check_flow flow_test_graph
  (FlowWitness [0%nat; 1%nat; 2%nat] [1#2; 1#2; 1#2]
    [3; 2; 0] [0; 0; 0] [0; 0; 0] 2) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_rejects_duplicate_columns : check_flow flow_test_graph
  (FlowWitness [0%nat; 0%nat; 2%nat] [1#2; 1#2; 1#2]
    [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_rejects_missing_potential : check_flow flow_test_graph
  (FlowWitness [0%nat; 1%nat; 2%nat] [1#2; 1#2; 1#2]
    [3; 2] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_rejects_negative_upper : check_flow flow_test_graph
  (FlowWitness [0%nat; 1%nat; 2%nat] [1#2; 1#2; 1#2]
    [3; 2; 0] [0; 0; 0] [0; 0; -1] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_accepts_self_loop :
  check_flow (FlowGraph 2 0 1 [FlowEdge 0 1 1 3; FlowEdge 0 0 2 4])
    (FlowWitness [0%nat; 1%nat] [1; 2] [3; 0] [0; 0] [0; 4] 11) = true.
Proof. vm_compute; reflexivity. Qed.
Example flow_rejects_infeasible_primal : check_flow flow_test_graph
  (FlowWitness [0%nat; 1%nat; 2%nat] [1; 0; 0]
    [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Print Assumptions checked_flow_sound.
