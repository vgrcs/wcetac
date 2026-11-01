From Stdlib Require Import Lists.List QArith PArray Uint63.
From WcetProof Require Import Flow FlowArray.
Import ListNotations.
Open Scope Q_scope.

(* Test fixture construction only.  Production decoding uses the common
   validated array constructor, not these fixture helpers. *)
Fixpoint flow_test_fill {A} (xs : list A) (i : nat)
    (a : PArray.array@{flow_array_universe} A) :=
  match xs with
  | [] => a
  | x :: rest => flow_test_fill rest (S i) (PArray.set a (flow_array_index i) x)
  end.
Definition flow_test_qarray xs : PArray.array@{flow_array_universe} Q :=
  flow_test_fill xs 0 (PArray.make (flow_array_index (List.length xs)) 0).
Definition flow_test_columns xs : PArray.array@{flow_array_universe} Uint63.int :=
  flow_test_fill (map flow_array_index xs) 0
    (PArray.make (flow_array_index (List.length xs)) (flow_array_index 0)).
Definition flow_test_aw columns primal potential lower upper claimed :=
  FlowArrayWitness (flow_test_columns columns) (flow_test_qarray primal)
    (flow_test_qarray potential) (flow_test_qarray lower) (flow_test_qarray upper) claimed.
Definition flow_array_test_graph := FlowGraph 3 0 2
  [FlowEdge 0 1 1 1; FlowEdge 1 2 1 2; FlowEdge 0 2 1 3].

Example flow_array_fractional : check_flow_array flow_array_test_graph
  (flow_test_aw [0%nat; 1%nat; 2%nat] [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = true.
Proof. vm_compute; reflexivity. Qed.
Example flow_array_permuted_columns : check_flow_array flow_array_test_graph
  (flow_test_aw [2%nat; 0%nat; 1%nat] [1; 0; 1] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = true.
Proof. vm_compute; reflexivity. Qed.
Example flow_array_duplicate_columns : check_flow_array flow_array_test_graph
  (flow_test_aw [0%nat; 0%nat; 2%nat] [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_array_out_of_range_column : check_flow_array flow_array_test_graph
  (flow_test_aw [0%nat; 1%nat; 3%nat] [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_array_missing_potential : check_flow_array flow_array_test_graph
  (flow_test_aw [0%nat; 1%nat; 2%nat] [1#2; 1#2; 1#2] [3; 2] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_array_self_loop :
  check_flow_array (FlowGraph 2 0 1 [FlowEdge 0 1 1 3; FlowEdge 0 0 2 4])
    (flow_test_aw [0%nat; 1%nat] [1; 2] [3; 0] [0; 0] [0; 4] 11) = true.
Proof. vm_compute; reflexivity. Qed.
Example flow_array_understated_bound : check_flow_array flow_array_test_graph
  (flow_test_aw [0%nat; 1%nat; 2%nat] [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 2) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_array_infeasible_primal : check_flow_array flow_array_test_graph
  (flow_test_aw [0%nat; 1%nat; 2%nat] [1; 0; 0] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_array_visits_once : flow_array_edge_visits
  (flow_array_scan 3
    (flow_test_aw [0%nat; 1%nat; 2%nat] [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3)
    (flow_edges flow_array_test_graph) 0 (flow_array_initial 3 3)) = 3%nat.
Proof. vm_compute; reflexivity. Qed.
Print Assumptions checked_flow_array_sound.
Print Assumptions flow_array_scan_visits.

Definition flow_indexed_test_witness := FlowWitness [2%nat; 0%nat; 1%nat]
  [1; 0; 1] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3.
Example flow_indexed_accepts :
  check_flow_indexed flow_array_test_graph flow_indexed_test_witness = true.
Proof. vm_compute; reflexivity. Qed.
Example flow_indexed_visits :
  check_flow_indexed_with_work flow_array_test_graph flow_indexed_test_witness = (true, 3%nat).
Proof. vm_compute; reflexivity. Qed.
Example flow_indexed_detailed_visits :
  match flow_array_witness_of_list flow_array_test_graph flow_indexed_test_witness with
  | Some a => check_flow_array_detailed_work flow_array_test_graph a
  | None => (false, (0%nat, 0%nat))
  end = (true, (3%nat, 3%nat)).
Proof. vm_compute; reflexivity. Qed.
Example flow_indexed_rejects_duplicate :
  check_flow_indexed flow_array_test_graph
    (FlowWitness [0%nat; 0%nat; 2%nat] [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_indexed_rejects_column_range :
  check_flow_indexed flow_array_test_graph
    (FlowWitness [0%nat; 1%nat; 3%nat] [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Example flow_indexed_rejects_dimensions :
  check_flow_indexed flow_array_test_graph
    (FlowWitness [0%nat; 1%nat; 2%nat] [1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3) = false.
Proof. vm_compute; reflexivity. Qed.
Print Assumptions checked_flow_indexed_sound.
