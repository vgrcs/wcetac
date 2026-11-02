(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Local graph-row witnesses reuse the untrusted invariant fixture. These
   two count edges cover its first row only; this is deliberately not a
   purported complete count/LP certificate. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import Invariant Count Flow CollectingInvariant
  CollectingGraph CollectingInvariantTests.
Import ListNotations.

Definition graph_test_count := CountGraph 10 2 [0%nat]
  [CountEdge 0 1 (Some 0%nat); CountEdge 0 2 (Some 1%nat)].
Definition graph_test_flow := FlowGraph 3 0 2
  [FlowEdge 0 1 1 1; FlowEdge 0 2 1 2].
Definition graph_test_projection := repeat 2%nat 10.
Definition graph_test_edge_references source :=
  Some (if Nat.eqb source 0 then [0%nat; 1%nat] else []).
Definition graph_test_first_row cg fg references :=
  collecting_graph_row_ok invariant_test_program invariant_test_parameters
    invariant_test_evidence cg fg graph_test_projection references 0.

Example graph_first_row_covers_hit_and_fractional_miss :
  graph_test_first_row graph_test_count graph_test_flow graph_test_edge_references = true.
Proof. vm_compute; reflexivity. Qed.

Example graph_fractional_delay_requires_outward_cost :
  graph_test_first_row graph_test_count
    (FlowGraph 3 0 2 [FlowEdge 0 1 1 1; FlowEdge 0 2 1 1])
    graph_test_edge_references = false.
Proof. vm_compute; reflexivity. Qed.

Example graph_wrong_count_source_rejected :
  graph_test_first_row
    (CountGraph 10 2 [0%nat]
      [CountEdge 1 1 (Some 0%nat); CountEdge 0 2 (Some 1%nat)])
    graph_test_flow graph_test_edge_references = false.
Proof. vm_compute; reflexivity. Qed.

Example graph_wrong_count_target_rejected :
  graph_test_first_row
    (CountGraph 10 2 [0%nat]
      [CountEdge 0 2 (Some 0%nat); CountEdge 0 2 (Some 1%nat)])
    graph_test_flow graph_test_edge_references = false.
Proof. vm_compute; reflexivity. Qed.

Example graph_round_cannot_be_uncounted :
  graph_test_first_row
    (CountGraph 10 2 [0%nat]
      [CountEdge 0 1 None; CountEdge 0 2 (Some 1%nat)])
    graph_test_flow graph_test_edge_references = false.
Proof. vm_compute; reflexivity. Qed.

Example graph_missing_case_edge_rejected :
  graph_test_first_row graph_test_count graph_test_flow (fun _ => Some [0%nat]) = false.
Proof. vm_compute; reflexivity. Qed.

Example graph_swapped_case_references_rejected :
  graph_test_first_row graph_test_count graph_test_flow (fun _ => Some [1%nat; 0%nat]) = false.
Proof. vm_compute; reflexivity. Qed.

Example graph_out_of_range_edge_reference_rejected :
  graph_test_first_row graph_test_count graph_test_flow (fun _ => Some [0%nat; 99%nat]) = false.
Proof. vm_compute; reflexivity. Qed.

Example graph_false_infeasibility_rejected :
  collecting_graph_row_ok invariant_test_program invariant_test_parameters
    (invariant_test_change_row invariant_test_evidence 0 [None; Some 2%nat])
    graph_test_count graph_test_flow graph_test_projection graph_test_edge_references 0 = false.
Proof. vm_compute; reflexivity. Qed.

Example graph_valid_row_also_establishes_invariant_row :
  check_annotation invariant_test_ops tt invariant_test_evidence 0 = true.
Proof.
  eapply collecting_graph_row_refines_annotation.
  exact graph_first_row_covers_hit_and_fractional_miss.
Qed.

Example graph_drained_terminal_must_project_to_exit :
  collecting_graph_row_ok invariant_test_program invariant_test_parameters invariant_test_evidence
    graph_test_count graph_test_flow graph_test_projection graph_test_edge_references 9 = true /\
  collecting_graph_row_ok invariant_test_program invariant_test_parameters invariant_test_evidence
    graph_test_count graph_test_flow (repeat 0%nat 10) graph_test_edge_references 9 = false.
Proof. split; vm_compute; reflexivity. Qed.

Print Assumptions graph_valid_row_also_establishes_invariant_row.
