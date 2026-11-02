(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import Count Flow CollectingFinite CollectingFiniteCertificate
  CollectingCertificate CollectingCertificateTests CollectingIndexed LocalMachineProgram.
Import ListNotations.
Local Open Scope Q_scope.

Definition collecting_indexed_fixture_check certificate :=
  collecting_check_indexed collecting_test_finite_program collecting_test_finite_parameters
    collecting_test_finite_registers certificate.
Definition collecting_indexed_fixture_work certificate :=
  collecting_check_indexed_with_work collecting_test_finite_program collecting_test_finite_parameters
    collecting_test_finite_registers certificate.
Definition collecting_indexed_with_refs refs edges :=
  CollectingFiniteCertificate 0 collecting_test_frozen_annotations refs edges
    collecting_test_count_graph collecting_test_count_witness collecting_test_flow_graph
    collecting_test_flow_witness collecting_test_projection.
Definition collecting_indexed_with_projection projection :=
  CollectingFiniteCertificate 0 collecting_test_frozen_annotations collecting_test_frozen_coverage
    collecting_test_frozen_edges collecting_test_count_graph collecting_test_count_witness
    collecting_test_flow_graph collecting_test_flow_witness projection.
Definition collecting_indexed_with_flow witness :=
  CollectingFiniteCertificate 0 collecting_test_frozen_annotations collecting_test_frozen_coverage
    collecting_test_frozen_edges collecting_test_count_graph collecting_test_count_witness
    collecting_test_flow_graph witness collecting_test_projection.

Example collecting_indexed_valid_certificate :
  collecting_indexed_fixture_check collecting_test_finite_certificate = CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_fractional_dual :
  collecting_indexed_fixture_check collecting_test_finite_fractional_certificate = CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_understated_charge :
  collecting_indexed_fixture_check collecting_test_finite_undercharged_certificate = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_visits_annotations_once :
  collecting_indexed_annotation_visits (snd (collecting_indexed_fixture_work collecting_test_finite_certificate)) = 10%nat.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_visits_each_alternative_once :
  collecting_indexed_coverage_visits (snd (collecting_indexed_fixture_work collecting_test_finite_certificate)) = 9%nat.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_counts_dense_obligations_explicitly :
  collecting_indexed_count_visits (snd (collecting_indexed_fixture_work collecting_test_finite_certificate)) = 180%nat.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_sparse_projection_pass :
  collecting_indexed_projection_visits (snd (collecting_indexed_fixture_work collecting_test_finite_certificate)) = 20%nat.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_sparse_flow_pass :
  collecting_indexed_flow_visits (snd (collecting_indexed_fixture_work collecting_test_finite_certificate)) = 9%nat.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_work_bound_is_realized :
  collecting_indexed_total_work (snd (collecting_indexed_fixture_work collecting_test_finite_certificate)) =
    collecting_indexed_visit_limit collecting_test_finite_certificate.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_missing_coverage_shape :
  collecting_indexed_fixture_check (collecting_indexed_with_refs [] collecting_test_frozen_edges) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_missing_edge_shape :
  collecting_indexed_fixture_check (collecting_indexed_with_refs collecting_test_frozen_coverage []) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_missing_projection_shape :
  collecting_indexed_fixture_check (collecting_indexed_with_projection []) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_omitted_alternative :
  collecting_indexed_fixture_check (collecting_indexed_with_refs
    ([Some 1%nat] :: tl collecting_test_frozen_coverage) collecting_test_frozen_edges) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_invalid_annotation_reference :
  collecting_indexed_fixture_check (collecting_indexed_with_refs
    ([Some 1%nat;Some 100%nat] :: tl collecting_test_frozen_coverage) collecting_test_frozen_edges) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_invalid_count_edge_reference :
  collecting_indexed_fixture_check (collecting_indexed_with_refs collecting_test_frozen_coverage
    ([0%nat;100%nat] :: tl collecting_test_frozen_edges)) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_reversed_edge_references :
  collecting_indexed_fixture_check (collecting_indexed_with_refs collecting_test_frozen_coverage
    ([1%nat;0%nat] :: tl collecting_test_frozen_edges)) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_false_terminal_projection :
  collecting_indexed_fixture_check (collecting_indexed_with_projection
    [0%nat;1%nat;2%nat;3%nat;4%nat;5%nat;6%nat;7%nat;8%nat;8%nat]) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_duplicate_lp_columns :
  collecting_indexed_fixture_check (collecting_indexed_with_flow
    (FlowWitness [0%nat;0%nat;2%nat;3%nat;4%nat;5%nat;6%nat;7%nat;8%nat]
      (flow_primal collecting_test_flow_witness) (flow_potential collecting_test_flow_witness)
      (flow_lower collecting_test_flow_witness) (flow_upper collecting_test_flow_witness) 6)) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_understated_final_bound :
  collecting_indexed_fixture_check (collecting_indexed_with_flow
    (FlowWitness (flow_columns collecting_test_flow_witness)
      (flow_primal collecting_test_flow_witness) (flow_potential collecting_test_flow_witness)
      (flow_lower collecting_test_flow_witness) (flow_upper collecting_test_flow_witness) 5)) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example collecting_indexed_negative_delay_unsupported :
  collecting_check_indexed collecting_test_finite_program (LocalMachineParameters 2 (-1))
    collecting_test_finite_registers collecting_test_finite_certificate = CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.

Definition collecting_indexed_equal_path_graph := FlowGraph 9 0 7
  [FlowEdge 0 1 1 3; FlowEdge 0 2 1 2;
   FlowEdge 1 3 1 1; FlowEdge 2 4 1 1;
   FlowEdge 3 5 1 1; FlowEdge 4 6 1 1;
   FlowEdge 5 7 1 1; FlowEdge 6 8 1 1; FlowEdge 8 7 1 1].
Definition collecting_indexed_fractional_primal_certificate :=
  CollectingFiniteCertificate 0 collecting_test_frozen_annotations collecting_test_frozen_coverage
    collecting_test_frozen_edges collecting_test_count_graph collecting_test_count_witness
    collecting_indexed_equal_path_graph
    (FlowWitness (seq 0 9) (repeat (1#2) 9) [6;3;4;2;3;1;2;0;1]
      (repeat 0 9) (repeat 0 9) 6) collecting_test_projection.
Example collecting_indexed_fractional_primal_accepts :
  collecting_indexed_fixture_check collecting_indexed_fractional_primal_certificate = CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.

Print Assumptions collecting_indexed_valid_certificate.
Print Assumptions collecting_indexed_work_bound_is_realized.
