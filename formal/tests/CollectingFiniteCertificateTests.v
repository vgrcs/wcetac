(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Shape and lookup witnesses for the callback-free finite boundary. The
   complete accepted fixtures are tested separately with the extracted kernel. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import Invariant Count Flow CollectingInvariant CollectingCertificate
  CollectingFiniteCertificate.
Import ListNotations.

Definition finite_boundary_test_certificate annotations coverage edges :=
  CollectingFiniteCertificate 0 annotations coverage edges
    (CountGraph 1 0 [0%nat] []) (CountWitness [[]] [])
    (FlowGraph 1 0 0 []) (FlowWitness [] [] [0%Q] [] [] 0) [0%nat].

Example finite_boundary_missing_coverage_row program parameters registers annotation :
  collecting_check_finite program parameters registers
    (finite_boundary_test_certificate [annotation] [] [[]]) = CollectingInvalidEvidence.
Proof. reflexivity. Qed.
Example finite_boundary_missing_edge_row program parameters registers annotation :
  collecting_check_finite program parameters registers
    (finite_boundary_test_certificate [annotation] [[]] []) = CollectingInvalidEvidence.
Proof. reflexivity. Qed.
Example finite_boundary_extra_coverage_row program parameters registers annotation :
  collecting_check_finite program parameters registers
    (finite_boundary_test_certificate [annotation] [[];[]] [[]]) = CollectingInvalidEvidence.
Proof. reflexivity. Qed.
Example finite_boundary_extra_edge_row program parameters registers annotation :
  collecting_check_finite program parameters registers
    (finite_boundary_test_certificate [annotation] [[]] [[];[]]) = CollectingInvalidEvidence.
Proof. reflexivity. Qed.
Example finite_boundary_matching_shape_passes annotation :
  collecting_finite_certificate_shape (finite_boundary_test_certificate [annotation] [[]] [[]]) = true.
Proof. reflexivity. Qed.
Example finite_boundary_annotation_count_is_derived first second :
  annotation_count (collecting_certificate_invariants
    (collecting_finite_certificate_meaning
      (finite_boundary_test_certificate [first;second] [[];[]] [[];[]]))) = 2%nat.
Proof. reflexivity. Qed.
Example finite_boundary_annotation_lookup_is_data annotation :
  bounded_annotation (collecting_certificate_invariants
    (collecting_finite_certificate_meaning
      (finite_boundary_test_certificate [annotation] [[]] [[]]))) 0 = Some annotation.
Proof. reflexivity. Qed.
Example finite_boundary_out_of_range_lookup_is_none annotation :
  bounded_annotation (collecting_certificate_invariants
    (collecting_finite_certificate_meaning
      (finite_boundary_test_certificate [annotation] [[]] [[]]))) 1 = None.
Proof. reflexivity. Qed.
Example finite_boundary_coverage_lookup_is_data annotation :
  coverage_at (collecting_certificate_invariants
    (collecting_finite_certificate_meaning
      (finite_boundary_test_certificate [annotation] [[Some 3%nat;Some 4%nat]] [[6%nat;7%nat]]))) 0 =
      Some [Some 3%nat;Some 4%nat].
Proof. reflexivity. Qed.
Example finite_boundary_edge_lookup_is_data annotation :
  collecting_certificate_edge_references
    (collecting_finite_certificate_meaning
      (finite_boundary_test_certificate [annotation] [[Some 3%nat;Some 4%nat]] [[6%nat;7%nat]])) 0 =
      Some [6%nat;7%nat].
Proof. reflexivity. Qed.
