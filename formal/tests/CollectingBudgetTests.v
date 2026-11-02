(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Limits precede allocation and semantic work. Numeric metadata is counted
   even if it describes malformed or absent tables. *)
From Stdlib Require Import List String Bool Arith ZArith QArith Lia.
From WcetProof Require Import Count Flow CollectingFiniteCertificate CollectingCertificateTests
  CollectingBudget CollectingEmpty.
Import ListNotations.
Local Open Scope string_scope.

Example cb_empty_document_needs_no_fuel : collecting_string_within 0 "" = true.
Proof. reflexivity. Qed.
Example cb_nonempty_document_needs_fuel : collecting_string_within 0 "x" = false.
Proof. reflexivity. Qed.
Example cb_document_exact_boundary : collecting_string_within 3 "abc" = true.
Proof. reflexivity. Qed.
Example cb_document_over_boundary : collecting_string_within 2 "abc" = false.
Proof. reflexivity. Qed.
Example cb_each_document_checked : collecting_documents_within (CollectingLimits 2 100) "a" "bc" "def" = false.
Proof. reflexivity. Qed.
Example cb_three_documents_at_boundary : collecting_documents_within (CollectingLimits 2 100) "ab" "cd" "ef" = true.
Proof. reflexivity. Qed.
Example cb_empty_certificate_has_zero_obligations : collecting_structural_work collecting_empty_certificate = 0%nat.
Proof. reflexivity. Qed.
Example cb_empty_certificate_zero_budget : collecting_work_within (CollectingLimits 0 0) collecting_empty_certificate = true.
Proof. reflexivity. Qed.
Example cb_nonempty_certificate_zero_budget :
  collecting_work_within (CollectingLimits 100000 0) collecting_test_finite_certificate = false.
Proof. vm_compute; reflexivity. Qed.
Example cb_exact_work_budget_accepts :
  collecting_work_within (CollectingLimits 100000 (collecting_structural_work collecting_test_finite_certificate))
    collecting_test_finite_certificate = true.
Proof. apply Nat.leb_refl. Qed.
Example cb_one_less_work_budget_fails :
  collecting_work_within (CollectingLimits 100000 (Nat.pred (collecting_structural_work collecting_test_finite_certificate)))
    collecting_test_finite_certificate = false.
Proof. vm_compute; reflexivity. Qed.

Definition cb_metadata_certificate nodes dimensions vertices :=
  CollectingFiniteCertificate 0 [] [] [] (CountGraph nodes dimensions [] []) (CountWitness [] [])
    (FlowGraph vertices 0 0 []) (FlowWitness [] [] [] [] [] 0) [].
Example cb_large_declared_nodes_count_before_allocation :
  collecting_work_within (CollectingLimits 10000 99) (cb_metadata_certificate 100 0 0) = false.
Proof. vm_compute; reflexivity. Qed.
Example cb_dense_metadata_product_counts :
  collecting_work_within (CollectingLimits 10000 999) (cb_metadata_certificate 40 40 0) = false.
Proof. vm_compute; reflexivity. Qed.
Example cb_missing_tables_do_not_hide_vertex_dimension :
  collecting_work_within (CollectingLimits 10000 99) (cb_metadata_certificate 0 0 100) = false.
Proof. vm_compute; reflexivity. Qed.

(* This covers arbitrary precision dimensions, including numbers far beyond
   machine-index limits, without attempting to allocate or enumerate them. *)
Example cb_arbitrarily_large_dimensions_fail limits certificate :
  (collecting_obligation_limit limits < count_dimensions (collecting_finite_count_graph certificate))%nat ->
  collecting_work_within limits certificate = false.
Proof.
  intro Hlarge; destruct (collecting_work_within limits certificate) eqn:Hwork; [|reflexivity].
  destruct (collecting_work_bounds_dimensions _ _ Hwork) as [_ [Hdimension _]]. lia.
Qed.
Example cb_arbitrarily_large_vertices_fail limits certificate :
  (collecting_obligation_limit limits < flow_vertices (collecting_finite_flow_graph certificate))%nat ->
  collecting_work_within limits certificate = false.
Proof.
  intro Hlarge; destruct (collecting_work_within limits certificate) eqn:Hwork; [|reflexivity].
  destruct (collecting_work_bounds_dimensions _ _ Hwork) as [_ [_ Hvertices]]. lia.
Qed.

Print Assumptions cb_arbitrarily_large_dimensions_fail.
