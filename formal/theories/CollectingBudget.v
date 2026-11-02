(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Fail-closed limits for the independently supplied byte documents and the
   explicit structural checking obligations. This is not a wall-clock bound:
   semantic domain operations, allocation and arithmetic bit costs are
   separate. No exhausted budget authorizes acceptance. *)
From Stdlib Require Import List String Bool Arith Lia.
From WcetProof Require Import Count Flow CollectingFiniteCertificate.
Import ListNotations.
Local Open Scope nat_scope.

Record collecting_limits := CollectingLimits {
  collecting_document_limit : nat;
  collecting_obligation_limit : nat
}.
Definition collecting_default_limits := CollectingLimits 1048576 4000000.

Fixpoint collecting_string_within (fuel : nat) (input : string) : bool :=
  match input with
  | EmptyString => true
  | String _ rest => match fuel with
    | O => false | S fuel' => collecting_string_within fuel' rest end
  end.

Theorem collecting_string_within_spec fuel input :
  collecting_string_within fuel input = true <-> String.length input <= fuel.
Proof.
  revert input; induction fuel as [|fuel IH]; intros [|c rest]; simpl;
    try lia; try (split; discriminate || lia).
  rewrite IH; lia.
Qed.

Definition collecting_documents_within limits program model certificate :=
  collecting_string_within (collecting_document_limit limits) program &&
  collecting_string_within (collecting_document_limit limits) model &&
  collecting_string_within (collecting_document_limit limits) certificate.

Theorem collecting_documents_within_spec limits program model certificate :
  collecting_documents_within limits program model certificate = true ->
  String.length program <= collecting_document_limit limits /\
  String.length model <= collecting_document_limit limits /\
  String.length certificate <= collecting_document_limit limits.
Proof.
  unfold collecting_documents_within; rewrite !andb_true_iff,!collecting_string_within_spec; tauto.
Qed.

Definition collecting_rows_size {A} (rows : list (list A)) :=
  fold_right (fun row total => List.length row + total) 0 rows.

(* The numerical dimensions are included even when the corresponding table
   is malformed, so an enormous declared array size is bounded before any
   primitive array is allocated. Dense row/edge counter checks are explicit. *)
Definition collecting_structural_work certificate :=
  let cg := collecting_finite_count_graph certificate in
  let cw := collecting_finite_count_witness certificate in
  let fg := collecting_finite_flow_graph certificate in
  let fw := collecting_finite_flow_witness certificate in
  List.length (collecting_finite_annotations certificate) +
  List.length (collecting_finite_coverage certificate) +
  List.length (collecting_finite_edges certificate) +
  collecting_rows_size (collecting_finite_coverage certificate) +
  collecting_rows_size (collecting_finite_edges certificate) +
  count_nodes cg + count_dimensions cg +
  count_nodes cg * count_dimensions cg +
  List.length (count_edges cg) * count_dimensions cg +
  List.length (count_edges cg) + List.length (count_entries cg) +
  collecting_rows_size (count_rows cw) + List.length (count_upper cw) +
  flow_vertices fg + flow_size fg +
  List.length (flow_columns fw) + List.length (flow_primal fw) +
  List.length (flow_potential fw) + List.length (flow_lower fw) + List.length (flow_upper fw) +
  List.length (collecting_finite_projection certificate).

Definition collecting_work_within limits certificate :=
  Nat.leb (collecting_structural_work certificate) (collecting_obligation_limit limits).

Theorem collecting_work_within_spec limits certificate :
  collecting_work_within limits certificate = true ->
  collecting_structural_work certificate <= collecting_obligation_limit limits.
Proof. apply Nat.leb_le. Qed.

Theorem collecting_work_bounds_dimensions limits certificate :
  collecting_work_within limits certificate = true ->
  count_nodes (collecting_finite_count_graph certificate) <= collecting_obligation_limit limits /\
  count_dimensions (collecting_finite_count_graph certificate) <= collecting_obligation_limit limits /\
  flow_vertices (collecting_finite_flow_graph certificate) <= collecting_obligation_limit limits.
Proof.
  intro H; apply collecting_work_within_spec in H.
  unfold collecting_structural_work in H; lia.
Qed.

Theorem collecting_work_bounds_dense_obligations limits certificate :
  collecting_work_within limits certificate = true ->
  count_nodes (collecting_finite_count_graph certificate) *
    count_dimensions (collecting_finite_count_graph certificate) +
  List.length (count_edges (collecting_finite_count_graph certificate)) *
    count_dimensions (collecting_finite_count_graph certificate) <= collecting_obligation_limit limits.
Proof.
  intro H; apply collecting_work_within_spec in H.
  unfold collecting_structural_work in H; lia.
Qed.

Print Assumptions collecting_work_bounds_dimensions.
