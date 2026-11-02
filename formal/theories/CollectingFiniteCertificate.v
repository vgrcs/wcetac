(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Finite, callback-free input boundary for the typed collecting checker.
   Annotation, coverage and edge-reference lookups are derived from supplied
   lists. All semantic operations remain kernel computations. These list
   lookups have explicit linear access cost; this is not an array refinement
   or a byte decoding theorem. *)
From Stdlib Require Import List Bool Arith QArith.
From WcetProof Require Import Invariant Count Flow CollectingInvariant
  LocalMachineProgram CollectingCertificate.
Import ListNotations.
Local Open Scope Q_scope.

Record collecting_finite_certificate := CollectingFiniteCertificate {
  collecting_finite_entry : nat;
  collecting_finite_annotations : list collecting_annotation;
  collecting_finite_coverage : list (list (option nat));
  collecting_finite_edges : list (list nat);
  collecting_finite_count_graph : count_graph;
  collecting_finite_count_witness : count_witness;
  collecting_finite_flow_graph : flow_graph;
  collecting_finite_flow_witness : flow_witness;
  collecting_finite_projection : list nat
}.

Definition collecting_finite_certificate_meaning certificate : collecting_certificate :=
  CollectingCertificate
    {| annotation_count := length (collecting_finite_annotations certificate);
       entry_reference := collecting_finite_entry certificate;
       annotation_at := nth_error (collecting_finite_annotations certificate);
       coverage_at := nth_error (collecting_finite_coverage certificate) |}
    (collecting_finite_count_graph certificate) (collecting_finite_count_witness certificate)
    (collecting_finite_flow_graph certificate) (collecting_finite_flow_witness certificate)
    (collecting_finite_projection certificate) (nth_error (collecting_finite_edges certificate)).

Definition collecting_finite_certificate_shape certificate :=
  Nat.eqb (length (collecting_finite_coverage certificate)) (length (collecting_finite_annotations certificate)) &&
  Nat.eqb (length (collecting_finite_edges certificate)) (length (collecting_finite_annotations certificate)).

Definition collecting_check_finite program parameters registers certificate :=
  if collecting_finite_certificate_shape certificate then
    collecting_check program parameters registers (collecting_finite_certificate_meaning certificate)
  else CollectingInvalidEvidence.

Lemma collecting_finite_certificate_shape_checked certificate :
  collecting_finite_certificate_shape certificate = true ->
  length (collecting_finite_coverage certificate) = length (collecting_finite_annotations certificate) /\
  length (collecting_finite_edges certificate) = length (collecting_finite_annotations certificate).
Proof. unfold collecting_finite_certificate_shape; rewrite andb_true_iff,!Nat.eqb_eq; auto. Qed.

Theorem collecting_finite_accepted_refines program parameters registers certificate bound :
  collecting_check_finite program parameters registers certificate = CollectingAccepted bound ->
  collecting_check program parameters registers (collecting_finite_certificate_meaning certificate) =
    CollectingAccepted bound.
Proof.
  unfold collecting_check_finite; destruct (collecting_finite_certificate_shape certificate); auto; discriminate.
Qed.

Theorem collecting_finite_accepted_sound program parameters registers certificate bound :
  collecting_check_finite program parameters registers certificate = CollectingAccepted bound ->
  (forall before labels after, collecting_initial_states program parameters registers before ->
    local_machine_path program parameters before labels after ->
    local_machine_maximal program parameters after ->
    local_machine_terminal program after = true /\ snd after <= bound) /\
  (forall states labels, collecting_initial_states program parameters registers (states 0%nat) ->
    ~ (forall index, local_machine_step program parameters (states index) (labels index) (states (S index)))) /\
  (forall before, collecting_initial_states program parameters registers before ->
    exists labels after, local_machine_path program parameters before labels after /\
      local_machine_terminal program after = true /\ snd after <= bound).
Proof.
  intro Hcheck; eapply collecting_accepted_sound.
  exact (collecting_finite_accepted_refines _ _ _ _ _ Hcheck).
Qed.

Print Assumptions collecting_finite_accepted_sound.
