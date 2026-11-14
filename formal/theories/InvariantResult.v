(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic local checking. Unsupported transfer is not an empty successor
   set and is not reported as a disproved coverage obligation. *)
From Stdlib Require Import List Bool.
From WcetProof Require Import Invariant.
Import ListNotations.
Inductive invariant_result := InvariantValid | InvariantInvalid | InvariantUnsupported.
Definition invariant_result_bool r := match r with InvariantValid=>true | _=>false end.
Definition check_annotation_result {P A} (ops:invariant_interface P A) p evidence i :=
 match bounded_annotation evidence i,coverage_at evidence i with
 | Some a,Some refs=>
 if annotation_admitted ops a then
 match derived_successors ops p a with
 | None=>InvariantUnsupported
 | Some outputs=>if check_coverage (annotation_included ops) evidence outputs refs
 then InvariantValid else InvariantInvalid end
 else InvariantInvalid
 | _,_=>InvariantInvalid end.
Fixpoint check_rows_result {P A} (ops:invariant_interface P A) p evidence indices :=
 match indices with []=>InvariantValid | i::rest=>
 match check_annotation_result ops p evidence i with
 | InvariantValid=>check_rows_result ops p evidence rest
 | other=>other end end.
Definition check_invariant_result {P A} (ops:invariant_interface P A) p evidence :=
 match bounded_annotation evidence (entry_reference evidence) with
 | None=>InvariantInvalid
 | Some entry=>if annotation_included ops (initial_annotation ops p) entry then
 check_rows_result ops p evidence (seq 0 (annotation_count evidence)) else InvariantInvalid end.
Lemma check_annotation_result_refines {P A} (ops:invariant_interface P A) p evidence i :
 invariant_result_bool (check_annotation_result ops p evidence i)=check_annotation ops p evidence i.
Proof.
 unfold check_annotation_result,check_annotation.
 destruct (bounded_annotation evidence i), (coverage_at evidence i); try reflexivity.
 destruct (annotation_admitted ops a); [|reflexivity].
 destruct (derived_successors ops p a); [|reflexivity].
 destruct (check_coverage (annotation_included ops) evidence l0 l); reflexivity.
Qed.
Lemma check_rows_result_refines {P A} (ops:invariant_interface P A) p evidence indices :
 invariant_result_bool (check_rows_result ops p evidence indices)=forallb (check_annotation ops p evidence) indices.
Proof.
 induction indices as [|i rest IH]; [reflexivity|]. simpl.
 rewrite <-(check_annotation_result_refines ops p evidence i).
 destruct (check_annotation_result ops p evidence i); simpl; auto.
Qed.
Theorem check_invariant_result_refines {P A} (ops:invariant_interface P A) p evidence :
 invariant_result_bool (check_invariant_result ops p evidence)=check_invariant ops p evidence.
Proof.
 unfold check_invariant_result,check_invariant.
 destruct (bounded_annotation evidence (entry_reference evidence)); [|reflexivity].
 destruct (annotation_included ops (initial_annotation ops p) a); [|reflexivity].
 apply check_rows_result_refines.
Qed.
Theorem check_annotation_unsupported {P A} (ops:invariant_interface P A) p evidence i :
 check_annotation_result ops p evidence i=InvariantUnsupported ->
 exists a refs,bounded_annotation evidence i=Some a /\ coverage_at evidence i=Some refs /\
 annotation_admitted ops a=true /\ derived_successors ops p a=None.
Proof.
 unfold check_annotation_result.
 destruct (bounded_annotation evidence i) as [a|] eqn:Ha;
 destruct (coverage_at evidence i) as [refs|] eqn:Hr; try discriminate.
 destruct (annotation_admitted ops a) eqn:Hvalid; [|discriminate].
 destruct (derived_successors ops p a) as [outputs|] eqn:Ho.
 - destruct (check_coverage (annotation_included ops) evidence outputs refs); discriminate.
 - intro; exists a,refs; auto.
Qed.
From WcetProof Require Import InvariantArray.
Definition check_invariant_array_result {P A} (ops:invariant_interface P A) p arrays :=
 if invariant_array_shape_ok arrays then check_invariant_result ops p (invariant_array_evidence arrays)
 else InvariantInvalid.
Theorem check_invariant_array_result_refines {P A} (ops:invariant_interface P A) p arrays :
 invariant_result_bool (check_invariant_array_result ops p arrays)=check_invariant_array ops p arrays.
Proof.
 rewrite check_invariant_array_refines. unfold check_invariant_array_result.
 destruct (invariant_array_shape_ok arrays); simpl; [apply check_invariant_result_refines|reflexivity].
Qed.
