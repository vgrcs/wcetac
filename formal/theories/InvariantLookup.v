(* SPDX-License-Identifier: BSD-3-Clause
   Pointwise representation refinement, without function-extensionality axioms. *)
From Stdlib Require Import List Bool.
From WcetProof Require Import Invariant.
Record invariant_lookup_equiv {A} (left right : invariant_evidence A) : Prop := {
 lookup_count : annotation_count left=annotation_count right;
 lookup_entry : entry_reference left=entry_reference right;
 lookup_annotation : forall i,bounded_annotation left i=bounded_annotation right i;
 lookup_coverage : forall i,coverage_at left i=coverage_at right i
}.
Lemma check_coverage_lookup {A} included (left right:invariant_evidence A) outputs refs :
 invariant_lookup_equiv left right ->
 check_coverage included left outputs refs=check_coverage included right outputs refs.
Proof.
 intro H; destruct H as [Hn He Ha Hr]. revert refs.
 induction outputs as [|[a|] tail IH]; intros [|[i|] refs]; simpl; try reflexivity; auto.
 rewrite Ha. destruct (bounded_annotation right i); [now rewrite IH|reflexivity].
Qed.
Lemma check_annotation_lookup {P A} (ops:invariant_interface P A) p left right i :
 invariant_lookup_equiv left right -> check_annotation ops p left i=check_annotation ops p right i.
Proof.
 intro H. unfold check_annotation. rewrite (lookup_annotation _ _ H i),(lookup_coverage _ _ H i).
 destruct (bounded_annotation right i), (coverage_at right i); try reflexivity.
 destruct (derived_successors ops p a); [rewrite (check_coverage_lookup _ _ _ _ _ H)|]; reflexivity.
Qed.
Theorem check_invariant_lookup {P A} (ops:invariant_interface P A) p left right :
 invariant_lookup_equiv left right -> check_invariant ops p left=check_invariant ops p right.
Proof.
 intro H. unfold check_invariant.
 rewrite (lookup_entry _ _ H),(lookup_annotation _ _ H),(lookup_count _ _ H).
 destruct (bounded_annotation right (entry_reference right)); [|reflexivity].
 f_equal. induction (seq 0 (annotation_count right)) as [|i tail IH]; simpl; [reflexivity|].
 rewrite (check_annotation_lookup _ _ _ _ _ H),IH; reflexivity.
Qed.
