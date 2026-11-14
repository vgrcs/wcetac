(* SPDX-License-Identifier: BSD-3-Clause
   Measured diagnostic checking. Counts attempted annotation obligations, not
   domain operations, successor alternatives, decoding or arithmetic bit work. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import Invariant InvariantArray InvariantResult.
Import ListNotations.
Fixpoint check_rows_result_work {P A} (ops:invariant_interface P A) p evidence indices
 : invariant_result * nat :=
 match indices with
 | [] => (InvariantValid,0)
 | i::rest => match check_annotation_result ops p evidence i with
   | InvariantValid => let result:=check_rows_result_work ops p evidence rest in
       (fst result,S (snd result))
   | other => (other,1) end end.
Definition check_invariant_result_work {P A} (ops:invariant_interface P A) p evidence :=
 match bounded_annotation evidence (entry_reference evidence) with
 | None => (InvariantInvalid,0)
 | Some entry => if annotation_included ops (initial_annotation ops p) entry then
   check_rows_result_work ops p evidence (seq 0 (annotation_count evidence))
   else (InvariantInvalid,0) end.
Lemma check_rows_result_work_refines {P A} (ops:invariant_interface P A) p evidence indices :
 fst (check_rows_result_work ops p evidence indices)=check_rows_result ops p evidence indices.
Proof.
 induction indices as [|i rest IH]; [reflexivity|]. cbn.
 destruct (check_annotation_result ops p evidence i); cbn; auto.
Qed.
Theorem check_invariant_result_work_refines {P A} (ops:invariant_interface P A) p evidence :
 fst (check_invariant_result_work ops p evidence)=check_invariant_result ops p evidence.
Proof.
 unfold check_invariant_result_work,check_invariant_result.
 destruct (bounded_annotation evidence (entry_reference evidence)); [|reflexivity].
 destruct (annotation_included ops (initial_annotation ops p) a); [|reflexivity].
 apply check_rows_result_work_refines.
Qed.
Lemma check_rows_result_work_limit {P A} (ops:invariant_interface P A) p evidence indices :
 snd (check_rows_result_work ops p evidence indices)<=length indices.
Proof.
 induction indices as [|i rest IH]; [reflexivity|]. cbn.
 destruct (check_annotation_result ops p evidence i); cbn; lia.
Qed.
Lemma check_rows_result_work_valid {P A} (ops:invariant_interface P A) p evidence indices :
 fst (check_rows_result_work ops p evidence indices)=InvariantValid ->
 snd (check_rows_result_work ops p evidence indices)=length indices.
Proof.
 induction indices as [|i rest IH]; [reflexivity|]. cbn.
 destruct (check_annotation_result ops p evidence i); cbn; try discriminate.
 intro H; rewrite (IH H); reflexivity.
Qed.
Theorem check_invariant_result_work_limit {P A} (ops:invariant_interface P A) p evidence :
 snd (check_invariant_result_work ops p evidence)<=annotation_count evidence.
Proof.
 unfold check_invariant_result_work.
 destruct (bounded_annotation evidence (entry_reference evidence)); cbn; [|lia].
 destruct (annotation_included ops (initial_annotation ops p) a); cbn; [|lia].
 pose proof (check_rows_result_work_limit ops p evidence (seq 0 (annotation_count evidence))) as H.
 rewrite length_seq in H; exact H.
Qed.
Theorem check_invariant_result_work_valid {P A} (ops:invariant_interface P A) p evidence :
 fst (check_invariant_result_work ops p evidence)=InvariantValid ->
 snd (check_invariant_result_work ops p evidence)=annotation_count evidence.
Proof.
 unfold check_invariant_result_work.
 destruct (bounded_annotation evidence (entry_reference evidence)); [|discriminate].
 destruct (annotation_included ops (initial_annotation ops p) a); [|discriminate].
 intro H; apply check_rows_result_work_valid in H; rewrite length_seq in H; exact H.
Qed.
Definition check_invariant_array_result_work {P A} (ops:invariant_interface P A) p arrays :=
 if invariant_array_shape_ok arrays then check_invariant_result_work ops p (invariant_array_evidence arrays)
 else (InvariantInvalid,0).
Theorem check_invariant_array_result_work_refines {P A} (ops:invariant_interface P A) p arrays :
 fst (check_invariant_array_result_work ops p arrays)=check_invariant_array_result ops p arrays.
Proof.
 unfold check_invariant_array_result_work,check_invariant_array_result.
 destruct (invariant_array_shape_ok arrays); [apply check_invariant_result_work_refines|reflexivity].
Qed.
