(* SPDX-License-Identifier: BSD-3-Clause
   Reuse the verified immutable-array checker for assembly coverage references. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import Invariant InvariantArray CountArray AssemblyOrderSemantics
 AssemblyValues AssemblyOrderValues AssemblyOrderInvariant.
Import ListNotations.
Open Scope nat_scope.
Definition order_indexed_ops (program : order_program) exit initial : invariant_interface unit order_value :=
 {| initial_annotation := fun _ => initial;
    annotation_admitted := fun _ => true;
    annotation_included := order_included;
    derived_successors := fun _ a => match program (value_pc (order_value_core a)) with
      | None => if Z.eqb (value_pc (order_value_core a)) exit then Some [] else None
      | Some _ => option_map (map (@Some order_value)) (order_successors program a)
      end |}.
Definition order_indexed_check program exit initial rows entry references :=
 check_invariant_indexed (order_indexed_ops program exit initial) tt entry rows references.
Definition order_indexed_work program exit initial rows entry references :=
 check_invariant_indexed_with_work (order_indexed_ops program exit initial) tt entry rows references.
Lemma indexed_covered rows refs entry arrays output i upper :
 invariant_array_of_lists entry rows refs=Some arrays ->
 bounded_annotation (invariant_array_evidence arrays) i=Some upper ->
 order_included output upper=true -> order_covered rows output=true.
Proof.
 intros Ha Hi Hinc. rewrite (@invariant_array_of_lists_annotation order_value entry rows refs arrays i Ha) in Hi.
 unfold order_covered; apply existsb_exists; exists upper; split; auto.
 eapply nth_error_In; eauto.
Qed.
Theorem order_indexed_refines program exit initial rows entry refs :
 order_indexed_check program exit initial rows entry refs=true ->
 order_check program exit initial rows=true.
Proof.
 unfold order_indexed_check,check_invariant_indexed,check_invariant_indexed_with_work.
 destruct (invariant_array_of_lists entry rows refs) as [arrays|] eqn:Ha; [|discriminate].
 intro H. change (check_invariant_array (order_indexed_ops program exit initial) tt arrays=true) in H.
 apply checked_invariant_array_generic in H.
 pose proof H as Hentry. unfold check_invariant in Hentry.
 destruct (bounded_annotation (invariant_array_evidence arrays)
   (entry_reference (invariant_array_evidence arrays))) as [upper|] eqn:He; [|discriminate].
 apply andb_true_iff in Hentry as [Hinc _].
 unfold order_check; apply andb_true_iff; split.
 - eapply indexed_covered; eauto.
 - apply forallb_forall; intros a Hin.
   apply In_nth_error in Hin as [i Hi].
   assert (Hget : bounded_annotation (invariant_array_evidence arrays) i=Some a).
   { rewrite (@invariant_array_of_lists_annotation order_value entry rows refs arrays i Ha); exact Hi. }
   pose proof (@check_invariant_row unit order_value (order_indexed_ops program exit initial) tt
     (invariant_array_evidence arrays) i H (@bounded_annotation_some order_value (invariant_array_evidence arrays) i a Hget)) as Hr.
   unfold check_annotation in Hr; rewrite Hget in Hr.
   destruct (coverage_at (invariant_array_evidence arrays) i) as [rr|] eqn:Er; [|discriminate].
   cbn [order_indexed_ops annotation_admitted derived_successors annotation_included] in Hr.
   unfold order_check_row.
   destruct (program (value_pc (order_value_core a))) as [ins|] eqn:Ep.
   + destruct (order_successors program a) as [outputs|] eqn:Eo; [|discriminate].
     cbn in Hr. apply forallb_forall; intros b Hb.
     destruct (@check_coverage_selected order_value order_included (invariant_array_evidence arrays)
       (map (@Some order_value) outputs) rr b Hr (in_map (@Some order_value) outputs b Hb))
       as [j [u [Hu Hiu]]].
     eapply indexed_covered; eauto.
   + destruct (Z.eqb (value_pc (order_value_core a)) exit); [reflexivity|discriminate].
Qed.
Theorem order_indexed_work_bound program exit initial rows entry refs :
 invariant_annotation_visits (order_indexed_work program exit initial rows entry refs) +
 invariant_coverage_visits (order_indexed_work program exit initial rows entry refs) <=
 List.length rows + invariant_list_coverage_slots refs.
Proof. apply check_invariant_indexed_work_bound. Qed.
Theorem order_indexed_work_exact program exit initial rows entry refs :
 order_indexed_check program exit initial rows entry refs=true ->
 invariant_annotation_visits (order_indexed_work program exit initial rows entry refs)=List.length rows /\
 invariant_coverage_visits (order_indexed_work program exit initial rows entry refs)=invariant_list_coverage_slots refs.
Proof. apply check_invariant_indexed_work_exact. Qed.
