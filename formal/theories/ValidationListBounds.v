(* SPDX-License-Identifier: BSD-3-Clause
   Relate prepared invariant/table budgets to explicit certificate lists. *)
From WcetProof Require Import ModelPreparationWork.
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import Invariant InvariantArray ValidationPreparedBounds
 TimingRowsWork CountArray FiniteTable TableConstructionWork.
Local Open Scope nat_scope.
Theorem translated_invariant_budget A B (translate:A->B) entry rows refs arrays :
 fst(translated_invariant_array_work translate entry rows refs)=Some arrays ->
 validation_invariant_budget(invariant_array_evidence arrays)=
 3+5*length rows+3*invariant_list_coverage_slots refs.
Proof.
 rewrite translated_invariant_array_work_reference;intro H.
 pose proof(@invariant_array_of_lists_lengths B entry (map translate rows) refs arrays H) as [Hl _].
 pose proof(@invariant_array_of_lists_slots B entry (map translate rows) refs arrays H) as Hs.
 unfold validation_invariant_budget.
 change (3+5*count_array_length(invariant_array_annotations arrays)+3*invariant_array_coverage_slots arrays=3+5*length rows+3*invariant_list_coverage_slots refs).
 rewrite Hl,Hs,length_map;reflexivity.
Qed.
Definition dimension_list_size (rows:list(list nat)) :=
 fold_right(fun row total=>length row+total) 0 rows.
Lemma fold_map_nat (f:nat->nat) (g:nat->nat->nat) z xs :
 fold_right g z (map f xs)=fold_right(fun x acc=>g(f x)acc)z xs.
Proof. induction xs;cbn;congruence. Qed.
Lemma nth_dimensions_sum_bound rows n :
 fold_right(fun i total=> match nth_error rows i with Some row=>length row |None=>0 end +total) 0 (seq 0 n)
 <= dimension_list_size rows.
Proof.
 revert rows;induction n as [|n IH];intro rows;[cbn;lia|].
 cbn [seq fold_right].
 rewrite <- seq_shift,fold_map_nat.
 destruct rows as [|row rows].
 - cbn [nth_error dimension_list_size].
   assert (Hz: forall xs:list nat, fold_right (fun (_:nat) total=>0+total) 0 xs=0).
   { intro xs;induction xs as [|x xs Hxs];[reflexivity|exact Hxs]. }
   rewrite Hz;reflexivity.
 - cbn [nth_error]. unfold dimension_list_size;cbn [fold_right].
   apply Nat.add_le_mono_l. apply IH.
Qed.
Theorem finite_dimensions_sum_bound rows table n :
 fst(finite_table_build_work rows)=Some table ->
 fold_right(fun i total=>timing_dimensions_size(finite_table_lookup table)i+total) 0(seq 0 n)
 <=dimension_list_size rows.
Proof.
 rewrite finite_table_build_work_reference;intro H.
 assert (Heq: forall i,timing_dimensions_size(finite_table_lookup table)i=
  match nth_error rows i with Some row=>length row|None=>0 end).
 { intro i;unfold timing_dimensions_size;rewrite(finite_table_lookup_spec _ _ _ H);reflexivity. }
 transitivity (fold_right(fun i total=>match nth_error rows i with Some row=>length row|None=>0 end+total) 0(seq 0 n)).
 - apply Nat.le_refl || idtac.
   replace (fold_right (fun i total=>timing_dimensions_size(finite_table_lookup table)i+total) 0(seq 0 n))
    with (fold_right(fun i total=>match nth_error rows i with Some row=>length row|None=>0 end+total) 0(seq 0 n));[reflexivity|].
   induction(seq 0 n);cbn;[reflexivity|rewrite Heq,IHl;reflexivity].
 - apply nth_dimensions_sum_bound.
Qed.
From WcetProof Require Import ValidationFiniteBounds ValidationComponentBounds
 CfgValidationWork CfgLocalClosure CfgFiniteCertificate InvariantPreparationWork Flow ValidationWork.
Definition cfg_certificate_validation_budget input c :=
 cfg_finite_overhead c+(2*length(cfg_input_code input)+1)+2*cfg_problem_budget input+3+
 (3+5*length(cfg_certificate_annotations c)+3*invariant_list_coverage_slots(cfg_certificate_coverage c))+
 cfg_validation_count_budget input c+
 (5*flow_size(cfg_certificate_flow c)+11*length(cfg_certificate_annotations c)+6+
 8*dimension_list_size(cfg_certificate_dimensions c))+
 flow_size(cfg_certificate_flow c)+validation_lp_budget(cfg_certificate_flow c)(cfg_certificate_lp c).
Theorem cfg_validation_explicit_evidence_bound input c :
 validation_units(snd(cfg_validation_finite input c))<=cfg_certificate_validation_budget input c.
Proof.
 unfold cfg_certificate_validation_budget.
 set (B:=(2*length(cfg_input_code input)+1)+2*cfg_problem_budget input+3+
 (3+5*length(cfg_certificate_annotations c)+3*invariant_list_coverage_slots(cfg_certificate_coverage c))+
 cfg_validation_count_budget input c+
 (5*flow_size(cfg_certificate_flow c)+11*length(cfg_certificate_annotations c)+6+
 8*dimension_list_size(cfg_certificate_dimensions c))+
 flow_size(cfg_certificate_flow c)+validation_lp_budget(cfg_certificate_flow c)(cfg_certificate_lp c)).
 assert (Hbound:validation_units(snd(cfg_validation_finite input c))<=cfg_finite_overhead c+B).
 { apply cfg_validation_finite_units_bound;intros a d Ha Hd.
   pose proof(translated_invariant_budget _ _ (fun a=>(cfg_finite_value_meaning(fst a),snd a))
    (cfg_certificate_entry c)(cfg_certificate_annotations c)(cfg_certificate_coverage c)a Ha) as Hi.
   unfold cfg_finite_arrays_work in Ha;rewrite translated_invariant_array_work_reference in Ha.
   pose proof(@invariant_array_of_lists_lengths _ _ _ _ _ Ha) as [Hl _].
   rewrite length_map in Hl.
   pose proof(finite_dimensions_sum_bound _ _ (length(cfg_certificate_annotations c)) Hd) as Hdim.
   unfold cfg_prepared_budget;cbv [cfg_annotation] in *;rewrite Hi.
   unfold validation_timing_budget.
   change (annotation_count(invariant_array_evidence a)) with (count_array_length(invariant_array_annotations a)).
   rewrite Hl;unfold B;lia. }
 unfold B in Hbound;lia.
Qed.
Print Assumptions translated_invariant_budget.
Print Assumptions finite_dimensions_sum_bound.
Print Assumptions cfg_validation_explicit_evidence_bound.

Theorem cfg_prepared_explicit_bound input c a d :
 fst(cfg_finite_arrays_work c)=Some a ->
 fst(finite_table_build_work(cfg_certificate_dimensions c))=Some d ->
 cfg_prepared_budget input c (invariant_array_evidence a)(finite_table_lookup d)<=
 cfg_certificate_validation_budget input c.
Proof. intros Ha Hd.
   pose proof(translated_invariant_budget _ _ (fun a=>(cfg_finite_value_meaning(fst a),snd a))
    (cfg_certificate_entry c)(cfg_certificate_annotations c)(cfg_certificate_coverage c)a Ha) as Hi.
   unfold cfg_finite_arrays_work in Ha;rewrite translated_invariant_array_work_reference in Ha.
   pose proof(@invariant_array_of_lists_lengths _ _ _ _ _ Ha) as [Hl _].
   rewrite length_map in Hl.
   pose proof(finite_dimensions_sum_bound _ _ (length(cfg_certificate_annotations c)) Hd) as Hdim.
   unfold cfg_prepared_budget;cbv [cfg_annotation] in *;rewrite Hi.
   unfold validation_timing_budget.
   change (annotation_count(invariant_array_evidence a)) with (count_array_length(invariant_array_annotations a)).
   rewrite Hl;unfold cfg_certificate_validation_budget;lia.
Qed.
