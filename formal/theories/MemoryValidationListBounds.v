From WcetProof Require Import CountQueryPreparation MemoryQueryChecks MemoryQueryRows IntegerLookupHeight.
(* SPDX-License-Identifier: BSD-3-Clause
   Explicit-list bounds for the memory consumer's retained work counters. *)
From WcetProof Require Import ModelPreparationWork.
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import ValidationListBounds ValidationFiniteBounds
 ValidationPreparedBounds ValidationComponentBounds ValidationWork
 CountComponentBounds MemoryCountWork CountLookupPreparation PotentialLookup
 MemoryValidationWork MemoryPipelineFinite MemoryPipelineClosure MemoryPipelineDiagnostic
 FiniteTable Invariant InvariantArray CountArray InvariantPreparationWork TableConstructionWork Flow.
Local Open Scope nat_scope.
Lemma fold_mapped A B C (f:A->B) (g:B->C->C) z xs :
 fold_right g z(map f xs)=fold_right(fun x acc=>g(f x)acc)z xs.
Proof. induction xs;cbn;congruence. Qed.
Definition list_scan_budget {A} (rows:list A) (row_budget:A->nat) :=
 S(length rows)+fold_right(fun row total=>S(row_budget row)+total) 0 rows.
Theorem memory_scan_list_budget A entry (rows:list A) refs arrays row_budget :
 invariant_array_of_lists entry rows refs=Some arrays ->
 memory_scan_budget(invariant_array_evidence arrays)row_budget=list_scan_budget rows row_budget.
Proof.
 intro H;unfold memory_scan_budget,list_scan_budget.
 change (annotation_count(invariant_array_evidence arrays)) with (count_array_length(invariant_array_annotations arrays)).
 destruct(@invariant_array_of_lists_lengths A entry rows refs arrays H) as [Hl _].
 rewrite Hl;f_equal.
 transitivity (fold_right(fun value total=>(match value with None=>1|Some row=>S(row_budget row)end)+total)
  0(map(nth_error rows)(seq 0(length rows)))).
 - rewrite fold_mapped.
   assert (Heq:forall indices,
    fold_right(fun i total=>(match bounded_annotation(invariant_array_evidence arrays)i with None=>1|Some row=>S(row_budget row)end)+total)0 indices=
    fold_right(fun i total=>(match nth_error rows i with None=>1|Some row=>S(row_budget row)end)+total)0 indices).
   { intro indices;induction indices as [|i indices IH];[reflexivity|].
     cbn [fold_right];rewrite(@invariant_array_of_lists_annotation A entry rows refs arrays i H),IH;reflexivity. }
   apply Heq.
 - rewrite invariant_tabulate_nth_error,fold_mapped;reflexivity.
Qed.
Theorem memory_query_scan_list_budget A entry (rows:list A) refs arrays row_budget :
 invariant_array_of_lists entry rows refs=Some arrays ->
 memory_query_scan_budget(invariant_array_evidence arrays)row_budget=fold_right(fun row total=>row_budget row+total)0 rows.
Proof.
 intro H;unfold memory_query_scan_budget.
 change (annotation_count(invariant_array_evidence arrays)) with (count_array_length(invariant_array_annotations arrays)).
 destruct(@invariant_array_of_lists_lengths A entry rows refs arrays H) as [Hl _].
 rewrite Hl.
 transitivity (fold_right(fun value total=>(match value with None=>0|Some row=>row_budget row end)+total)
  0(map(nth_error rows)(seq 0(length rows)))).
 - rewrite fold_mapped.
   assert (Heq:forall indices,
    fold_right(fun i total=>(match bounded_annotation(invariant_array_evidence arrays)i with None=>0|Some row=>row_budget row end)+total)0 indices=
    fold_right(fun i total=>(match nth_error rows i with None=>0|Some row=>row_budget row end)+total)0 indices).
   { intro indices;induction indices as [|i indices IH];[reflexivity|].
     cbn [fold_right];rewrite(@invariant_array_of_lists_annotation A entry rows refs arrays i H),IH;reflexivity. }
   apply Heq.
 - rewrite invariant_tabulate_nth_error,fold_mapped;reflexivity.
Qed.
Definition memory_explicit_count_budget input c :=
 (memory_problem_budget input+snd(indexed_site_work(memory_certificate_sites c))+snd(indexed_offset_work(memory_certificate_offsets c))+
 snd(indexed_offset_work(memory_certificate_ranks c))+2*length(memory_certificate_value_rows c)+2)+
 (3+5*length(memory_certificate_value_rows c)+3*invariant_list_coverage_slots(memory_certificate_value_coverage c))+
 (list_scan_budget(map memory_finite_value_meaning(memory_certificate_value_rows c))
  (memory_potential_row_budget(memory_local_program(memory_diagnostic_problem input))(memory_certificate_terms c))+
  list_scan_budget(map memory_finite_value_meaning(memory_certificate_value_rows c))
  (memory_progress_row_budget(memory_local_program(memory_diagnostic_problem input))(indexed_site(memory_certificate_sites c))))+
 (fold_right(fun a total=>memory_potential_query_budget (memory_local_program(memory_diagnostic_problem input)) (memory_certificate_terms c) a
 (S(integer_binding_width(memory_certificate_offsets c)))
 (S(integer_binding_width(map(fun pc=>(pc,tt))(memory_certificate_sites c))))+total)0(map memory_finite_value_meaning(memory_certificate_value_rows c))+
 S(integer_binding_width(memory_certificate_offsets c))+
 fold_right(fun a total=>memory_progress_query_budget (memory_local_program(memory_diagnostic_problem input)) (indexed_site(memory_certificate_sites c)) a
 (S(integer_binding_width(memory_certificate_ranks c)))
 (S(integer_binding_width(map(fun pc=>(pc,tt))(memory_certificate_sites c))))+total)0(map memory_finite_value_meaning(memory_certificate_value_rows c))).
Theorem memory_count_budget_lists input c v :
 fst(memory_finite_value_arrays_work c)=Some v ->
 memory_validation_count_budget input c (invariant_array_evidence v)=memory_explicit_count_budget input c.
Proof.
 intro Hv.
 pose proof(translated_invariant_budget _ _ memory_finite_value_meaning
 (memory_certificate_value_entry c)(memory_certificate_value_rows c)(memory_certificate_value_coverage c)v Hv) as Hi.
 unfold memory_finite_value_arrays_work in Hv;rewrite translated_invariant_array_work_reference in Hv.
 destruct(@invariant_array_of_lists_lengths _ _ _ _ _ Hv) as [Hl _];rewrite length_map in Hl.
 unfold memory_validation_count_budget,memory_explicit_count_budget,memory_count_rows_budget,memory_count_query_budget.
 change (3+5*annotation_count(invariant_array_evidence v)+3*coverage_slots_for(invariant_array_evidence v)(seq 0(annotation_count(invariant_array_evidence v))))
 with (validation_invariant_budget(invariant_array_evidence v)).
 rewrite Hi.
 rewrite (@memory_scan_list_budget _ _ _ _ _ _ Hv),(@memory_scan_list_budget _ _ _ _ _ _ Hv).
 rewrite !(@memory_query_scan_list_budget _ _ _ _ _ _ Hv).
 change (annotation_count(invariant_array_evidence v)) with (count_array_length(invariant_array_annotations v)).
 rewrite Hl;reflexivity.
Qed.
Definition memory_certificate_validation_budget input c :=
 memory_finite_overhead c+(2*length(memory_input_code input)+1)+2*memory_problem_budget input+3+
 (3+5*length(memory_certificate_annotations c)+3*invariant_list_coverage_slots(memory_certificate_coverage c))+
 (5*flow_size(memory_certificate_flow c)+11*length(memory_certificate_annotations c)+6+
 8*dimension_list_size(memory_certificate_dimensions c))+
 memory_explicit_count_budget input c+
 flow_size(memory_certificate_flow c)+validation_lp_budget(memory_certificate_flow c)(memory_certificate_lp c).
Theorem memory_validation_explicit_evidence_bound input c :
 validation_units(snd(memory_validation_finite input c))<=memory_certificate_validation_budget input c.
Proof.
 unfold memory_certificate_validation_budget.
 set (B:=(2*length(memory_input_code input)+1)+2*memory_problem_budget input+3+
 (3+5*length(memory_certificate_annotations c)+3*invariant_list_coverage_slots(memory_certificate_coverage c))+
 (5*flow_size(memory_certificate_flow c)+11*length(memory_certificate_annotations c)+6+
 8*dimension_list_size(memory_certificate_dimensions c))+
 memory_explicit_count_budget input c+
 flow_size(memory_certificate_flow c)+validation_lp_budget(memory_certificate_flow c)(memory_certificate_lp c)).
 assert (Hbound:validation_units(snd(memory_validation_finite input c))<=memory_finite_overhead c+B).
 { apply memory_validation_finite_units_bound;intros a v d Ha Hv Hd.
   pose proof(translated_invariant_budget _ _ (fun a=>(memory_finite_value_meaning(fst a),snd a))
    (memory_certificate_entry c)(memory_certificate_annotations c)(memory_certificate_coverage c)a Ha) as Hi.
   unfold memory_finite_arrays_work in Ha;rewrite translated_invariant_array_work_reference in Ha.
   pose proof(@invariant_array_of_lists_lengths _ _ _ _ _ Ha) as [Hl _];rewrite length_map in Hl.
   pose proof(finite_dimensions_sum_bound _ _ (length(memory_certificate_annotations c)) Hd) as Hdim.
   unfold memory_prepared_budget;cbv [memory_annotation] in *;rewrite Hi.
   rewrite(memory_count_budget_lists input c v Hv).
   unfold validation_timing_budget.
   change (annotation_count(invariant_array_evidence a)) with (count_array_length(invariant_array_annotations a)).
   rewrite Hl;unfold B;lia. }
 unfold B in Hbound;lia.
Qed.
Print Assumptions memory_count_budget_lists.
Print Assumptions memory_validation_explicit_evidence_bound.

Theorem memory_prepared_explicit_bound input c a v d :
 fst(memory_finite_arrays_work c)=Some a ->
 fst(memory_finite_value_arrays_work c)=Some v ->
 fst(finite_table_build_work(memory_certificate_dimensions c))=Some d ->
 memory_prepared_budget input c (invariant_array_evidence a)(invariant_array_evidence v)(finite_table_lookup d)<=
 memory_certificate_validation_budget input c.
Proof. intros Ha Hv Hd.
   pose proof(translated_invariant_budget _ _ (fun a=>(memory_finite_value_meaning(fst a),snd a))
    (memory_certificate_entry c)(memory_certificate_annotations c)(memory_certificate_coverage c)a Ha) as Hi.
   unfold memory_finite_arrays_work in Ha;rewrite translated_invariant_array_work_reference in Ha.
   pose proof(@invariant_array_of_lists_lengths _ _ _ _ _ Ha) as [Hl _];rewrite length_map in Hl.
   pose proof(finite_dimensions_sum_bound _ _ (length(memory_certificate_annotations c)) Hd) as Hdim.
   unfold memory_prepared_budget;cbv [memory_annotation] in *;rewrite Hi.
   rewrite(memory_count_budget_lists input c v Hv).
   unfold validation_timing_budget.
   change (annotation_count(invariant_array_evidence a)) with (count_array_length(invariant_array_annotations a)).
   rewrite Hl;unfold memory_certificate_validation_budget;lia.
Qed.
