(* SPDX-License-Identifier: BSD-3-Clause
   Memory count calculation costs, including per-index annotation admission.
   No inference or successor search is introduced by this instrumentation. *)
From Stdlib Require Import List Arith Lia ZArith Bool.
From WcetProof Require Import CountCalculationWork CountCalculationRows
 OrderCalculationChecks CountQueryWork MemoryQueryRows MemoryQueryChecks
 Invariant FlowCheckWork AssemblyMemoryCFG AssemblyValues AssemblyOrderValues AssemblyAffineForm.
Local Open Scope nat_scope.
Definition memory_calculation_index admission_price p evidence check i :=
 match bounded_annotation evidence i with
 |None=>(((false,1),0),0)
 |Some a=>let checked:=check a in
 (((memory_cfg_admitted p a&&fst(fst(fst checked)),S(snd(fst(fst checked)))),
 snd(fst checked)),admission_price+snd checked)end.
Definition memory_calculation_rows admission_price p evidence check :=
 let indices:=flow_vertex_indices 0(annotation_count evidence) in
 let checked:=count_calculation_list(memory_calculation_index admission_price p evidence check)(fst indices) in
 ((fst(fst checked),(snd indices,snd(fst checked))),snd checked).
Lemma memory_calculation_rows_reference admission_price p evidence check :
 fst(memory_calculation_rows admission_price p evidence check)=
 memory_count_rows_queries p evidence(fun a=>fst(check a)).
Proof.
 unfold memory_calculation_rows,memory_count_rows_queries.
 rewrite count_calculation_list_reference.
 assert(H:forall indices,
 count_query_list(fun i=>fst(memory_calculation_index admission_price p evidence check i))indices=
 count_query_list(memory_count_index_queries p evidence(fun a=>fst(check a)))indices).
 { intro indices;induction indices as[|i rest IH];[reflexivity|].
   cbn [count_query_list];rewrite IH.
   unfold memory_calculation_index,memory_count_index_queries.
   destruct(bounded_annotation evidence i);reflexivity. }
 rewrite H;reflexivity.
Qed.
Lemma memory_calculation_rows_positive p evidence check :
 1<=snd(fst(memory_count_rows_queries p evidence check)).
Proof. unfold memory_count_rows_queries;cbn [fst snd];apply count_query_list_positive. Qed.
Lemma memory_calculation_rows_reached admission_price p evidence
 (check:memory_cfg_annotation->count_query_result) fixed per_unit :
 snd(memory_calculation_rows admission_price p evidence
 (fun a=>count_calculation_wrap fixed per_unit(check a)))<=
 (admission_price+fixed+per_unit)*snd(fst(memory_count_rows_queries p evidence check)).
Proof.
 unfold memory_calculation_rows,memory_count_rows_queries;cbn [fst snd].
 pose proof(count_calculation_list_reached_bound _
 (memory_calculation_index admission_price p evidence
 (fun a=>count_calculation_wrap fixed per_unit(check a)))
 (admission_price+fixed+per_unit)(fst(flow_vertex_indices 0(annotation_count evidence))))as H.
 assert(Hlocal:forall i,
 snd(memory_calculation_index admission_price p evidence
 (fun a=>count_calculation_wrap fixed per_unit(check a))i)<=
 (admission_price+fixed+per_unit)*S(snd(fst(fst(memory_calculation_index admission_price p evidence
 (fun a=>count_calculation_wrap fixed per_unit(check a))i))))).
 { intro i;unfold memory_calculation_index;destruct(bounded_annotation evidence i);
 cbn [count_calculation_wrap fst snd];nia. }
 specialize(H Hlocal).
 pose proof(memory_calculation_rows_reference admission_price p evidence
 (fun a=>count_calculation_wrap fixed per_unit(check a)))as Hr.
 unfold memory_calculation_rows,memory_count_rows_queries in Hr.
 rewrite count_calculation_list_reference in Hr.
 apply(f_equal(fun x=>snd(fst x)))in Hr;cbn [fst snd]in Hr.
 rewrite Hr in H;exact H.
Qed.
Local Open Scope Z_scope.
Definition memory_potential_calculations prices admission_price validity_price upper_price p evidence site terms offset upper :=
 let checked:=memory_calculation_rows admission_price p evidence
 (memory_potential_calculation_row prices p site terms offset)in
 let first:=offset(value_pc(order_value_core(fst(memory_cfg_entry p))))in
 (((affine_valid terms&&
 (affine_upper terms(value_registers(order_value_core(fst(memory_cfg_entry p))))+fst first<=?upper)&&
 fst(fst(fst checked)),snd(fst(fst checked))),
 (fst(snd(fst checked)),(snd(snd(fst checked))+snd first)%nat)),
 (snd checked+validity_price+upper_price+count_inequality_price prices)%nat).
Definition memory_progress_calculations prices admission_price p evidence site rank cap :=
 let checked:=memory_calculation_rows admission_price p evidence
 (memory_progress_calculation_row prices p site rank cap)in
 ((((0<=?cap)&&(match memory_cfg_image p(memory_cfg_exit p)with None=>true|Some _=>false end)&&
 fst(fst(fst checked)),snd(fst(fst checked))),snd(fst checked)),
 (snd checked+count_inequality_price prices)%nat).
Theorem memory_potential_calculations_reference prices admission_price validity_price upper_price p evidence site terms offset upper :
 fst(memory_potential_calculations prices admission_price validity_price upper_price p evidence site terms offset upper)=
 memory_potential_queries p evidence site terms offset upper.
Proof.
 unfold memory_potential_calculations,memory_potential_queries.
 rewrite <-memory_calculation_rows_reference with(admission_price:=admission_price)
 (check:=memory_potential_calculation_row prices p site terms offset).
 reflexivity.
Qed.
Theorem memory_progress_calculations_reference prices admission_price p evidence site rank cap :
 fst(memory_progress_calculations prices admission_price p evidence site rank cap)=
 memory_progress_queries p evidence site rank cap.
Proof.
 unfold memory_progress_calculations,memory_progress_queries.
 rewrite <-memory_calculation_rows_reference with(admission_price:=admission_price)
 (check:=memory_progress_calculation_row prices p site rank cap).
 reflexivity.
Qed.
Theorem memory_potential_calculations_reached prices admission_price validity_price upper_price p evidence site terms offset upper :
 (snd(memory_potential_calculations prices admission_price validity_price upper_price p evidence site terms offset upper)<=
 (admission_price+potential_calculation_price prices validity_price upper_price)*
 snd(fst(memory_potential_queries p evidence site terms offset upper)))%nat.
Proof.
 pose proof(memory_calculation_rows_reached admission_price p evidence
 (memory_potential_row_queries p site terms offset)
 (potential_calculation_fixed prices)(count_inequality_price prices))as H.
 pose proof(memory_calculation_rows_positive p evidence(memory_potential_row_queries p site terms offset))as Hp.
 unfold memory_potential_calculations,memory_potential_queries,potential_calculation_price.
 cbn [fst snd];unfold memory_potential_calculation_row,potential_calculation_wrap;cbv [memory_cfg_annotation WordMemoryFinite.finite_word_memory]in *;nia.
Qed.
Theorem memory_progress_calculations_reached prices admission_price p evidence site rank cap :
 (snd(memory_progress_calculations prices admission_price p evidence site rank cap)<=
 (admission_price+progress_calculation_price prices)*
 snd(fst(memory_progress_queries p evidence site rank cap)))%nat.
Proof.
 pose proof(memory_calculation_rows_reached admission_price p evidence
 (memory_progress_row_queries p site rank cap)
 (progress_calculation_fixed prices)(count_inequality_price prices))as H.
 pose proof(memory_calculation_rows_positive p evidence(memory_progress_row_queries p site rank cap))as Hp.
 unfold memory_progress_calculations,memory_progress_queries,progress_calculation_price.
 cbn [fst snd];unfold memory_progress_calculation_row,progress_calculation_wrap;cbv [memory_cfg_annotation WordMemoryFinite.finite_word_memory]in *;nia.
Qed.
Print Assumptions memory_potential_calculations_reference.
Print Assumptions memory_progress_calculations_reached.
