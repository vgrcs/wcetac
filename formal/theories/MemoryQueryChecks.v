(* SPDX-License-Identifier: BSD-3-Clause
   Preserve memory count-row and index work while retaining query inspections. *)
From Stdlib Require Import List ZArith Arith Lia Bool.
From WcetProof Require Import CountQueryWork CountListWork MemoryQueryRows MemoryCountWork
 Invariant FlowCheckWork AssemblyMemoryCFG AssemblyValues AssemblyOrderValues AssemblyAffineForm.
Local Open Scope Z_scope.
Definition memory_count_index_queries p evidence check i :=
 match bounded_annotation evidence i with
 |None=>((false,1%nat),0%nat)
 |Some a=>let checked:=check a in
 ((memory_cfg_admitted p a&&fst(fst checked),S(snd(fst checked))),snd checked)end.
Lemma memory_count_index_queries_reference p evidence check i :
 fst(memory_count_index_queries p evidence check i)=
 memory_count_index_work p evidence(fun a=>fst(check a))i.
Proof. unfold memory_count_index_queries,memory_count_index_work;destruct(bounded_annotation evidence i);reflexivity. Qed.
Definition memory_count_rows_queries p evidence check :=
 let indices:=flow_vertex_indices 0(annotation_count evidence) in
 let checked:=count_query_list(memory_count_index_queries p evidence check)(fst indices) in
 (fst checked,(snd indices,snd checked)).
Lemma memory_count_rows_queries_reference p evidence check :
 fst(memory_count_rows_queries p evidence check)=memory_count_rows_work p evidence(fun a=>fst(check a)).
Proof.
 unfold memory_count_rows_queries,memory_count_rows_work;rewrite flow_vertex_indices_exact;cbn [fst].
 rewrite count_query_list_reference;apply count_list_check_ext;intro i;apply memory_count_index_queries_reference.
Qed.
Lemma memory_count_rows_queries_indices p evidence check :
 fst(snd(memory_count_rows_queries p evidence check))=S(annotation_count evidence).
Proof. unfold memory_count_rows_queries;rewrite flow_vertex_indices_exact;reflexivity. Qed.
Definition memory_query_scan_budget {A} (evidence:invariant_evidence A) (budget:A->nat) :=
 fold_right(fun i total=>(match bounded_annotation evidence i with None=>0|Some a=>budget a end)+total)%nat
 0%nat(seq 0(annotation_count evidence)).
Lemma memory_count_rows_queries_bound p evidence check budget :
 (forall a,(snd(check a)<=budget a)%nat)->
 (snd(snd(memory_count_rows_queries p evidence check))<=memory_query_scan_budget evidence budget)%nat.
Proof.
 intro H;unfold memory_count_rows_queries,memory_query_scan_budget;rewrite flow_vertex_indices_exact;cbn [fst snd].
 apply count_query_list_bound;intros i _;unfold memory_count_index_queries.
 destruct(bounded_annotation evidence i);[apply H|reflexivity].
Qed.
Definition memory_potential_queries p evidence site terms offset upper :=
 let checked:=memory_count_rows_queries p evidence(memory_potential_row_queries p site terms offset) in
 let first:=offset(value_pc(order_value_core(fst(memory_cfg_entry p)))) in
 ((affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core(fst(memory_cfg_entry p))))+fst first<=?upper)&&fst(fst checked),snd(fst checked)),
 (fst(snd checked),(snd(snd checked)+snd first)%nat)).
Theorem memory_potential_queries_reference p evidence site terms offset upper :
 fst(memory_potential_queries p evidence site terms offset upper)=
 memory_potential_work p evidence(fun pc=>fst(site pc))terms(fun pc=>fst(offset pc))upper.
Proof.
 unfold memory_potential_queries,memory_potential_work;cbn [fst snd];rewrite memory_count_rows_queries_reference.
 assert(H:memory_count_rows_work p evidence(fun a=>fst(memory_potential_row_queries p site terms offset a))=
 memory_count_rows_work p evidence(memory_potential_row_work p(fun pc=>fst(site pc))terms(fun pc=>fst(offset pc)))).
 { unfold memory_count_rows_work;apply count_list_check_ext;intro i;unfold memory_count_index_work.
   destruct(bounded_annotation evidence i);[rewrite memory_potential_row_queries_reference|];reflexivity. }
 rewrite H;reflexivity.
Qed.
Definition memory_progress_queries p evidence site rank cap :=
 let checked:=memory_count_rows_queries p evidence(memory_progress_row_queries p site rank cap) in
 (((0<=?cap)&&(match memory_cfg_image p(memory_cfg_exit p)with None=>true|Some _=>false end)&&fst(fst checked),snd(fst checked)),snd checked).
Theorem memory_progress_queries_reference p evidence site rank cap :
 fst(memory_progress_queries p evidence site rank cap)=
 memory_progress_work p evidence(fun pc=>fst(site pc))(fun pc=>fst(rank pc))cap.
Proof.
 unfold memory_progress_queries,memory_progress_work;cbn [fst snd];rewrite memory_count_rows_queries_reference.
 assert(H:memory_count_rows_work p evidence(fun a=>fst(memory_progress_row_queries p site rank cap a))=
 memory_count_rows_work p evidence(memory_progress_row_work p(fun pc=>fst(site pc))(fun pc=>fst(rank pc))cap)).
 { unfold memory_count_rows_work;apply count_list_check_ext;intro i;unfold memory_count_index_work.
   destruct(bounded_annotation evidence i);[rewrite memory_progress_row_queries_reference|];reflexivity. }
 rewrite H;reflexivity.
Qed.
Theorem memory_potential_queries_indices p evidence site terms offset upper :
 fst(snd(memory_potential_queries p evidence site terms offset upper))=S(annotation_count evidence).
Proof. unfold memory_potential_queries;cbn [fst snd];apply memory_count_rows_queries_indices. Qed.
Theorem memory_progress_queries_indices p evidence site rank cap :
 fst(snd(memory_progress_queries p evidence site rank cap))=S(annotation_count evidence).
Proof. unfold memory_progress_queries;cbn [fst snd];apply memory_count_rows_queries_indices. Qed.
Theorem memory_potential_queries_bound p evidence site terms offset upper O S :
 (forall pc,(snd(offset pc)<=O)%nat)->(forall pc,(snd(site pc)<=S)%nat)->
 (snd(snd(memory_potential_queries p evidence site terms offset upper))<=
 memory_query_scan_budget evidence(fun a=>memory_potential_query_budget p terms a O S)+O)%nat.
Proof.
 intros Ho Hs;unfold memory_potential_queries;cbn [snd].
 apply Nat.add_le_mono;[apply memory_count_rows_queries_bound;intro a;apply memory_potential_row_queries_bound;assumption|apply Ho].
Qed.
Theorem memory_progress_queries_bound p evidence site rank cap R S :
 (forall pc,(snd(rank pc)<=R)%nat)->(forall pc,(snd(site pc)<=S)%nat)->
 (snd(snd(memory_progress_queries p evidence site rank cap))<=
 memory_query_scan_budget evidence(fun a=>memory_progress_query_budget p(fun pc=>fst(site pc))a R S))%nat.
Proof.
 intros Hr Hs;unfold memory_progress_queries;cbn [snd].
 apply memory_count_rows_queries_bound;intro a;apply memory_progress_row_queries_bound;assumption.
Qed.
Print Assumptions memory_potential_queries_reference.
Print Assumptions memory_progress_queries_reference.
Print Assumptions memory_potential_queries_bound.
