(* SPDX-License-Identifier: BSD-3-Clause
   Query-reporting memory count rows, preserving the existing structural result. *)
From Stdlib Require Import List ZArith Arith Lia Bool.
From WcetProof Require Import CountQueryWork CountListWork OrderQueryRows MemoryCountWork
 PotentialLookup AssemblyValues AssemblyOrderValues AssemblyAffineForm AssemblyMemoryCFG AssemblyMemoryPotential.
Local Open Scope Z_scope.
Definition memory_potential_row_queries p site terms offset a :=
 let pc:=value_pc(order_value_core(fst a)) in let current:=offset pc in
 let nonnegative:=0<=?affine_lower terms(value_registers(order_value_core(fst a)))+fst current in
 match memory_affine_effects p terms a with
 |None=>((false,1%nat),snd current)
 |Some effects=>let checked:=count_query_list(potential_query_effect offset site pc(fst current))effects in
 ((nonnegative&&fst(fst checked),S(snd(fst checked))),(snd current+snd checked)%nat)end.
Theorem memory_potential_row_queries_reference p site terms offset a :
 fst(memory_potential_row_queries p site terms offset a)=
 memory_potential_row_work p(fun pc=>fst(site pc))terms(fun pc=>fst(offset pc))a.
Proof.
 unfold memory_potential_row_queries,memory_potential_row_work;cbn zeta.
 destruct(memory_affine_effects p terms a);[|reflexivity].
 rewrite count_query_list_reference;unfold potential_query_effect,indexed_charge;cbn [fst snd].
 destruct(count_list_check_work(fun e=>(fst e+fst(offset(snd e))+
 (if fst(site(value_pc(order_value_core(fst a))))then 1 else 0)<=?fst(offset(value_pc(order_value_core(fst a)))),1%nat))l);reflexivity.
Qed.
Definition memory_potential_query_budget p terms a O S :nat :=
 (O+match memory_affine_effects p terms a with None=>0|Some effects=>(O+S)*List.length effects end)%nat.
Theorem memory_potential_row_queries_bound p site terms offset a O S :
 (forall pc,(snd(offset pc)<=O)%nat)->(forall pc,(snd(site pc)<=S)%nat)->
 (snd(memory_potential_row_queries p site terms offset a)<=memory_potential_query_budget p terms a O S)%nat.
Proof.
 intros Ho Hs;pose proof(Ho(value_pc(order_value_core(fst a)))) as Hcurrent.
 unfold memory_potential_row_queries,memory_potential_query_budget;cbn zeta.
 destruct(memory_affine_effects p terms a)as[effects|];[|cbn [snd];lia].
 cbn [snd].
 pose proof(count_query_list_uniform _ (potential_query_effect offset site(value_pc(order_value_core(fst a)))(fst(offset(value_pc(order_value_core(fst a)))))) (O+S)%nat effects) as H.
 assert(Hlocal:forall e,(snd(potential_query_effect offset site(value_pc(order_value_core(fst a)))(fst(offset(value_pc(order_value_core(fst a)))))e)<=O+S)%nat).
 { intro e;unfold potential_query_effect;cbn [snd];pose proof(Ho(snd e));pose proof(Hs(value_pc(order_value_core(fst a))));lia. }
 specialize(H Hlocal);cbv [memory_cfg_annotation WordMemoryFinite.finite_word_memory] in *;lia.
Qed.
Definition memory_progress_row_queries p (site:Z->bool*nat)(rank:Z->Z*nat)cap a :=
 let pc:=value_pc(order_value_core(fst a)) in let current:=rank pc in let selected:=site pc in
 let bounded:=(0<=?fst current)&&(fst current<=?cap) in
 if fst selected then ((bounded,1%nat),(snd current+snd selected)%nat)else
 match memory_cfg_outputs p a with
 |None=>((false,1%nat),(snd current+snd selected)%nat)
 |Some outputs=>let checked:=count_query_list(fun b=>progress_query_output rank(fst current)(fst b))outputs in
 ((bounded&&fst(fst checked),S(snd(fst checked))),(snd current+snd selected+snd checked)%nat)end.
Theorem memory_progress_row_queries_reference p site rank cap a :
 fst(memory_progress_row_queries p site rank cap a)=
 memory_progress_row_work p(fun pc=>fst(site pc))(fun pc=>fst(rank pc))cap a.
Proof.
 unfold memory_progress_row_queries,memory_progress_row_work;cbn zeta.
 destruct(fst(site(value_pc(order_value_core(fst a)))));[reflexivity|].
 destruct(memory_cfg_outputs p a);[|reflexivity].
 rewrite count_query_list_reference;unfold progress_query_output;cbn [fst snd].
 destruct(count_list_check_work(fun b=>(fst(rank(value_pc(order_value_core(fst b))))<?fst(rank(value_pc(order_value_core(fst a)))),1%nat))l);reflexivity.
Qed.
Definition memory_progress_query_budget p (site:Z->bool) a R S :nat :=
 (R+S+if site(value_pc(order_value_core(fst a)))then 0 else
 match memory_cfg_outputs p a with None=>0|Some outputs=>R*List.length outputs end)%nat.
Theorem memory_progress_row_queries_bound p site rank cap a R S :
 (forall pc,(snd(rank pc)<=R)%nat)->(forall pc,(snd(site pc)<=S)%nat)->
 (snd(memory_progress_row_queries p site rank cap a)<=memory_progress_query_budget p(fun pc=>fst(site pc))a R S)%nat.
Proof.
 intros Hr Hs;pose proof(Hr(value_pc(order_value_core(fst a)))) as Hrank;pose proof(Hs(value_pc(order_value_core(fst a)))) as Hsite.
 unfold memory_progress_row_queries,memory_progress_query_budget;cbn zeta.
 destruct(fst(site(value_pc(order_value_core(fst a)))));[cbn [snd];lia|].
 destruct(memory_cfg_outputs p a)as[outputs|];[|cbn [snd];lia].
 cbn [snd].
 pose proof(count_query_list_uniform _ (fun b=>progress_query_output rank(fst(rank(value_pc(order_value_core(fst a)))))(fst b)) R outputs) as H.
 assert(Hlocal:forall b:memory_cfg_annotation,(snd(progress_query_output rank(fst(rank(value_pc(order_value_core(fst a)))))(fst b))<=R)%nat).
 { intro b;unfold progress_query_output;apply Hr. }
 specialize(H Hlocal);cbv [memory_cfg_annotation WordMemoryFinite.finite_word_memory] in *;lia.
Qed.
Print Assumptions memory_potential_row_queries_reference.
Print Assumptions memory_progress_row_queries_reference.
Print Assumptions memory_progress_row_queries_bound.
