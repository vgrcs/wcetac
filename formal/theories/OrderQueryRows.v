(* SPDX-License-Identifier: BSD-3-Clause
   Register potential/progress checks retain query inspections separately from
   their existing structural counters. Current-PC lookup results are shared. *)
From Stdlib Require Import List ZArith Arith Lia Bool.
From WcetProof Require Import CountQueryWork CountListWork OrderCountWork PotentialLookup
 AssemblyValues AssemblyOrderValues AssemblyOrderPotential AssemblyOrderSemantics AssemblyAffineForm.
Local Open Scope Z_scope.
Definition potential_query_effect (offset:Z->Z*nat)(site:Z->bool*nat) pc current e :=
 let target:=offset(snd e) in let selected:=site pc in
 ((fst e+fst target+(if fst selected then 1 else 0)<=?current,1%nat),
 (snd target+snd selected)%nat).
Lemma potential_query_effect_reference offset site pc current e :
 fst(potential_query_effect offset site pc current e)=
 (fst e+fst(offset(snd e))+indexed_charge(fun pc=>fst(site pc))pc<=?current,1%nat).
Proof. reflexivity. Qed.
Definition order_potential_row_queries program site terms offset a :=
 let pc:=value_pc(order_value_core a) in let current:=offset pc in
 let nonnegative:=0<=?affine_lower terms(value_registers(order_value_core a))+fst current in
 match program pc with
 |None=>((nonnegative,1%nat),snd current)
 |Some ins=>match order_effects terms a ins with
 |None=>((false,1%nat),snd current)
 |Some effects=>let checked:=count_query_list(potential_query_effect offset site pc (fst current))effects in
 ((nonnegative && fst(fst checked),S(snd(fst checked))),(snd current+snd checked)%nat) end end.
Theorem order_potential_row_queries_reference program site terms offset a :
 fst(order_potential_row_queries program site terms offset a)=
 order_potential_row_work program (fun pc=>fst(site pc)) terms (fun pc=>fst(offset pc)) a.
Proof.
 unfold order_potential_row_queries,order_potential_row_work;cbn zeta.
 destruct(program(value_pc(order_value_core a)));[|reflexivity].
 destruct(order_effects terms a o);[|reflexivity].
 rewrite count_query_list_reference.
 unfold potential_query_effect,indexed_charge;cbn [fst snd].
 destruct(count_list_check_work
 (fun e=>(fst e+fst(offset(snd e))+(if fst(site(value_pc(order_value_core a)))then 1 else 0)<=?fst(offset(value_pc(order_value_core a))),1%nat))l);reflexivity.
Qed.
Definition order_potential_query_budget program terms a offsetBudget siteBudget :nat :=
 match program(value_pc(order_value_core a)) with
 |None=>offsetBudget
 |Some ins=>match order_effects terms a ins with
 |None=>offsetBudget
 |Some effects=>offsetBudget+(offsetBudget+siteBudget)*List.length effects end end.
Theorem order_potential_row_queries_bound program site terms offset a O S :
 (forall pc,(snd(offset pc)<=O)%nat)->(forall pc,(snd(site pc)<=S)%nat)->
 (snd(order_potential_row_queries program site terms offset a)<=order_potential_query_budget program terms a O S)%nat.
Proof.
 intros Ho Hs;unfold order_potential_row_queries,order_potential_query_budget;cbn zeta.
 destruct(program(value_pc(order_value_core a)));[|apply Ho].
 destruct(order_effects terms a o)as[effects|];[|apply Ho].
 cbn [snd].
 pose proof(count_query_list_uniform _ (potential_query_effect offset site (value_pc(order_value_core a))(fst(offset(value_pc(order_value_core a))))) (O+S)%nat effects) as H.
 assert(Hlocal:forall e,(snd(potential_query_effect offset site (value_pc(order_value_core a))(fst(offset(value_pc(order_value_core a))))e)<=O+S)%nat).
 { intro e;unfold potential_query_effect;cbn [snd];pose proof(Ho(snd e));pose proof(Hs(value_pc(order_value_core a)));lia. }
 specialize(H Hlocal);pose proof(Ho(value_pc(order_value_core a)));lia.
Qed.
Definition progress_query_output (rank:Z->Z*nat) current b :=
 let target:=rank(value_pc(order_value_core b)) in ((fst target<?current,1%nat),snd target).
Definition order_progress_row_queries program (site:Z->bool*nat) (rank:Z->Z*nat) cap a :=
 let pc:=value_pc(order_value_core a) in let current:=rank pc in let selected:=site pc in
 let bounded:=(0<=?fst current)&&(fst current<=?cap) in
 if fst selected then ((bounded,1%nat),(snd current+snd selected)%nat) else
 match program pc with
 |None=>((bounded,1%nat),(snd current+snd selected)%nat)
 |Some _=>match order_successors program a with
 |None=>((false,1%nat),(snd current+snd selected)%nat)
 |Some outputs=>let checked:=count_query_list(progress_query_output rank(fst current))outputs in
 ((bounded && fst(fst checked),S(snd(fst checked))),(snd current+snd selected+snd checked)%nat)end end.
Theorem order_progress_row_queries_reference program site rank cap a :
 fst(order_progress_row_queries program site rank cap a)=
 order_progress_row_work program(fun pc=>fst(site pc))(fun pc=>fst(rank pc))cap a.
Proof.
 unfold order_progress_row_queries,order_progress_row_work;cbn zeta.
 destruct(fst(site(value_pc(order_value_core a))));[reflexivity|].
 destruct(program(value_pc(order_value_core a)));[|reflexivity].
 destruct(order_successors program a);[|reflexivity].
 rewrite count_query_list_reference.
 unfold progress_query_output;cbn [fst snd].
 destruct(count_list_check_work (fun b=>(fst(rank(value_pc(order_value_core b)))<?fst(rank(value_pc(order_value_core a))),1%nat))l);reflexivity.
Qed.
Definition order_progress_query_budget program (site:Z->bool) a rankBudget siteBudget :nat :=
 (rankBudget+siteBudget+if site(value_pc(order_value_core a))then 0 else
 match program(value_pc(order_value_core a))with None=>0|Some _=>
 match order_successors program a with None=>0|Some outputs=>rankBudget*List.length outputs end end)%nat.
Theorem order_progress_row_queries_bound program site rank cap a R S :
 (forall pc,(snd(rank pc)<=R)%nat)->(forall pc,(snd(site pc)<=S)%nat)->
 (snd(order_progress_row_queries program site rank cap a)<=order_progress_query_budget program(fun pc=>fst(site pc))a R S)%nat.
Proof.
 intros Hr Hs;pose proof(Hr(value_pc(order_value_core a))) as Hrank;pose proof(Hs(value_pc(order_value_core a))) as Hsite.
 unfold order_progress_row_queries,order_progress_query_budget;cbn zeta.
 destruct(fst(site(value_pc(order_value_core a))));[cbn [snd];lia|].
 destruct(program(value_pc(order_value_core a)));[|cbn [snd];lia].
 destruct(order_successors program a)as[outputs|];[|cbn [snd];lia].
 cbn [snd].
 pose proof(count_query_list_uniform _ (progress_query_output rank(fst(rank(value_pc(order_value_core a))))) R outputs) as H.
 assert(Hlocal:forall b,(snd(progress_query_output rank(fst(rank(value_pc(order_value_core a))))b)<=R)%nat).
 { intro b;unfold progress_query_output;apply Hr. }
 specialize(H Hlocal);lia.
Qed.
Print Assumptions order_potential_row_queries_reference.
Print Assumptions order_progress_row_queries_reference.
Definition order_potential_queries program initial rows site terms offset upper :=
 let checked:=count_query_list(order_potential_row_queries program site terms offset)rows in
 let first:=offset(value_pc(order_value_core initial)) in
 ((affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core initial))+fst first<=?upper)&&fst(fst checked),snd(fst checked)),
 (snd checked+snd first)%nat).
Theorem order_potential_queries_reference program initial rows site terms offset upper :
 fst(order_potential_queries program initial rows site terms offset upper)=
 order_potential_work program initial rows(fun pc=>fst(site pc))terms(fun pc=>fst(offset pc))upper.
Proof.
 unfold order_potential_queries,order_potential_work,order_potential_rows_work;cbn [fst snd].
 rewrite count_query_list_reference.
 assert(H:count_list_check_work(fun row=>fst(order_potential_row_queries program site terms offset row))rows=
 count_list_check_work(order_potential_row_work program(fun pc=>fst(site pc))terms(fun pc=>fst(offset pc)))rows).
 { apply count_list_check_ext;intro row;apply order_potential_row_queries_reference. }
 rewrite H;destruct(count_list_check_work(order_potential_row_work program(fun pc=>fst(site pc))terms(fun pc=>fst(offset pc)))rows);reflexivity.
Qed.
Definition order_progress_queries program exit rows site rank cap :=
 let checked:=count_query_list(order_progress_row_queries program site rank cap)rows in
 (((0<=?cap)&&(match program exit with None=>true|Some _=>false end)&&fst(fst checked),snd(fst checked)),snd checked).
Theorem order_progress_queries_reference program exit rows site rank cap :
 fst(order_progress_queries program exit rows site rank cap)=
 order_progress_work program exit rows(fun pc=>fst(site pc))(fun pc=>fst(rank pc))cap.
Proof.
 unfold order_progress_queries,order_progress_work;cbn [fst snd];rewrite count_query_list_reference.
 assert(H:count_list_check_work(fun row=>fst(order_progress_row_queries program site rank cap row))rows=
 count_list_check_work(order_progress_row_work program(fun pc=>fst(site pc))(fun pc=>fst(rank pc))cap)rows).
 { apply count_list_check_ext;intro row;apply order_progress_row_queries_reference. }
 rewrite H;destruct(count_list_check_work(order_progress_row_work program(fun pc=>fst(site pc))(fun pc=>fst(rank pc))cap)rows);reflexivity.
Qed.
Theorem order_potential_queries_bound program initial rows site terms offset upper O S :
 (forall pc,(snd(offset pc)<=O)%nat)->(forall pc,(snd(site pc)<=S)%nat)->
 (snd(order_potential_queries program initial rows site terms offset upper)<=
 fold_right(fun row total=>order_potential_query_budget program terms row O S+total)%nat 0%nat rows+O)%nat.
Proof.
 intros Ho Hs;unfold order_potential_queries;cbn [snd].
 pose proof(count_query_list_bound _ (order_potential_row_queries program site terms offset)
 (fun row=>order_potential_query_budget program terms row O S)rows) as H.
 assert(Hlocal:forall row,List.In row rows->(snd(order_potential_row_queries program site terms offset row)<=order_potential_query_budget program terms row O S)%nat).
 { intros;apply order_potential_row_queries_bound;assumption. }
 specialize(H Hlocal);pose proof(Ho(value_pc(order_value_core initial)));lia.
Qed.
Theorem order_progress_queries_bound program exit rows site rank cap R S :
 (forall pc,(snd(rank pc)<=R)%nat)->(forall pc,(snd(site pc)<=S)%nat)->
 (snd(order_progress_queries program exit rows site rank cap)<=
 fold_right(fun row total=>order_progress_query_budget program(fun pc=>fst(site pc))row R S+total)%nat 0%nat rows)%nat.
Proof.
 intros Hr Hs;unfold order_progress_queries;cbn [snd].
 apply count_query_list_bound;intros;apply order_progress_row_queries_bound;assumption.
Qed.
Print Assumptions order_potential_queries_reference.
Print Assumptions order_progress_queries_bound.
