(* SPDX-License-Identifier: BSD-3-Clause
   Count preparation with separate structural, preparation and query counters.
   The projection dropping query inspections preserves the prior result/work. *)
From Stdlib Require Import List Arith Lia ZArith.
From WcetProof Require Import CountQueryWork OrderQueryRows MemoryQueryChecks
 CountDiagnosticPreparation CountLookupPreparation CfgComponentResult InvariantResult
 InvariantDetailedWork AssemblyOrderIndexed TableConstructionWork ArrayConstructionWork.
Local Open Scope nat_scope.
Definition cfg_count_queries_prepared program exit initial rows entry refs sites terms offsets upper ranks cap :=
 let site:=indexed_site_queries sites in let offset:=indexed_offset_queries offsets in let rank:=indexed_offset_queries ranks in
 let nr:=construction_length rows in let nf:=construction_length refs in
 let preparation:=snd site+snd offset+snd rank+snd nr+snd nf+1 in
 if Nat.eqb(fst nr)(fst nf)then
 let built:=invariant_array_of_lists_work entry rows refs in
 match fst built with
 |None=>(((CfgComponentUnknown CfgAllocation,0),local_work_zero),(preparation+snd built,0))
 |Some arrays=>let invariant:=invariant_array_detailed(order_indexed_ops program exit initial)tt arrays in
 let checked:=match fst invariant with
 |InvariantInvalid=>((CfgComponentInvalid CfgValueInvariant,0),0)
 |InvariantUnsupported=>((CfgComponentUnknown CfgValueInvariant,0),0)
 |InvariantValid=>
 let potential:=order_potential_queries program initial rows(fst site)terms(fst offset)upper in
 if fst(fst potential)then
 let progress:=order_progress_queries program exit rows(fst site)(fst rank)cap in
 ((if fst(fst progress)then CfgComponentValid else CfgComponentInvalid CfgProgress,
 snd(fst potential)+snd(fst progress)),snd potential+snd progress)
 else((CfgComponentInvalid CfgPotential,snd(fst potential)),snd potential)end in
 ((fst checked,snd invariant),(preparation+snd built,snd checked))end
 else(((CfgComponentInvalid CfgValueInvariant,0),local_work_zero),(preparation,0)).
Theorem cfg_count_queries_prepared_reference program exit initial rows entry refs sites terms offsets upper ranks cap :
 let checked:=cfg_count_queries_prepared program exit initial rows entry refs sites terms offsets upper ranks cap in
 (fst checked,fst(snd checked))=
 cfg_count_result_prepared program exit initial rows entry refs sites terms offsets upper ranks cap.
Proof.
 unfold cfg_count_queries_prepared,cfg_count_result_prepared;cbn zeta.
 rewrite indexed_site_queries_preparation,!indexed_offset_queries_preparation.
 destruct(Nat.eqb _ _);[|reflexivity].
 destruct(fst(invariant_array_of_lists_work entry rows refs));[|reflexivity].
 destruct(fst(invariant_array_detailed _ _ _));cbn [fst snd];try reflexivity.
 rewrite order_potential_queries_reference,order_progress_queries_reference.
 rewrite indexed_site_queries_reference,!indexed_offset_queries_reference,
 indexed_site_work_reference,!indexed_offset_work_reference.
 destruct(fst(OrderCountWork.order_potential_work _ _ _ _ _ _ _));reflexivity.
Qed.
Definition cfg_count_query_budget program rows sites terms (offsets ranks:list(Z*Z)) :=
 fold_right(fun row total=>order_potential_query_budget program terms row
 (S(IntegerLookupHeight.integer_binding_width offsets))
 (S(IntegerLookupHeight.integer_binding_width(map(fun pc=>(pc,tt))sites)))+total)0 rows+
 S(IntegerLookupHeight.integer_binding_width offsets)+
 fold_right(fun row total=>order_progress_query_budget program(PotentialLookup.indexed_site sites)row
 (S(IntegerLookupHeight.integer_binding_width ranks))
 (S(IntegerLookupHeight.integer_binding_width(map(fun pc=>(pc,tt))sites)))+total)0 rows.
Theorem cfg_count_queries_bound program exit initial rows entry refs sites terms offsets upper ranks cap :
 snd(snd(cfg_count_queries_prepared program exit initial rows entry refs sites terms offsets upper ranks cap))<=
 cfg_count_query_budget program rows sites terms offsets ranks.
Proof.
 unfold cfg_count_queries_prepared;cbn zeta.
 destruct(Nat.eqb _ _);[|apply Nat.le_0_l].
 destruct(fst(invariant_array_of_lists_work entry rows refs));[|apply Nat.le_0_l].
 destruct(fst(invariant_array_detailed _ _ _));cbn [fst snd];try apply Nat.le_0_l.
 pose proof(order_potential_queries_bound program initial rows(fst(indexed_site_queries sites))terms(fst(indexed_offset_queries offsets))upper
 (S(IntegerLookupHeight.integer_binding_width offsets))
 (S(IntegerLookupHeight.integer_binding_width(map(fun pc=>(pc,tt))sites)))
 (indexed_offset_queries_bound offsets)(indexed_site_queries_bound sites)) as Hp.
 pose proof(order_progress_queries_bound program exit rows(fst(indexed_site_queries sites))(fst(indexed_offset_queries ranks))cap
 (S(IntegerLookupHeight.integer_binding_width ranks))
 (S(IntegerLookupHeight.integer_binding_width(map(fun pc=>(pc,tt))sites)))
 (indexed_offset_queries_bound ranks)(indexed_site_queries_bound sites)) as Hr.
 rewrite indexed_site_queries_reference in Hr.
 destruct(fst(fst(order_potential_queries _ _ _ _ _ _ _)));cbn [snd];unfold cfg_count_query_budget.
 - apply Nat.add_le_mono;assumption.
 - eapply Nat.le_trans;[exact Hp|apply Nat.le_add_r].
Qed.
Print Assumptions cfg_count_queries_prepared_reference.
Print Assumptions cfg_count_queries_bound.
From WcetProof Require Import MemoryCountWork MemoryCountIndexPreparation AssemblyMemoryCFG
 MemoryQueryRows Invariant.
Definition memory_count_queries_prepared p evidence sites terms offsets upper ranks cap :=
 let site:=indexed_site_queries sites in let offset:=indexed_offset_queries offsets in let rank:=indexed_offset_queries ranks in
 let invariant:=invariant_detailed(memory_cfg_ops p)tt evidence in
 let checked:=match fst invariant with
 |InvariantInvalid=>(((CfgComponentInvalid CfgValueInvariant,0),0),0)
 |InvariantUnsupported=>(((CfgComponentUnknown CfgValueInvariant,0),0),0)
 |InvariantValid=>
 let potential:=memory_potential_queries p evidence(fst site)terms(fst offset)upper in
 if fst(fst potential)then
 let progress:=memory_progress_queries p evidence(fst site)(fst rank)cap in
 (((if fst(fst progress)then CfgComponentValid else CfgComponentInvalid CfgProgress,
 snd(fst potential)+snd(fst progress)),fst(snd potential)+fst(snd progress)),snd(snd potential)+snd(snd progress))
 else(((CfgComponentInvalid CfgPotential,snd(fst potential)),fst(snd potential)),snd(snd potential))end in
 ((fst(fst checked),snd invariant),(snd site+snd offset+snd rank+snd(fst checked),snd checked)).
Theorem memory_count_queries_prepared_reference p evidence sites terms offsets upper ranks cap :
 let checked:=memory_count_queries_prepared p evidence sites terms offsets upper ranks cap in
 (fst checked,fst(snd checked))=memory_count_result_prepared p evidence sites terms offsets upper ranks cap.
Proof.
 unfold memory_count_queries_prepared,memory_count_result_prepared;cbn zeta.
 rewrite indexed_site_queries_preparation,!indexed_offset_queries_preparation.
 destruct(fst(invariant_detailed _ _ _));cbn [fst snd];try reflexivity.
 rewrite memory_potential_queries_reference,memory_progress_queries_reference,
 memory_potential_queries_indices,memory_progress_queries_indices,
 memory_potential_prepared_reference,memory_progress_prepared_reference,
 memory_potential_index_work,memory_progress_index_work.
 rewrite indexed_site_queries_reference,!indexed_offset_queries_reference,
 indexed_site_work_reference,!indexed_offset_work_reference.
 destruct(fst(memory_potential_work _ _ _ _ _ _));reflexivity.
Qed.
Definition memory_count_query_budget p evidence sites terms (offsets ranks:list(Z*Z)) :=
 memory_query_scan_budget evidence(fun a=>memory_potential_query_budget p terms a
 (S(IntegerLookupHeight.integer_binding_width offsets))
 (S(IntegerLookupHeight.integer_binding_width(map(fun pc=>(pc,tt))sites))))+
 S(IntegerLookupHeight.integer_binding_width offsets)+
 memory_query_scan_budget evidence(fun a=>memory_progress_query_budget p(PotentialLookup.indexed_site sites)a
 (S(IntegerLookupHeight.integer_binding_width ranks))
 (S(IntegerLookupHeight.integer_binding_width(map(fun pc=>(pc,tt))sites)))).
Theorem memory_count_queries_bound p evidence sites terms offsets upper ranks cap :
 snd(snd(memory_count_queries_prepared p evidence sites terms offsets upper ranks cap))<=
 memory_count_query_budget p evidence sites terms offsets ranks.
Proof.
 unfold memory_count_queries_prepared;cbn zeta.
 destruct(fst(invariant_detailed _ _ _));cbn [fst snd];try apply Nat.le_0_l.
 pose proof(memory_potential_queries_bound p evidence(fst(indexed_site_queries sites))terms(fst(indexed_offset_queries offsets))upper
 (S(IntegerLookupHeight.integer_binding_width offsets))
 (S(IntegerLookupHeight.integer_binding_width(map(fun pc=>(pc,tt))sites)))
 (indexed_offset_queries_bound offsets)(indexed_site_queries_bound sites)) as Hp.
 pose proof(memory_progress_queries_bound p evidence(fst(indexed_site_queries sites))(fst(indexed_offset_queries ranks))cap
 (S(IntegerLookupHeight.integer_binding_width ranks))
 (S(IntegerLookupHeight.integer_binding_width(map(fun pc=>(pc,tt))sites)))
 (indexed_offset_queries_bound ranks)(indexed_site_queries_bound sites)) as Hr.
 rewrite indexed_site_queries_reference in Hr.
 destruct(fst(fst(memory_potential_queries _ _ _ _ _ _)));cbn [snd];unfold memory_count_query_budget.
 - apply Nat.add_le_mono;assumption.
 - eapply Nat.le_trans;[exact Hp|apply Nat.le_add_r].
Qed.
Print Assumptions memory_count_queries_prepared_reference.
Print Assumptions memory_count_queries_bound.

Lemma cfg_count_queries_result program exit initial rows entry refs sites terms offsets upper ranks cap :
 fst(cfg_count_queries_prepared program exit initial rows entry refs sites terms offsets upper ranks cap)=fst(cfg_count_result_prepared program exit initial rows entry refs sites terms offsets upper ranks cap).
Proof. exact (f_equal fst (cfg_count_queries_prepared_reference program exit initial rows entry refs sites terms offsets upper ranks cap)). Qed.

Lemma cfg_count_queries_preparation program exit initial rows entry refs sites terms offsets upper ranks cap :
 fst(snd(cfg_count_queries_prepared program exit initial rows entry refs sites terms offsets upper ranks cap))=snd(cfg_count_result_prepared program exit initial rows entry refs sites terms offsets upper ranks cap).
Proof. exact (f_equal snd (cfg_count_queries_prepared_reference program exit initial rows entry refs sites terms offsets upper ranks cap)). Qed.

Lemma memory_count_queries_result p evidence sites terms offsets upper ranks cap :
 fst(memory_count_queries_prepared p evidence sites terms offsets upper ranks cap)=fst(memory_count_result_prepared p evidence sites terms offsets upper ranks cap).
Proof. exact (f_equal fst (memory_count_queries_prepared_reference p evidence sites terms offsets upper ranks cap)). Qed.

Lemma memory_count_queries_preparation p evidence sites terms offsets upper ranks cap :
 fst(snd(memory_count_queries_prepared p evidence sites terms offsets upper ranks cap))=snd(memory_count_result_prepared p evidence sites terms offsets upper ranks cap).
Proof. exact (f_equal snd (memory_count_queries_prepared_reference p evidence sites terms offsets upper ranks cap)). Qed.
