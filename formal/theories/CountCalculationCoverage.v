(* SPDX-License-Identifier: BSD-3-Clause
   Specification of the calculation cost of the reached count-check path.
   This specification is not executed by the consumer. Existing counters bound
   it, so obtaining the bound never repeats domain operations. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import CountQueryPreparation CountQueryWork
 OrderQueryRows MemoryQueryChecks OrderCalculationChecks MemoryCalculationChecks CountCalculationRows
 InvariantDetailedWork InvariantResult InvariantPreparationWork AssemblyOrderIndexed
 AssemblyMemoryCFG ArrayConstructionWork TableConstructionWork.
Local Open Scope nat_scope.
Definition count_calculation_price prices admission validity upper :=
 admission+potential_calculation_price prices validity upper+progress_calculation_price prices.
Definition cfg_count_calculation_cost prices validity upper_price
 program exit initial rows entry refs sites terms offsets upper ranks cap :=
 let site:=fst(indexed_site_queries sites)in
 let offset:=fst(indexed_offset_queries offsets)in
 let rank:=fst(indexed_offset_queries ranks)in
 if Nat.eqb(length rows)(length refs)then
 match fst(invariant_array_of_lists_work entry rows refs)with
 |None=>0
 |Some arrays=>match fst(invariant_array_detailed(order_indexed_ops program exit initial)tt arrays)with
 |InvariantValid=>
 let potential:=order_potential_calculations prices validity upper_price program initial rows site terms offset upper in
 if fst(fst(fst potential))then
 snd potential+snd(order_progress_calculations prices program exit rows site rank cap)
 else snd potential
 |_=>0 end end else 0.
Theorem cfg_count_calculation_coverage prices validity upper_price
 program exit initial rows entry refs sites terms offsets upper ranks cap :
 cfg_count_calculation_cost prices validity upper_price program exit initial rows entry refs sites terms offsets upper ranks cap<=
 count_calculation_price prices 0 validity upper_price*
 snd(fst(fst(cfg_count_queries_prepared program exit initial rows entry refs sites terms offsets upper ranks cap))).
Proof.
 unfold cfg_count_calculation_cost,cfg_count_queries_prepared;cbn zeta.
 rewrite !construction_length_exact;cbn [fst snd].
 destruct(Nat.eqb(length rows)(length refs));[|apply Nat.le_0_l].
 destruct(fst(invariant_array_of_lists_work entry rows refs));[|apply Nat.le_0_l].
 destruct(fst(invariant_array_detailed _ _ _));cbn [fst snd];try apply Nat.le_0_l.
 pose proof(order_potential_calculations_reached prices validity upper_price program initial rows
 (fst(indexed_site_queries sites))terms(fst(indexed_offset_queries offsets))upper)as Hp.
 pose proof(order_progress_calculations_reached prices program exit rows
 (fst(indexed_site_queries sites))(fst(indexed_offset_queries ranks))cap)as Hr.
 rewrite order_potential_calculations_reference.
 destruct(fst(fst(order_potential_queries _ _ _ _ _ _ _)));cbn [fst snd];
 unfold count_calculation_price;nia.
Qed.
Definition memory_count_calculation_cost prices admission validity upper_price p evidence sites terms offsets upper ranks cap :=
 let site:=fst(indexed_site_queries sites)in
 let offset:=fst(indexed_offset_queries offsets)in
 let rank:=fst(indexed_offset_queries ranks)in
 match fst(invariant_detailed(memory_cfg_ops p)tt evidence)with
 |InvariantValid=>
 let potential:=memory_potential_calculations prices admission validity upper_price p evidence site terms offset upper in
 if fst(fst(fst potential))then
 snd potential+snd(memory_progress_calculations prices admission p evidence site rank cap)
 else snd potential
 |_=>0 end.
Theorem memory_count_calculation_coverage prices admission validity upper_price p evidence sites terms offsets upper ranks cap :
 memory_count_calculation_cost prices admission validity upper_price p evidence sites terms offsets upper ranks cap<=
 count_calculation_price prices admission validity upper_price*
 snd(fst(fst(memory_count_queries_prepared p evidence sites terms offsets upper ranks cap))).
Proof.
 unfold memory_count_calculation_cost,memory_count_queries_prepared;cbn zeta.
 destruct(fst(invariant_detailed _ _ _));cbn [fst snd];try apply Nat.le_0_l.
 pose proof(memory_potential_calculations_reached prices admission validity upper_price p evidence
 (fst(indexed_site_queries sites))terms(fst(indexed_offset_queries offsets))upper)as Hp.
 pose proof(memory_progress_calculations_reached prices admission p evidence
 (fst(indexed_site_queries sites))(fst(indexed_offset_queries ranks))cap)as Hr.
 rewrite memory_potential_calculations_reference.
 destruct(fst(fst(memory_potential_queries _ _ _ _ _ _)));cbn [fst snd];
 unfold count_calculation_price;nia.
Qed.
Print Assumptions cfg_count_calculation_coverage.
Print Assumptions memory_count_calculation_coverage.
