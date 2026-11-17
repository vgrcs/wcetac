(* SPDX-License-Identifier: BSD-3-Clause
   Count preparation is performed once, before local potential/progress checks.
   Separate counters retain lookup construction and immutable value tables. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import CfgComponentResult MemoryPipelineDiagnostic
 CountLookupPreparation TableConstructionWork ArrayConstructionWork
 InvariantDetailedWork InvariantResult AssemblyOrderIndexed AssemblyMemoryCFG
 OrderCountWork MemoryCountWork IntegerLookup.
Local Open Scope nat_scope.
Definition cfg_count_result_prepared program exit initial rows entry refs sites terms offsets upper ranks cap :=
 let site:=indexed_site_work sites in let offset:=indexed_offset_work offsets in let rank:=indexed_offset_work ranks in
 let nr:=construction_length rows in let nf:=construction_length refs in
 let preparation:=snd site+snd offset+snd rank+snd nr+snd nf+1 in
 if Nat.eqb(fst nr)(fst nf) then
 let built:=invariant_array_of_lists_work entry rows refs in
 (match fst built with
 |None=>((CfgComponentUnknown CfgAllocation,0),local_work_zero)
 |Some arrays=>let invariant:=invariant_array_detailed (order_indexed_ops program exit initial) tt arrays in
 (match fst invariant with
 |InvariantInvalid=>(CfgComponentInvalid CfgValueInvariant,0)
 |InvariantUnsupported=>(CfgComponentUnknown CfgValueInvariant,0)
 |InvariantValid=>
 let potential:=order_potential_work program initial rows (fst site) terms (fst offset) upper in
 if fst potential then
 let progress:=order_progress_work program exit rows (fst site)(fst rank) cap in
 (if fst progress then CfgComponentValid else CfgComponentInvalid CfgProgress,snd potential+snd progress)
 else (CfgComponentInvalid CfgPotential,snd potential) end,snd invariant) end,
 preparation+snd built)
 else (((CfgComponentInvalid CfgValueInvariant,0),local_work_zero),preparation).
Theorem cfg_count_result_prepared_reference program exit initial rows entry refs sites terms offsets upper ranks cap :
 fst(cfg_count_result_prepared program exit initial rows entry refs sites terms offsets upper ranks cap)=
 cfg_count_result_detailed program exit initial rows entry refs sites terms offsets upper ranks cap.
Proof.
 unfold cfg_count_result_prepared,cfg_count_result_detailed;cbn zeta.
 rewrite !construction_length_exact;cbn [fst snd].
 rewrite indexed_site_work_reference,!indexed_offset_work_reference.
 destruct(Nat.eqb _ _);reflexivity.
Qed.
Theorem cfg_count_preparation_bound program exit initial rows entry refs sites terms offsets upper ranks cap :
 snd(cfg_count_result_prepared program exit initial rows entry refs sites terms offsets upper ranks cap)<=
 snd(indexed_site_work sites)+snd(indexed_offset_work offsets)+snd(indexed_offset_work ranks)+
 7*(List.length rows+List.length refs)+12.
Proof.
 unfold cfg_count_result_prepared;cbn zeta.
 rewrite !construction_length_exact;cbn [fst snd].
 pose proof(invariant_array_of_lists_work_bound _ entry rows refs).
 destruct(Nat.eqb _ _);cbn [snd];lia.
Qed.
From WcetProof Require Import MemoryCountIndexPreparation Invariant.
Definition memory_count_result_prepared p evidence sites terms offsets upper ranks cap :=
 let site:=indexed_site_work sites in let offset:=indexed_offset_work offsets in let rank:=indexed_offset_work ranks in
 let invariant:=invariant_detailed (memory_cfg_ops p) tt evidence in
 let checks:=match fst invariant with
 |InvariantInvalid=>((CfgComponentInvalid CfgValueInvariant,0),0)
 |InvariantUnsupported=>((CfgComponentUnknown CfgValueInvariant,0),0)
 |InvariantValid=>
 let potential:=memory_potential_prepared p evidence (fst site) terms (fst offset) upper in
 if fst(fst potential) then
 let progress:=memory_progress_prepared p evidence (fst site)(fst rank) cap in
 ((if fst(fst progress) then CfgComponentValid else CfgComponentInvalid CfgProgress,
 snd(fst potential)+snd(fst progress)),snd potential+snd progress)
 else ((CfgComponentInvalid CfgPotential,snd(fst potential)),snd potential) end in
 ((fst checks,snd invariant),snd site+snd offset+snd rank+snd checks).
Theorem memory_count_result_prepared_reference p evidence sites terms offsets upper ranks cap :
 fst(memory_count_result_prepared p evidence sites terms offsets upper ranks cap)=
 memory_count_result_detailed p evidence sites terms offsets upper ranks cap.
Proof.
 unfold memory_count_result_prepared,memory_count_result_detailed;cbn zeta.
 rewrite indexed_site_work_reference,!indexed_offset_work_reference.
 rewrite memory_potential_prepared_reference,memory_progress_prepared_reference.
 destruct(fst(invariant_detailed _ _ _));cbn [fst];try reflexivity.
 destruct(fst(memory_potential_work _ _ _ _ _ _));reflexivity.
Qed.
Theorem memory_count_preparation_bound p evidence sites terms offsets upper ranks cap :
 snd(memory_count_result_prepared p evidence sites terms offsets upper ranks cap)<=
 snd(indexed_site_work sites)+snd(indexed_offset_work offsets)+snd(indexed_offset_work ranks)+
 2*annotation_count evidence+2.
Proof.
 unfold memory_count_result_prepared;cbn zeta.
 destruct(fst(invariant_detailed _ _ _));cbn [snd];try lia.
 destruct(fst(fst(memory_potential_prepared _ _ _ _ _ _)));cbn [snd];
 rewrite memory_potential_index_work,?memory_progress_index_work;lia.
Qed.
Print Assumptions cfg_count_result_prepared_reference.
Print Assumptions cfg_count_preparation_bound.
Print Assumptions memory_count_result_prepared_reference.
Print Assumptions memory_count_preparation_bound.
