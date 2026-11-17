(* SPDX-License-Identifier: BSD-3-Clause
   Exact Boolean views of diagnostic component checks. These identities permit
   cost-accounted reuse by consumers whose semantic interface is Boolean. *)
From Stdlib Require Import List Bool Arith.
From WcetProof Require Import CfgComponentResult MemoryPipelineDiagnostic
 AssemblyOrderIndexedTotal AssemblyOrderIndexed Invariant InvariantArray InvariantResult
 CfgFlowArrayBinding MemoryFlowArrayBinding LabelledFlowArray FlowCheckWork.
Theorem cfg_count_result_boolean program exit initial rows entry refs sites terms offsets upper ranks cap :
 cfg_component_bool(cfg_count_result program exit initial rows entry refs sites terms offsets upper ranks cap)=
 order_indexed_total_check program exit initial rows entry refs sites terms offsets upper ranks cap.
Proof.
 rewrite cfg_count_result_work_reference.
 unfold cfg_count_result_unmeasured,order_indexed_total_check;cbn zeta.
 unfold order_indexed_check,check_invariant_indexed,check_invariant_indexed_with_work.
 destruct(Nat.eqb(length rows)(length refs)) eqn:Hs.
 - destruct(invariant_array_of_lists entry rows refs) as [arrays|];[|reflexivity].
   fold (check_invariant_array (order_indexed_ops program exit initial) tt arrays).
   rewrite <-check_invariant_array_result_refines.
   destruct(check_invariant_array_result _ _ _);cbn [invariant_result_bool cfg_component_bool andb];try reflexivity.
   destruct(OrderCountLookup.order_lookup_potential _ _ _ _ _ _ _);
   destruct(OrderCountLookup.order_lookup_progress _ _ _ _ _ _);reflexivity.
 - unfold invariant_array_of_lists;rewrite Hs;reflexivity.
Qed.
Theorem cfg_timing_result_boolean p evidence delay graph project dimensions :
 cfg_component_bool(cfg_timing_result p evidence delay graph project dimensions)=
 cfg_flow_binding_indexed_ok p evidence delay graph project dimensions.
Proof.
 rewrite cfg_timing_result_work_reference.
 unfold cfg_timing_result_legacy,cfg_flow_binding_indexed_ok.
 destruct(labelled_flow_edges graph);[|reflexivity].
 destruct(_ && _);reflexivity.
Qed.
Theorem memory_timing_result_boolean p evidence delay graph project dimensions :
 cfg_component_bool(memory_timing_result p evidence delay graph project dimensions)=
 memory_flow_binding_indexed_ok p evidence delay graph project dimensions.
Proof.
 rewrite memory_timing_result_work_reference.
 unfold memory_timing_result_legacy,memory_flow_binding_indexed_ok.
 destruct(labelled_flow_edges graph);[|reflexivity].
 destruct(_ && _);reflexivity.
Qed.
Theorem cfg_lp_result_boolean graph witness :
 cfg_component_bool(cfg_lp_result graph witness)=flow_complete_check graph witness.
Proof.
 unfold cfg_lp_result,cfg_lp_result_work,flow_complete_check.
 destruct(flow_complete_check_work graph witness) as [result work];destruct result;reflexivity.
Qed.
Print Assumptions cfg_count_result_boolean.
Print Assumptions cfg_timing_result_boolean.
Print Assumptions memory_timing_result_boolean.
Print Assumptions cfg_lp_result_boolean.
