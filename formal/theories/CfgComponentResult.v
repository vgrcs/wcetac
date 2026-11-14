(* SPDX-License-Identifier: BSD-3-Clause
   Component diagnostics reuse local checking, with no convergence or optimizer. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import Invariant InvariantArray InvariantResult AssemblyValues AssemblyOrderValues
 AssemblyOrderIndexed AssemblyOrderIndexedTotal AssemblyOrderPotential AssemblyOrderProgress
 AssemblyAffineForm AssemblyAffinePotential AssemblyPotentialBase Flow FlowArray
 CfgFlowArrayBinding CfgFlowBinding LabelledFlowArray CfgLocalClosure LocalRoundTiming.
Import ListNotations.
Inductive cfg_component := CfgInput | CfgShape | CfgAllocation | CfgInitial | CfgInvariant |
 CfgValueInvariant | CfgPotential | CfgProgress | CfgTiming | CfgCapacity | CfgLP |
 CfgDocumentLimit | CfgWorkLimit | CfgIdentity | CfgEncoding.
Inductive cfg_component_result := CfgComponentValid | CfgComponentInvalid (part:cfg_component) | CfgComponentUnknown (part:cfg_component).
Definition cfg_component_bool r := match r with CfgComponentValid=>true | _=>false end.
Definition cfg_invariant_result part result := match result with
 | InvariantValid=>CfgComponentValid | InvariantInvalid=>CfgComponentInvalid part
 | InvariantUnsupported=>CfgComponentUnknown part end.
Definition cfg_count_result program exit initial rows entry refs sites terms offsets upper ranks cap :=
 if Nat.eqb (length rows) (length refs) then
 match invariant_array_of_lists entry rows refs with
 | None=>CfgComponentUnknown CfgAllocation
 | Some arrays=>match check_invariant_array_result (order_indexed_ops program exit initial) tt arrays with
 | InvariantInvalid=>CfgComponentInvalid CfgValueInvariant
 | InvariantUnsupported=>CfgComponentUnknown CfgValueInvariant
 | InvariantValid=>
 if affine_valid terms &&
 (affine_upper terms (value_registers (order_value_core initial))+
 potential_offset offsets (value_pc (order_value_core initial)) <=? upper)%Z &&
 forallb (order_potential_row program sites terms offsets) rows then
 if order_progress_check program exit rows sites ranks cap then CfgComponentValid
 else CfgComponentInvalid CfgProgress else CfgComponentInvalid CfgPotential end end
 else CfgComponentInvalid CfgValueInvariant.
Theorem cfg_count_result_refines program exit initial rows entry refs sites terms offsets upper ranks cap :
 cfg_count_result program exit initial rows entry refs sites terms offsets upper ranks cap=CfgComponentValid ->
 order_indexed_total_check program exit initial rows entry refs sites terms offsets upper ranks cap=true.
Proof.
 unfold cfg_count_result. destruct (Nat.eqb (length rows) (length refs)); [|discriminate].
 destruct (invariant_array_of_lists entry rows refs) as [arrays|] eqn:Ha; [|discriminate].
 destruct (check_invariant_array_result (order_indexed_ops program exit initial) tt arrays) eqn:Hv; try discriminate.
 destruct (affine_valid terms && (affine_upper terms (value_registers (order_value_core initial))+
 potential_offset offsets (value_pc (order_value_core initial)) <=? upper)%Z &&
 forallb (order_potential_row program sites terms offsets) rows) eqn:Hp; [|discriminate].
 destruct (order_progress_check program exit rows sites ranks cap) eqn:Hr; [|discriminate]. intros _.
 assert (Hvalue:order_indexed_check program exit initial rows entry refs=true).
 { unfold order_indexed_check,check_invariant_indexed,check_invariant_indexed_with_work.
   rewrite Ha. change (check_invariant_array (order_indexed_ops program exit initial) tt arrays=true).
   rewrite <-check_invariant_array_result_refines,Hv; reflexivity. }
 unfold order_indexed_total_check; rewrite Hvalue,Hr.
 rewrite !andb_true_iff in Hp; destruct Hp as [[Ht Hu] Hrows].
 rewrite Ht,Hu,Hrows; reflexivity.
Qed.
Definition cfg_timing_result p evidence delay graph project dimensions :=
 match labelled_flow_edges graph with
 | None=>CfgComponentUnknown CfgAllocation
 | Some edges=>if Nat.eqb (project (entry_reference evidence)) (flow_entry graph) &&
 forallb (cfg_flow_array_row_ok p evidence delay graph edges project dimensions) (seq 0 (annotation_count evidence))
 then CfgComponentValid else CfgComponentInvalid CfgTiming end.
Theorem cfg_timing_result_refines p evidence delay graph project dimensions :
 cfg_timing_result p evidence delay graph project dimensions=CfgComponentValid ->
 cfg_flow_binding_indexed_ok p evidence delay graph project dimensions=true.
Proof.
 unfold cfg_timing_result,cfg_flow_binding_indexed_ok.
 destruct (labelled_flow_edges graph); [|discriminate].
 destruct (Nat.eqb (project (entry_reference evidence)) (flow_entry graph) &&
 forallb (cfg_flow_array_row_ok p evidence delay graph a project dimensions) (seq 0 (annotation_count evidence))); discriminate || reflexivity.
Qed.
Definition cfg_lp_result graph witness :=
 if flow_indexed_input_shape graph witness then
 match flow_array_witness_of_list graph witness with
 | None=>CfgComponentUnknown CfgAllocation
 | Some arrays=>let initial:=flow_array_initial (flow_vertices graph) (flow_size graph) in
 if flow_array_shape_ok graph arrays initial then
 if check_flow_array_from_initial graph arrays initial then CfgComponentValid else CfgComponentInvalid CfgLP
 else CfgComponentUnknown CfgAllocation end
 else CfgComponentInvalid CfgLP.
Theorem cfg_lp_result_refines graph witness : cfg_lp_result graph witness=CfgComponentValid -> check_flow_indexed graph witness=true.
Proof.
 unfold cfg_lp_result,check_flow_indexed.
 destruct (flow_indexed_input_shape graph witness); [|discriminate].
 destruct (flow_array_witness_of_list graph witness) as [arrays|]; [|discriminate].
 destruct (flow_array_shape_ok graph arrays (flow_array_initial (flow_vertices graph) (flow_size graph))); [|discriminate].
 fold (check_flow_array graph arrays).
 destruct (check_flow_array graph arrays); discriminate || reflexivity.
Qed.
