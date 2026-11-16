(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic memory count checks preserve unsupported transfer outcomes.
   No convergence search or count inference is performed here. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant InvariantResult CfgComponentResult
 AssemblyMemoryCFG AssemblyMemoryPotential AssemblyMemoryProgress
 FlowCheckWork PotentialLookup MemoryCountLookup AssemblyAffineForm AssemblyAffinePotential AssemblyPotentialBase
 AssemblyValues AssemblyOrderValues.
Local Open Scope Z_scope.
Definition memory_potential_obligations p evidence sites terms offsets upper :=
 affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core(fst(memory_cfg_entry p))))+
 potential_offset offsets(value_pc(order_value_core(fst(memory_cfg_entry p))))<=?upper) &&
 forallb(fun i=>match bounded_annotation evidence i with
 |None=>false |Some a=>memory_cfg_admitted p a && memory_potential_row p sites terms offsets a end)
 (seq 0 (annotation_count evidence)).
Definition memory_count_result p evidence sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 match check_invariant_result (memory_cfg_ops p) tt evidence with
 | InvariantInvalid=>CfgComponentInvalid CfgValueInvariant
 | InvariantUnsupported=>CfgComponentUnknown CfgValueInvariant
 | InvariantValid=>
 if memory_lookup_potential p evidence site terms offset upper then
 if memory_lookup_progress p evidence site rank cap then CfgComponentValid
 else CfgComponentInvalid CfgProgress else CfgComponentInvalid CfgPotential end.
Theorem memory_count_result_refines p evidence sites terms offsets upper ranks cap :
 cfg_component_bool (memory_count_result p evidence sites terms offsets upper ranks cap)=
 memory_total_check p evidence sites terms offsets upper ranks cap.
Proof.
 unfold memory_count_result,memory_total_check,memory_potential_check; cbn zeta.
 rewrite memory_lookup_potential_reference,memory_lookup_progress_reference.
 rewrite <-check_invariant_result_refines.
 destruct(check_invariant_result (memory_cfg_ops p) tt evidence);
 cbn [invariant_result_bool cfg_component_bool andb]; try reflexivity.
 unfold memory_potential_obligations.
 repeat rewrite andb_assoc.
 destruct (affine_valid terms); cbn; [|reflexivity].
 destruct (affine_upper terms (value_registers (order_value_core (fst (memory_cfg_entry p)))) +
 potential_offset offsets (value_pc (order_value_core (fst (memory_cfg_entry p)))) <=? upper); cbn; [|reflexivity].
 destruct (forallb _ _); cbn; [|reflexivity].
 destruct (memory_progress_check p evidence sites ranks cap); reflexivity.
Qed.
Theorem memory_count_unsupported p evidence sites terms offsets upper ranks cap :
 check_invariant_result (memory_cfg_ops p) tt evidence=InvariantUnsupported ->
 memory_count_result p evidence sites terms offsets upper ranks cap=CfgComponentUnknown CfgValueInvariant.
Proof. intro H; unfold memory_count_result; rewrite H; reflexivity. Qed.

From WcetProof Require Import CollectingFinite LocalMachineProgram CfgFiniteCertificate
 MemoryPipelineFinite MemoryPipelineInput MemoryPipelineBound MemoryPipelineClosure
 MemoryPipelineFlowBinding CfgFlowCapacity Flow.
Definition memory_diagnostic_problem input :=
 let region:=fst(memory_input_region input) in
 memory_input_problem (memory_input_code input) (memory_finite_model input) (memory_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region) (snd(memory_input_region input)) (memory_input_address_budget input).
Definition memory_diagnostic_prepared input certificate evidence values project dimensions :=
 let p:=memory_diagnostic_problem input in
 if memory_code_supported(memory_input_code input) then
 if collecting_finite_registers_admitb(cfg_value_registers(fst(memory_input_region input))) &&
 Z.eqb(memory_local_exit p)(memory_cfg_exit(memory_local_program p)) then
 match check_invariant_result (memory_local_interface p) tt evidence with
 | InvariantInvalid=>CfgComponentInvalid CfgInvariant
 | InvariantUnsupported=>CfgComponentUnknown CfgInvariant
 | InvariantValid=>
 if memory_flow_binding_ok p evidence (local_machine_delay(memory_input_parameters input))
 (memory_certificate_flow certificate) project dimensions then
 match memory_count_result (memory_local_program p) values
 (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate)
 (memory_certificate_upper certificate) (memory_certificate_ranks certificate) (memory_certificate_rank_cap certificate) with
 | CfgComponentValid=>
 if cfg_flow_capacities_ok (memory_certificate_flow certificate) (memory_certificate_upper certificate) (memory_certificate_rank_cap certificate)
 then cfg_lp_result (memory_certificate_flow certificate) (memory_certificate_lp certificate)
 else CfgComponentInvalid CfgCapacity
 | other=>other end
 else CfgComponentInvalid CfgTiming end
 else CfgComponentInvalid CfgInitial else CfgComponentUnknown CfgInput.
Theorem memory_diagnostic_prepared_refines input certificate evidence values project dimensions :
 memory_diagnostic_prepared input certificate evidence values project dimensions=CfgComponentValid ->
 memory_finite_check_with input certificate evidence values project dimensions=true.
Proof.
 unfold memory_diagnostic_prepared; cbn zeta.
 destruct(memory_code_supported(memory_input_code input)) eqn:Hs; [|discriminate].
 destruct(collecting_finite_registers_admitb(cfg_value_registers(fst(memory_input_region input))) &&
 Z.eqb(memory_local_exit(memory_diagnostic_problem input))(memory_cfg_exit(memory_local_program(memory_diagnostic_problem input)))) eqn:Hi; [|discriminate].
 destruct(check_invariant_result _ _ _) eqn:Hv; try discriminate.
 destruct(memory_flow_binding_ok _ _ _ _ _ _) eqn:Ht; [|discriminate].
 destruct(memory_count_result _ _ _ _ _ _ _ _) eqn:Hc; try discriminate.
 destruct(cfg_flow_capacities_ok _ _ _) eqn:Hcap; [|discriminate].
 intro Hlp; apply cfg_lp_result_refines in Hlp.
 pose proof(memory_count_result_refines (memory_local_program(memory_diagnostic_problem input)) values
 (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate)
 (memory_certificate_upper certificate) (memory_certificate_ranks certificate) (memory_certificate_rank_cap certificate)) as Hcount.
 rewrite Hc in Hcount; cbn [cfg_component_bool] in Hcount.
 pose proof(check_invariant_result_refines (memory_local_interface(memory_diagnostic_problem input)) tt evidence) as Hinv.
 rewrite Hv in Hinv; cbn [invariant_result_bool] in Hinv.
 apply andb_true_iff in Hi as [Hr He].
 unfold memory_finite_check_with,memory_input_bound_check,memory_bound_components_check.
 fold(memory_diagnostic_problem input).
 unfold memory_local_check.
 rewrite memory_lookup_total_reference,flow_complete_check_refines.
 rewrite Hs,Hr,He,<-Hinv,Ht,<-Hcount,Hcap,Hlp; reflexivity.
Qed.
From Stdlib Require Import QArith.
From WcetProof Require Import InvariantArray FiniteTable.
Inductive memory_result := MemoryAccepted (bound:Q) |
 MemoryInvalidEvidence (part:cfg_component) | MemoryUnknown (part:cfg_component).
Definition memory_diagnostic_finite input certificate :=
 if memory_finite_shape input certificate then
 match memory_finite_arrays certificate,memory_finite_value_arrays certificate,
 finite_table_build(memory_certificate_projection certificate),finite_table_build(memory_certificate_dimensions certificate) with
 |Some arrays,Some values,Some project,Some dimensions=>
 match memory_diagnostic_prepared input certificate (invariant_array_evidence arrays) (invariant_array_evidence values)
 (finite_table_value 0%nat project) (finite_table_lookup dimensions) with
 |CfgComponentValid=>MemoryAccepted(flow_claimed(memory_certificate_lp certificate))
 |CfgComponentInvalid part=>MemoryInvalidEvidence part
 |CfgComponentUnknown part=>MemoryUnknown part end
 |_,_,_,_=>MemoryUnknown CfgAllocation end else MemoryInvalidEvidence CfgShape.
Theorem memory_diagnostic_finite_refines input certificate bound :
 memory_diagnostic_finite input certificate=MemoryAccepted bound ->
 memory_check_finite input certificate=Some bound.
Proof.
 unfold memory_diagnostic_finite,memory_check_finite.
 destruct(memory_finite_shape input certificate); [|discriminate].
 destruct(memory_finite_arrays certificate) as [arrays|]; [|discriminate].
 destruct(memory_finite_value_arrays certificate) as [values|]; [|discriminate].
 destruct(finite_table_build(memory_certificate_projection certificate)) as [project|]; [|discriminate].
 destruct(finite_table_build(memory_certificate_dimensions certificate)) as [dimensions|]; [|discriminate].
 destruct(memory_diagnostic_prepared _ _ _ _ _ _) eqn:H; try discriminate.
 apply memory_diagnostic_prepared_refines in H; rewrite H; intro Ha; inversion Ha; reflexivity.
Qed.
