From WcetProof Require Import InvariantShapeWork.
(* SPDX-License-Identifier: BSD-3-Clause
   Diagnostic memory count checks preserve unsupported transfer outcomes.
   No convergence search or count inference is performed here. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant InvariantResult InvariantDetailedWork CfgComponentResult
 AssemblyMemoryCFG AssemblyMemoryPotential AssemblyMemoryProgress
 FlowCheckWork PotentialLookup MemoryCountLookup MemoryCountWork AssemblyAffineForm AssemblyAffinePotential AssemblyPotentialBase
 AssemblyValues AssemblyOrderValues.
Local Open Scope Z_scope.
From WcetProof Require Import TableConstructionWork InvariantPreparationWork.
Definition memory_potential_obligations p evidence sites terms offsets upper :=
 affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core(fst(memory_cfg_entry p))))+
 potential_offset offsets(value_pc(order_value_core(fst(memory_cfg_entry p))))<=?upper) &&
 forallb(fun i=>match bounded_annotation evidence i with
 |None=>false |Some a=>memory_cfg_admitted p a && memory_potential_row p sites terms offsets a end)
 (seq 0 (annotation_count evidence)).
Definition memory_count_result_unmeasured p evidence sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 match check_invariant_result (memory_cfg_ops p) tt evidence with
 | InvariantInvalid=>CfgComponentInvalid CfgValueInvariant
 | InvariantUnsupported=>CfgComponentUnknown CfgValueInvariant
 | InvariantValid=>
 if memory_lookup_potential p evidence site terms offset upper then
 if memory_lookup_progress p evidence site rank cap then CfgComponentValid
 else CfgComponentInvalid CfgProgress else CfgComponentInvalid CfgPotential end.
Definition memory_count_result_work_legacy p evidence sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 match check_invariant_result (memory_cfg_ops p) tt evidence with
 | InvariantInvalid=>(CfgComponentInvalid CfgValueInvariant,0%nat)
 | InvariantUnsupported=>(CfgComponentUnknown CfgValueInvariant,0%nat)
 | InvariantValid=>
 let potential:=memory_potential_work p evidence site terms offset upper in
 if fst potential then
 let progress:=memory_progress_work p evidence site rank cap in
 (if fst progress then CfgComponentValid else CfgComponentInvalid CfgProgress,
  (snd potential + snd progress)%nat)
 else (CfgComponentInvalid CfgPotential,snd potential) end.
Definition memory_count_result_detailed p evidence sites terms offsets upper ranks cap :=
 let site:=indexed_site sites in let offset:=indexed_offset offsets in let rank:=indexed_offset ranks in
 let invariant:=invariant_detailed (memory_cfg_ops p) tt evidence in
 (match fst invariant with
 | InvariantInvalid=>(CfgComponentInvalid CfgValueInvariant,0%nat)
 | InvariantUnsupported=>(CfgComponentUnknown CfgValueInvariant,0%nat)
 | InvariantValid=>
 let potential:=memory_potential_work p evidence site terms offset upper in
 if fst potential then
 let progress:=memory_progress_work p evidence site rank cap in
 (if fst progress then CfgComponentValid else CfgComponentInvalid CfgProgress,
  (snd potential + snd progress)%nat)
 else (CfgComponentInvalid CfgPotential,snd potential) end,snd invariant).
Definition memory_count_result_work p evidence sites terms offsets upper ranks cap :=
 fst (memory_count_result_detailed p evidence sites terms offsets upper ranks cap).
Theorem memory_count_result_detailed_reference p evidence sites terms offsets upper ranks cap :
 memory_count_result_work p evidence sites terms offsets upper ranks cap =
 memory_count_result_work_legacy p evidence sites terms offsets upper ranks cap.
Proof.
 unfold memory_count_result_work,memory_count_result_detailed,memory_count_result_work_legacy; cbn zeta.
 cbn [fst]; rewrite invariant_detailed_refines; reflexivity.
Qed.
Definition memory_count_result p evidence sites terms offsets upper ranks cap :=
 fst (memory_count_result_work p evidence sites terms offsets upper ranks cap).
Theorem memory_count_result_work_reference p evidence sites terms offsets upper ranks cap :
 memory_count_result p evidence sites terms offsets upper ranks cap =
 memory_count_result_unmeasured p evidence sites terms offsets upper ranks cap.
Proof.
 unfold memory_count_result; rewrite memory_count_result_detailed_reference.
 unfold memory_count_result_work_legacy,memory_count_result_unmeasured; cbn zeta.
 destruct (check_invariant_result (memory_cfg_ops p) tt evidence); try reflexivity.
 rewrite memory_potential_work_reference,memory_progress_work_reference.
 destruct (memory_lookup_potential p evidence (indexed_site sites) terms (indexed_offset offsets) upper); [|reflexivity].
 destruct (memory_lookup_progress p evidence (indexed_site sites) (indexed_offset ranks) cap); reflexivity.
Qed.
Theorem memory_count_result_refines p evidence sites terms offsets upper ranks cap :
 cfg_component_bool (memory_count_result p evidence sites terms offsets upper ranks cap)=
 memory_total_check p evidence sites terms offsets upper ranks cap.
Proof.
 rewrite memory_count_result_work_reference.
 unfold memory_count_result_unmeasured,memory_total_check,memory_potential_check; cbn zeta.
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
Proof. intro H; rewrite memory_count_result_work_reference; unfold memory_count_result_unmeasured; rewrite H; reflexivity. Qed.

From WcetProof Require Import CollectingFinite LocalMachineProgram CfgFiniteCertificate
 MemoryPipelineFinite MemoryPipelineInput MemoryPipelineBound MemoryPipelineClosure
 MemoryPipelineFlowBinding CfgFlowCapacity Flow.
From WcetProof Require Import MemoryFlowArrayBinding LabelledFlowArray.
Definition memory_timing_result_legacy p evidence delay graph project dimensions :=
 match labelled_flow_edges graph with
 | None=>CfgComponentUnknown CfgAllocation
 | Some edges=>if Nat.eqb (project (entry_reference evidence)) (flow_entry graph) &&
 forallb (memory_flow_array_row_ok p evidence delay graph edges project dimensions) (seq 0 (annotation_count evidence))
 then CfgComponentValid else CfgComponentInvalid CfgTiming end.
From WcetProof Require Import TimingInstanceWork.
Definition memory_timing_result_work p evidence delay graph project dimensions :=
 match labelled_flow_edges graph with
 | None=>(CfgComponentUnknown CfgAllocation,1%nat)
 | Some edges=>if Nat.eqb (project (entry_reference evidence)) (flow_entry graph) then
 let rows:=memory_timing_rows_work p evidence delay graph edges project dimensions (seq 0 (annotation_count evidence)) in
 (if fst rows then CfgComponentValid else CfgComponentInvalid CfgTiming,S(snd rows))
 else (CfgComponentInvalid CfgTiming,1%nat) end.
Definition memory_timing_result p evidence delay graph project dimensions :=
 fst (memory_timing_result_work p evidence delay graph project dimensions).
Theorem memory_timing_result_work_reference p evidence delay graph project dimensions :
 memory_timing_result p evidence delay graph project dimensions =
 memory_timing_result_legacy p evidence delay graph project dimensions.
Proof.
 unfold memory_timing_result,memory_timing_result_work,memory_timing_result_legacy.
 destruct (labelled_flow_edges graph) as [edges|]; [|reflexivity].
 destruct (Nat.eqb (project (entry_reference evidence)) (flow_entry graph)); [|reflexivity].
 cbn [fst andb]; rewrite memory_timing_rows_work_reference; reflexivity.
Qed.
Theorem memory_timing_result_refines p evidence delay graph project dimensions :
 memory_timing_result p evidence delay graph project dimensions=CfgComponentValid ->
 memory_flow_binding_ok p evidence delay graph project dimensions=true.
Proof.
 intro H; apply memory_flow_binding_indexed_refines.
 rewrite memory_timing_result_work_reference in H.
 unfold memory_timing_result_legacy in H; unfold memory_flow_binding_indexed_ok.
 destruct (labelled_flow_edges graph); [|discriminate].
 destruct (Nat.eqb (project (entry_reference evidence)) (flow_entry graph) &&
 forallb (memory_flow_array_row_ok p evidence delay graph a project dimensions) (seq 0 (annotation_count evidence)));
 discriminate || reflexivity.
Qed.
Definition memory_diagnostic_problem input :=
 let region:=fst(memory_input_region input) in
 memory_input_problem (memory_input_code input) (memory_finite_model input) (memory_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region) (snd(memory_input_region input)) (memory_input_address_budget input).
Definition memory_diagnostic_prepared_detailed input certificate evidence values project dimensions :=
 let p:=memory_diagnostic_problem input in
 if memory_code_supported(memory_input_code input) then
 if collecting_finite_registers_admitb(cfg_value_registers(fst(memory_input_region input))) &&
 Z.eqb(memory_local_exit p)(memory_cfg_exit(memory_local_program p)) then
 let invariant:=invariant_detailed (memory_local_interface p) tt evidence in
 (match fst invariant with
 | InvariantInvalid=>CfgComponentInvalid CfgInvariant
 | InvariantUnsupported=>CfgComponentUnknown CfgInvariant
 | InvariantValid=>
 match memory_timing_result p evidence (local_machine_delay(memory_input_parameters input))
 (memory_certificate_flow certificate) project dimensions with
 | CfgComponentValid=>
 match memory_count_result (memory_local_program p) values
 (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate)
 (memory_certificate_upper certificate) (memory_certificate_ranks certificate) (memory_certificate_rank_cap certificate) with
 | CfgComponentValid=>
 if cfg_flow_capacities_ok (memory_certificate_flow certificate) (memory_certificate_upper certificate) (memory_certificate_rank_cap certificate)
 then cfg_lp_result (memory_certificate_flow certificate) (memory_certificate_lp certificate)
 else CfgComponentInvalid CfgCapacity
 | other=>other end
 | other=>other end end,snd invariant)
 else (CfgComponentInvalid CfgInitial,local_work_zero) else (CfgComponentUnknown CfgInput,local_work_zero).
Definition memory_diagnostic_prepared input certificate evidence values project dimensions :=
 fst (memory_diagnostic_prepared_detailed input certificate evidence values project dimensions).
Theorem memory_diagnostic_prepared_refines input certificate evidence values project dimensions :
 memory_diagnostic_prepared input certificate evidence values project dimensions=CfgComponentValid ->
 memory_finite_check_with input certificate evidence values project dimensions=true.
Proof.
 unfold memory_diagnostic_prepared,memory_diagnostic_prepared_detailed; cbn zeta.
 destruct(memory_code_supported(memory_input_code input)) eqn:Hs; [|discriminate].
 destruct(collecting_finite_registers_admitb(cfg_value_registers(fst(memory_input_region input))) &&
 Z.eqb(memory_local_exit(memory_diagnostic_problem input))(memory_cfg_exit(memory_local_program(memory_diagnostic_problem input)))) eqn:Hi; [|discriminate].
 cbn [fst]; rewrite invariant_detailed_refines.
 destruct(check_invariant_result _ _ _) eqn:Hv; try discriminate.
 destruct(memory_timing_result _ _ _ _ _ _) eqn:Ht; try discriminate.
 apply memory_timing_result_refines in Ht.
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
 if fst(memory_finite_shape_work input certificate) then
 match (fst(memory_finite_arrays_work certificate)),(fst(memory_finite_value_arrays_work certificate)),
 (fst(finite_table_build_work (memory_certificate_projection certificate))),(fst(finite_table_build_work (memory_certificate_dimensions certificate))) with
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
 rewrite ?cfg_finite_shape_work_reference, ?memory_finite_shape_work_reference.
 rewrite ?cfg_finite_arrays_work_reference, ?memory_finite_arrays_work_reference, ?memory_finite_value_arrays_work_reference, !finite_table_build_work_reference.
 destruct(memory_finite_shape input certificate); [|discriminate].
 destruct(memory_finite_arrays certificate) as [arrays|]; [|discriminate].
 destruct(memory_finite_value_arrays certificate) as [values|]; [|discriminate].
 destruct(finite_table_build(memory_certificate_projection certificate)) as [project|]; [|discriminate].
 destruct(finite_table_build(memory_certificate_dimensions certificate)) as [dimensions|]; [|discriminate].
 destruct(memory_diagnostic_prepared _ _ _ _ _ _) eqn:H; try discriminate.
 apply memory_diagnostic_prepared_refines in H; rewrite H; intro Ha; inversion Ha; reflexivity.
Qed.
