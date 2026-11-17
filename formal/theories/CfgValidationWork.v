From WcetProof Require Import TimingDetailedPreparation.
From WcetProof Require Import CountQueryPreparation.
From WcetProof Require Import ModelPreparationWork.
From WcetProof Require Import ProgramSupportWork.
From WcetProof Require Import ArrayConstructionWork.
From WcetProof Require Import CountDiagnosticPreparation TimingDiagnosticPreparation.
(* SPDX-License-Identifier: BSD-3-Clause
   Retain measured component costs on the actual short-circuit consumer path.
   Count lookup preparation, timing array preparation and domain internals
   remain separate obligations; this is not the final whole-consumer bound. *)
From Stdlib Require Import List Bool Arith QArith.
From WcetProof Require Import ValidationWork CfgDiagnostic CfgComponentResult
 InvariantDetailedWork InvariantResult Invariant InvariantArray FiniteTable
 CfgFiniteCertificate CfgLocalClosure CfgInputAdmission CollectingFinite
 LocalMachineProgram CfgFlowCapacity Flow FlowCheckWork AssemblyOrderImage
 InvariantShapeWork InvariantPreparationWork TableConstructionWork.
Local Open Scope nat_scope.
Definition cfg_validation_next (measured:cfg_component_result*validation_work)
 (next:unit->cfg_component_result*validation_work) :=
 match fst measured with
 | CfgComponentValid => validation_charge (snd measured) (next tt)
 | other => (other,snd measured)
 end.
Lemma cfg_validation_next_reference measured next :
 fst(cfg_validation_next measured next)=
 match fst measured with CfgComponentValid=>fst(next tt)|other=>other end.
Proof. unfold cfg_validation_next;destruct(fst measured);reflexivity. Qed.
Definition cfg_validation_count input certificate :=
 let built:=cfg_problem_work input in
 let p:=fst built in
 let mapped:=construction_map cfg_finite_value_meaning(cfg_certificate_value_rows certificate) in
 let measured:=cfg_count_queries_prepared (cfg_local_program p) (cfg_local_exit p)
 (cfg_finite_value_meaning(cfg_certificate_value_initial certificate))
 (fst mapped)
 (cfg_certificate_value_entry certificate)(cfg_certificate_value_coverage certificate)
 (cfg_certificate_sites certificate)(cfg_certificate_terms certificate)(cfg_certificate_offsets certificate)
 (cfg_certificate_upper certificate)(cfg_certificate_ranks certificate)(cfg_certificate_rank_cap certificate) in
 let result:=fst measured in
 (fst(fst result),validation_record_invariants local_work_zero (snd result) (ValidationWork 0 (snd built+fst(snd measured)+snd mapped) 0 0 (local_work_units(snd result)) (snd(fst result)+snd(snd measured)) 0 0 0)).
Definition cfg_validation_timing input certificate evidence project dimensions :=
 let built:=cfg_problem_work input in
 let detailed:=cfg_timing_detailed (fst built) evidence
 (local_machine_delay(cfg_input_parameters input))(cfg_certificate_flow certificate) project dimensions in
 let measured:=fst detailed in
 let result:=fst measured in
 (fst result,validation_record_timing (snd detailed) (ValidationWork 0 (snd built+snd measured) 0 0 0 0 (snd result) 0 0)).
Definition cfg_validation_capacity certificate :=
 let result:=cfg_flow_capacities_work (cfg_certificate_flow certificate)
 (cfg_certificate_upper certificate)(cfg_certificate_rank_cap certificate) in
 (if fst result then CfgComponentValid else CfgComponentInvalid CfgCapacity,
 ValidationWork 0 0 0 0 0 0 0 (snd result) 0).
Definition cfg_validation_lp certificate :=
 let result:=cfg_lp_result_work (cfg_certificate_flow certificate)(cfg_certificate_lp certificate) in
 (fst result,ValidationWork 0 0 0 0 0 0 0 0 (flow_check_units(snd result))).
Definition cfg_validation_prepared input certificate evidence project dimensions :=
 let built:=cfg_problem_work input in
 let p:=fst built in let region:=cfg_input_region input in
 let supported:=cfg_code_supported_work(cfg_input_code input) in
 validation_charge (ValidationWork 0 (snd built+snd supported) 0 0 0 0 0 0 0)
 (if fst supported then
 if collecting_finite_registers_admitb(cfg_value_registers region) &&
 cfg_input_count_initial_ok (cfg_value_registers region)(cfg_value_pc region)(cfg_value_zero region)
 (cfg_value_signed region)(cfg_value_unsigned region)
 (cfg_finite_value_meaning(cfg_certificate_value_initial certificate)) then
 let invariant:=invariant_detailed (cfg_local_interface p) tt evidence in
 validation_charge (ValidationWork 0 0 3 0 0 0 0 0 0)
 (cfg_validation_next
 (cfg_invariant_result CfgInvariant(fst invariant),
 validation_record_invariants (snd invariant) local_work_zero (ValidationWork 0 0 0 (local_work_units(snd invariant)) 0 0 0 0 0))
 (fun _=>cfg_validation_next (cfg_validation_count input certificate)
 (fun _=>cfg_validation_next (cfg_validation_timing input certificate evidence project dimensions)
 (fun _=>cfg_validation_next (cfg_validation_capacity certificate)
 (fun _=>cfg_validation_lp certificate)))))
 else (CfgComponentInvalid CfgInitial,ValidationWork 0 0 3 0 0 0 0 0 0)
 else (CfgComponentUnknown CfgInput,ValidationWork 0 0 1 0 0 0 0 0 0)).
Theorem cfg_validation_prepared_reference input certificate evidence project dimensions :
 fst(cfg_validation_prepared input certificate evidence project dimensions)=
 cfg_diagnostic_prepared input certificate evidence project dimensions.
Proof.
 unfold cfg_validation_prepared,cfg_diagnostic_prepared,cfg_diagnostic_prepared_work,
 cfg_diagnostic_prepared_detailed;cbn zeta.
 cbn zeta;rewrite cfg_problem_work_reference;rewrite validation_charge_reference,cfg_code_supported_work_reference.
 destruct(cfg_code_supported(cfg_input_code input));[|reflexivity].
 destruct(collecting_finite_registers_admitb _ && cfg_input_count_initial_ok _ _ _ _ _ _);[|reflexivity].
 rewrite validation_charge_reference,!cfg_validation_next_reference.
 unfold cfg_invariant_result;destruct(fst(invariant_detailed _ _ _));cbn [fst];try reflexivity.
 unfold cfg_validation_count,cfg_count_result,cfg_count_result_work;cbn zeta.
 rewrite cfg_problem_work_reference,construction_map_exact;cbn [fst snd].
 rewrite cfg_count_queries_result,cfg_count_result_prepared_reference;cbn [fst].
 destruct(fst(fst(cfg_count_result_detailed _ _ _ _ _ _ _ _ _ _ _ _)));try reflexivity.
 unfold cfg_validation_timing,cfg_timing_result;cbn zeta.
 rewrite cfg_problem_work_reference,cfg_timing_detailed_reference,cfg_timing_result_prepared_reference;cbn [fst].
 destruct(fst(cfg_timing_result_work _ _ _ _ _ _));try reflexivity.
 unfold cfg_validation_capacity,cfg_flow_capacities_ok;cbn [fst].
 destruct(fst(cfg_flow_capacities_work _ _ _));try reflexivity.
Qed.
Definition cfg_validation_finite input certificate :=
 let shape:=cfg_finite_shape_work input certificate in
 validation_charge (ValidationWork (snd shape) 0 0 0 0 0 0 0 0)
 (if fst shape then
 let arrays:=cfg_finite_arrays_work certificate in
 let project:=finite_table_build_work(cfg_certificate_projection certificate) in
 let dimensions:=finite_table_build_work(cfg_certificate_dimensions certificate) in
 validation_charge (ValidationWork 0 (snd arrays+snd project+snd dimensions) 0 0 0 0 0 0 0)
 (match fst arrays,fst project,fst dimensions with
 |Some a,Some p,Some d=>
 let result:=cfg_validation_prepared input certificate (invariant_array_evidence a)
 (finite_table_value 0 p)(finite_table_lookup d) in
 (match fst result with
 |CfgComponentValid=>CfgAccepted(flow_claimed(cfg_certificate_lp certificate))
 |CfgComponentInvalid part=>CfgInvalidEvidence part
 |CfgComponentUnknown part=>CfgUnknown part end,snd result)
 |_,_,_=>(CfgUnknown CfgAllocation,validation_zero) end)
 else (CfgInvalidEvidence CfgShape,validation_zero)).
Theorem cfg_validation_finite_reference input certificate :
 fst(cfg_validation_finite input certificate)=cfg_diagnostic_finite input certificate.
Proof.
 unfold cfg_validation_finite,cfg_diagnostic_finite.
 rewrite validation_charge_reference;cbn zeta.
 destruct(fst(cfg_finite_shape_work input certificate));[|reflexivity].
 rewrite validation_charge_reference.
 destruct(fst(cfg_finite_arrays_work certificate));
 destruct(fst(finite_table_build_work(cfg_certificate_projection certificate)));
 destruct(fst(finite_table_build_work(cfg_certificate_dimensions certificate)));try reflexivity.
 cbn [fst];rewrite cfg_validation_prepared_reference;reflexivity.
Qed.
Theorem cfg_validation_finite_sound input certificate bound :
 fst(cfg_validation_finite input certificate)=CfgAccepted bound ->
 cfg_check_finite input certificate=Some bound.
Proof. rewrite cfg_validation_finite_reference;apply cfg_diagnostic_finite_refines. Qed.
Print Assumptions cfg_validation_prepared_reference.
Print Assumptions cfg_validation_finite_reference.
Print Assumptions cfg_validation_finite_sound.
