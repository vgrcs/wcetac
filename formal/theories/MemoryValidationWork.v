From WcetProof Require Import TimingDetailedPreparation.
From WcetProof Require Import CountQueryPreparation.
From WcetProof Require Import ModelPreparationWork.
From WcetProof Require Import ProgramSupportWork.
From WcetProof Require Import CountDiagnosticPreparation TimingDiagnosticPreparation.
(* SPDX-License-Identifier: BSD-3-Clause
   Memory consumer composition, retaining the existing timing-before-count
   evaluation order and the measured work from every reached component. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import ValidationWork CfgValidationWork CfgComponentResult
 MemoryPipelineDiagnostic MemoryPipelineFinite MemoryPipelineClosure MemoryPipelineInput AssemblyMemoryCFG
 InvariantDetailedWork InvariantResult Invariant InvariantArray FiniteTable
 CfgFiniteCertificate CollectingFinite LocalMachineProgram CfgFlowCapacity Flow FlowCheckWork
 InvariantShapeWork InvariantPreparationWork TableConstructionWork.
Local Open Scope nat_scope.
Definition memory_validation_count input certificate values :=
 let built:=memory_problem_work input in
 let measured:=memory_count_queries_prepared (memory_local_program(fst built)) values
 (memory_certificate_sites certificate)(memory_certificate_terms certificate)(memory_certificate_offsets certificate)
 (memory_certificate_upper certificate)(memory_certificate_ranks certificate)(memory_certificate_rank_cap certificate) in
 let result:=fst measured in
 (fst(fst result),validation_record_invariants local_work_zero (snd result) (ValidationWork 0 (snd built+fst(snd measured)) 0 0 (local_work_units(snd result)) (snd(fst result)+snd(snd measured)) 0 0 0)).
Definition memory_validation_timing input certificate evidence project dimensions :=
 let built:=memory_problem_work input in
 let detailed:=memory_timing_detailed (fst built) evidence
 (local_machine_delay(memory_input_parameters input))(memory_certificate_flow certificate) project dimensions in
 let measured:=fst detailed in
 let result:=fst measured in
 (fst result,validation_record_timing (snd detailed) (ValidationWork 0 (snd built+snd measured) 0 0 0 0 (snd result) 0 0)).
Definition memory_validation_capacity certificate :=
 let result:=cfg_flow_capacities_work (memory_certificate_flow certificate)
 (memory_certificate_upper certificate)(memory_certificate_rank_cap certificate) in
 (if fst result then CfgComponentValid else CfgComponentInvalid CfgCapacity,
 ValidationWork 0 0 0 0 0 0 0 (snd result) 0).
Definition memory_validation_lp certificate :=
 let result:=cfg_lp_result_work (memory_certificate_flow certificate)(memory_certificate_lp certificate) in
 (fst result,ValidationWork 0 0 0 0 0 0 0 0 (flow_check_units(snd result))).
Definition memory_validation_prepared input certificate evidence values project dimensions :=
 let built:=memory_problem_work input in
 let p:=fst built in
 let supported:=memory_code_supported_work(memory_input_code input) in
 validation_charge (ValidationWork 0 (snd built+snd supported) 0 0 0 0 0 0 0)
 (if fst supported then
 if collecting_finite_registers_admitb(cfg_value_registers(fst(memory_input_region input))) &&
 Z.eqb(memory_local_exit p)(memory_cfg_exit(memory_local_program p)) then
 let invariant:=invariant_detailed (memory_local_interface p) tt evidence in
 validation_charge (ValidationWork 0 0 3 0 0 0 0 0 0)
 (cfg_validation_next
 (cfg_invariant_result CfgInvariant(fst invariant),
 validation_record_invariants (snd invariant) local_work_zero (ValidationWork 0 0 0 (local_work_units(snd invariant)) 0 0 0 0 0))
 (fun _=>cfg_validation_next (memory_validation_timing input certificate evidence project dimensions)
 (fun _=>cfg_validation_next (memory_validation_count input certificate values)
 (fun _=>cfg_validation_next (memory_validation_capacity certificate)
 (fun _=>memory_validation_lp certificate)))))
 else (CfgComponentInvalid CfgInitial,ValidationWork 0 0 3 0 0 0 0 0 0)
 else (CfgComponentUnknown CfgInput,ValidationWork 0 0 1 0 0 0 0 0 0)).
Theorem memory_validation_prepared_reference input certificate evidence values project dimensions :
 fst(memory_validation_prepared input certificate evidence values project dimensions)=
 memory_diagnostic_prepared input certificate evidence values project dimensions.
Proof.
 unfold memory_validation_prepared,memory_diagnostic_prepared,memory_diagnostic_prepared_detailed;cbn zeta.
 cbn zeta;rewrite memory_problem_work_reference;rewrite validation_charge_reference,memory_code_supported_work_reference.
 destruct(memory_code_supported(memory_input_code input));[|reflexivity].
 destruct(collecting_finite_registers_admitb _ && Z.eqb _ _);[|reflexivity].
 rewrite validation_charge_reference,!cfg_validation_next_reference.
 unfold cfg_invariant_result;destruct(fst(invariant_detailed _ _ _));cbn [fst];try reflexivity.
 unfold memory_validation_timing,memory_timing_result;cbn zeta.
 rewrite memory_problem_work_reference,memory_timing_detailed_reference,memory_timing_result_prepared_reference;cbn [fst].
 destruct(fst(memory_timing_result_work _ _ _ _ _ _));try reflexivity.
 unfold memory_validation_count,memory_count_result,memory_count_result_work;cbn zeta.
 rewrite memory_problem_work_reference,memory_count_queries_result,memory_count_result_prepared_reference;cbn [fst].
 destruct(fst(fst(memory_count_result_detailed _ _ _ _ _ _ _ _)));try reflexivity.
 unfold memory_validation_capacity,cfg_flow_capacities_ok;cbn [fst].
 destruct(fst(cfg_flow_capacities_work _ _ _));reflexivity.
Qed.
Definition memory_validation_finite input certificate :=
 let shape:=memory_finite_shape_work input certificate in
 validation_charge (ValidationWork (snd shape) 0 0 0 0 0 0 0 0)
 (if fst shape then
 let arrays:=memory_finite_arrays_work certificate in
 let values:=memory_finite_value_arrays_work certificate in
 let project:=finite_table_build_work(memory_certificate_projection certificate) in
 let dimensions:=finite_table_build_work(memory_certificate_dimensions certificate) in
 validation_charge (ValidationWork 0 (snd arrays+snd values+snd project+snd dimensions) 0 0 0 0 0 0 0)
 (match fst arrays,fst values,fst project,fst dimensions with
 |Some a,Some v,Some p,Some d=>
 let result:=memory_validation_prepared input certificate (invariant_array_evidence a)
 (invariant_array_evidence v)(finite_table_value 0 p)(finite_table_lookup d) in
 (match fst result with
 |CfgComponentValid=>MemoryAccepted(flow_claimed(memory_certificate_lp certificate))
 |CfgComponentInvalid part=>MemoryInvalidEvidence part
 |CfgComponentUnknown part=>MemoryUnknown part end,snd result)
 |_,_,_,_=>(MemoryUnknown CfgAllocation,validation_zero) end)
 else (MemoryInvalidEvidence CfgShape,validation_zero)).
Theorem memory_validation_finite_reference input certificate :
 fst(memory_validation_finite input certificate)=memory_diagnostic_finite input certificate.
Proof.
 unfold memory_validation_finite,memory_diagnostic_finite.
 rewrite validation_charge_reference;cbn zeta.
 destruct(fst(memory_finite_shape_work input certificate));[|reflexivity].
 rewrite validation_charge_reference.
 destruct(fst(memory_finite_arrays_work certificate));
 destruct(fst(memory_finite_value_arrays_work certificate));
 destruct(fst(finite_table_build_work(memory_certificate_projection certificate)));
 destruct(fst(finite_table_build_work(memory_certificate_dimensions certificate)));try reflexivity.
 cbn [fst];rewrite memory_validation_prepared_reference;reflexivity.
Qed.
Theorem memory_validation_finite_sound input certificate bound :
 fst(memory_validation_finite input certificate)=MemoryAccepted bound ->
 memory_check_finite input certificate=Some bound.
Proof. rewrite memory_validation_finite_reference;apply memory_diagnostic_finite_refines. Qed.
Print Assumptions memory_validation_prepared_reference.
Print Assumptions memory_validation_finite_reference.
Print Assumptions memory_validation_finite_sound.
