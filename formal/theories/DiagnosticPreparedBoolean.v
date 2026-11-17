(* SPDX-License-Identifier: BSD-3-Clause
   Exact Boolean composition, used to retain component accounting in LR checks. *)
From Stdlib Require Import List Bool Arith.
From WcetProof Require Import DiagnosticBooleanReference CfgDiagnostic CfgComponentResult
 CfgFiniteCertificate CfgIndexedBound CfgLocalClosure CfgInputAdmission CfgFlowCapacity
 Invariant InvariantResult InvariantDetailedWork CollectingFinite LocalMachineProgram.
Theorem cfg_diagnostic_prepared_boolean input certificate evidence project dimensions :
 cfg_component_bool(cfg_diagnostic_prepared input certificate evidence project dimensions)=
 cfg_finite_indexed_check_with input certificate evidence project dimensions.
Proof.
 unfold cfg_diagnostic_prepared,cfg_diagnostic_prepared_work,cfg_diagnostic_prepared_detailed,
 cfg_finite_indexed_check_with,cfg_input_indexed_bound_check;cbn zeta.
 fold(cfg_finite_problem input).
 rewrite <-cfg_count_result_boolean,<-cfg_timing_result_boolean,<-cfg_lp_result_boolean.
 unfold cfg_local_check;rewrite <-check_invariant_result_refines.
 cbn [fst];rewrite invariant_detailed_refines.
 destruct(cfg_code_supported(cfg_input_code input));cbn [andb cfg_component_bool];try reflexivity.
 destruct(collecting_finite_registers_admitb(cfg_value_registers(cfg_input_region input)));
 cbn [andb cfg_component_bool];try reflexivity.
 destruct(cfg_input_count_initial_ok _ _ _ _ _ _);cbn [andb cfg_component_bool];try reflexivity.
 destruct(check_invariant_result _ _ _);cbn [invariant_result_bool andb cfg_component_bool];try reflexivity.
 destruct(cfg_count_result _ _ _ _ _ _ _ _ _ _ _ _);
 destruct(cfg_timing_result _ _ _ _ _ _);cbn [andb cfg_component_bool];try reflexivity.
 destruct(cfg_flow_capacities_ok _ _ _);cbn [andb cfg_component_bool];reflexivity.
Qed.
Print Assumptions cfg_diagnostic_prepared_boolean.
From Stdlib Require Import ZArith.
From WcetProof Require Import MemoryPipelineDiagnostic MemoryPipelineFinite MemoryPipelineClosure
 MemoryPipelineInput MemoryFlowArrayBinding MemoryCountLookup AssemblyMemoryCFG
 AssemblyMemoryProgress FlowCheckWork.
Theorem memory_diagnostic_prepared_boolean input certificate evidence values project dimensions :
 let p:=memory_diagnostic_problem input in
 cfg_component_bool(memory_diagnostic_prepared input certificate evidence values project dimensions)=
 memory_code_supported(memory_input_code input) &&
 collecting_finite_registers_admitb(cfg_value_registers(fst(memory_input_region input))) &&
 (Z.eqb(memory_local_exit p)(memory_cfg_exit(memory_local_program p)) &&
 memory_local_check p evidence &&
 memory_flow_binding_indexed_ok p evidence (local_machine_delay(memory_input_parameters input))
 (memory_certificate_flow certificate) project dimensions &&
 memory_lookup_total_check (memory_local_program p) values
 (memory_certificate_sites certificate)(memory_certificate_terms certificate)(memory_certificate_offsets certificate)
 (memory_certificate_upper certificate)(memory_certificate_ranks certificate)(memory_certificate_rank_cap certificate) &&
 cfg_flow_capacities_ok(memory_certificate_flow certificate)(memory_certificate_upper certificate)(memory_certificate_rank_cap certificate) &&
 flow_complete_check(memory_certificate_flow certificate)(memory_certificate_lp certificate)).
Proof.
 cbn zeta;unfold memory_diagnostic_prepared,memory_diagnostic_prepared_detailed;cbn zeta.
 rewrite memory_lookup_total_reference,<-memory_count_result_refines,
 <-memory_timing_result_boolean,<-cfg_lp_result_boolean.
 unfold memory_local_check;rewrite <-check_invariant_result_refines.
 cbn [fst];rewrite invariant_detailed_refines.
 destruct(memory_code_supported(memory_input_code input));cbn [andb cfg_component_bool];try reflexivity.
 destruct(collecting_finite_registers_admitb(cfg_value_registers(fst(memory_input_region input))));
 cbn [andb cfg_component_bool];try reflexivity.
 destruct(Z.eqb _ _);cbn [andb cfg_component_bool];try reflexivity.
 destruct(check_invariant_result _ _ _);cbn [invariant_result_bool andb cfg_component_bool];try reflexivity.
 destruct(memory_timing_result _ _ _ _ _ _);cbn [andb cfg_component_bool];try reflexivity.
 destruct(memory_count_result _ _ _ _ _ _ _ _);cbn [andb cfg_component_bool];try reflexivity.
 destruct(cfg_flow_capacities_ok _ _ _);cbn [andb cfg_component_bool];reflexivity.
Qed.
Print Assumptions memory_diagnostic_prepared_boolean.
