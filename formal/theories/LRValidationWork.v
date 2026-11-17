(* SPDX-License-Identifier: BSD-3-Clause
   Reuse measured local structural checks with the established LR label charge.
   LR service semantics remain justified by the existing LR acceptance theorem. *)
From Stdlib Require Import List Bool Arith QArith.
From WcetProof Require Import ValidationWork CfgValidationWork MemoryValidationWork
 DiagnosticPreparedBoolean CfgDiagnostic MemoryPipelineDiagnostic CfgComponentResult
 CfgLRFinite CfgLRBound CfgLRIndexed MemoryLRIndexed CfgFiniteCertificate MemoryPipelineFinite
 LocalMachineProgram LRLabelCharges CfgIndexedBound CfgLocalClosure CfgInputAdmission
 MemoryPipelineClosure MemoryPipelineInput AssemblyMemoryCFG
 Invariant InvariantArray FiniteTable InvariantShapeWork InvariantPreparationWork
 TableConstructionWork Flow.
Definition cfg_lr_validation_input input theta rho :=
 CfgFiniteInput (cfg_input_code input)
 (LocalMachineParameters (local_machine_capacity(cfg_input_parameters input))(lr_label_delay theta rho 1))
 (cfg_input_exit input)(cfg_input_region input).
Definition memory_lr_validation_input input theta rho :=
 MemoryFiniteInput (memory_input_code input)
 (LocalMachineParameters (local_machine_capacity(memory_input_parameters input))(lr_label_delay theta rho 1))
 (memory_input_exit input)(memory_input_region input)(memory_input_address_budget input).
Definition cfg_lr_validation_prepared input theta rho certificate evidence project dimensions :=
 if lr_parameters_validb theta rho 1 then
 let result:=cfg_validation_prepared (cfg_lr_validation_input input theta rho) certificate evidence project dimensions in
 validation_charge (ValidationWork 0 0 1 0 0 0 0 0 0)
 (cfg_component_bool(fst result),snd result)
 else (false,ValidationWork 0 0 1 0 0 0 0 0 0).
Theorem cfg_lr_validation_prepared_reference input theta rho certificate evidence project dimensions :
 fst(cfg_lr_validation_prepared input theta rho certificate evidence project dimensions)=
 cfg_lr_finite_check_with input theta rho certificate evidence project dimensions.
Proof.
 unfold cfg_lr_validation_prepared.
 destruct(lr_parameters_validb theta rho 1) eqn:Hp;cbn [validation_charge fst].
 - rewrite cfg_validation_prepared_reference,cfg_diagnostic_prepared_boolean.
 unfold cfg_lr_finite_check_with,cfg_lr_input_indexed_bound_check,
 cfg_lr_validation_input,cfg_finite_indexed_check_with,cfg_finite_model,
 local_machine_bridge_parameters;cbn [cfg_input_code cfg_input_parameters cfg_input_exit cfg_input_region local_machine_capacity local_machine_delay MachineRoundCore.round_core_model_request_size].
 rewrite Hp;reflexivity.
 - unfold cfg_lr_finite_check_with,cfg_lr_input_indexed_bound_check,cfg_finite_model,local_machine_bridge_parameters.
 cbn [MachineRoundCore.round_core_model_request_size];rewrite Hp;reflexivity.
Qed.
Definition memory_lr_validation_prepared input theta rho certificate evidence values project dimensions :=
 if lr_parameters_validb theta rho 1 then
 let result:=memory_validation_prepared (memory_lr_validation_input input theta rho) certificate evidence values project dimensions in
 validation_charge (ValidationWork 0 0 1 0 0 0 0 0 0)
 (cfg_component_bool(fst result),snd result)
 else (false,ValidationWork 0 0 1 0 0 0 0 0 0).
Theorem memory_lr_validation_prepared_reference input theta rho certificate evidence values project dimensions :
 fst(memory_lr_validation_prepared input theta rho certificate evidence values project dimensions)=
 memory_lr_finite_check_with input theta rho certificate evidence values project dimensions.
Proof.
 unfold memory_lr_validation_prepared.
 destruct(lr_parameters_validb theta rho 1) eqn:Hp;cbn [validation_charge fst].
 - rewrite memory_validation_prepared_reference,memory_diagnostic_prepared_boolean.
 unfold memory_lr_finite_check_with,memory_lr_input_indexed_check,memory_lr_components_indexed_check,
 memory_lr_validation_input,memory_diagnostic_problem,memory_finite_model,
 local_machine_bridge_parameters;cbn [memory_input_code memory_input_parameters memory_input_exit memory_input_region memory_input_address_budget local_machine_capacity local_machine_delay memory_local_model MemoryPipelineInput.memory_input_problem MachineRoundCore.round_core_model_request_size].
 rewrite Hp;

 destruct(memory_code_supported(memory_input_code input));
 destruct(CollectingFinite.collecting_finite_registers_admitb
 (cfg_value_registers(fst(memory_input_region input))));cbn;reflexivity.
 - unfold memory_lr_finite_check_with,memory_lr_input_indexed_check,memory_lr_components_indexed_check,memory_finite_model,local_machine_bridge_parameters.
 cbn [memory_local_model MemoryPipelineInput.memory_input_problem MachineRoundCore.round_core_model_request_size];rewrite Hp.
 destruct(memory_code_supported(memory_input_code input));
 destruct(CollectingFinite.collecting_finite_registers_admitb (cfg_value_registers(fst(memory_input_region input))));reflexivity.
Qed.
Definition cfg_lr_validation_finite input theta rho certificate :=
 let shape:=cfg_finite_shape_work (cfg_lr_shape_input input) certificate in
 validation_charge (ValidationWork (snd shape) 0 0 0 0 0 0 0 0)
 (if fst shape then
 let arrays:=cfg_finite_arrays_work certificate in
 let project:=finite_table_build_work(cfg_certificate_projection certificate) in
 let dimensions:=finite_table_build_work(cfg_certificate_dimensions certificate) in
 validation_charge (ValidationWork 0 (snd arrays+snd project+snd dimensions) 0 0 0 0 0 0 0)
 (match fst arrays,fst project,fst dimensions with
 |Some arrays,Some project,Some dimensions=>
 let result:=cfg_lr_validation_prepared input theta rho certificate (invariant_array_evidence arrays) (finite_table_value 0%nat project)(finite_table_lookup dimensions) in
 (if fst result then Some(flow_claimed(cfg_certificate_lp certificate)) else None,snd result)
 |_,_,_=> (None,validation_zero) end)
 else (None,validation_zero)).
Theorem cfg_lr_validation_finite_reference input theta rho certificate :
 fst(cfg_lr_validation_finite input theta rho certificate)=
 cfg_lr_check_finite input theta rho certificate.
Proof.
 unfold cfg_lr_validation_finite,cfg_lr_check_finite.
 rewrite validation_charge_reference;cbn zeta.
 destruct(fst(cfg_finite_shape_work _ _));[|reflexivity].
 rewrite validation_charge_reference.
 destruct(fst(cfg_finite_arrays_work certificate));
 destruct(fst(finite_table_build_work(cfg_certificate_projection certificate)));
 destruct(fst(finite_table_build_work(cfg_certificate_dimensions certificate)));
 try reflexivity.
 cbn [fst];rewrite cfg_lr_validation_prepared_reference;reflexivity.
Qed.
Print Assumptions cfg_lr_validation_prepared_reference.
Print Assumptions cfg_lr_validation_finite_reference.
Definition memory_lr_validation_finite input theta rho certificate :=
 let shape:=memory_finite_shape_work (memory_lr_shape_input input) certificate in
 validation_charge (ValidationWork (snd shape) 0 0 0 0 0 0 0 0)
 (if fst shape then
 let arrays:=memory_finite_arrays_work certificate in
 let values:=memory_finite_value_arrays_work certificate in
 let project:=finite_table_build_work(memory_certificate_projection certificate) in
 let dimensions:=finite_table_build_work(memory_certificate_dimensions certificate) in
 validation_charge (ValidationWork 0 (snd arrays+snd values+snd project+snd dimensions) 0 0 0 0 0 0 0)
 (match fst arrays,fst values,fst project,fst dimensions with
 |Some arrays,Some values,Some project,Some dimensions=>
 let result:=memory_lr_validation_prepared input theta rho certificate (invariant_array_evidence arrays) (invariant_array_evidence values) (finite_table_value 0%nat project)(finite_table_lookup dimensions) in
 (if fst result then Some(flow_claimed(memory_certificate_lp certificate)) else None,snd result)
 |_,_,_,_=> (None,validation_zero) end)
 else (None,validation_zero)).
Theorem memory_lr_validation_finite_reference input theta rho certificate :
 fst(memory_lr_validation_finite input theta rho certificate)=
 memory_lr_check_finite input theta rho certificate.
Proof.
 unfold memory_lr_validation_finite,memory_lr_check_finite.
 rewrite validation_charge_reference;cbn zeta.
 destruct(fst(memory_finite_shape_work _ _));[|reflexivity].
 rewrite validation_charge_reference.
 destruct(fst(memory_finite_arrays_work certificate));
 destruct(fst(memory_finite_value_arrays_work certificate));
 destruct(fst(finite_table_build_work(memory_certificate_projection certificate)));
 destruct(fst(finite_table_build_work(memory_certificate_dimensions certificate)));
 try reflexivity.
 cbn [fst];rewrite memory_lr_validation_prepared_reference;reflexivity.
Qed.
Print Assumptions memory_lr_validation_prepared_reference.
Print Assumptions memory_lr_validation_finite_reference.
