From WcetProof Require Import InvariantShapeWork.
(* SPDX-License-Identifier: BSD-3-Clause
   Finite LR evidence adapters. Existing certificate fields are data only;
   LR parameters remain independent arguments. Wire profile binding is separate.
   Legacy local-delay fields are ignored, including their admission checks. *)
From Stdlib Require Import List Bool QArith.
From WcetProof Require Import Invariant InvariantArray FiniteTable Flow
 LocalMachineProgram CfgFiniteCertificate MemoryPipelineFinite CfgLRInputBound CfgLRIndexed MemoryLRIndexed.
Import ListNotations.
Local Open Scope Q_scope.
From WcetProof Require Import TableConstructionWork InvariantPreparationWork.
Definition cfg_lr_shape_input input :=
 CfgFiniteInput (cfg_input_code input)
 (LocalMachineParameters (local_machine_capacity(cfg_input_parameters input)) 0)
 (cfg_input_exit input) (cfg_input_region input).
Definition memory_lr_shape_input input :=
 MemoryFiniteInput (memory_input_code input)
 (LocalMachineParameters (local_machine_capacity(memory_input_parameters input)) 0)
 (memory_input_exit input) (memory_input_region input) (memory_input_address_budget input).
Definition cfg_lr_finite_check_with input theta rho certificate evidence project dimensions :=
 let region:=cfg_input_region input in
 cfg_lr_input_indexed_bound_check (cfg_input_code input) (cfg_finite_model input) (cfg_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region)
 evidence theta rho
 (cfg_certificate_flow certificate) (cfg_certificate_lp certificate)
 project dimensions
 (cfg_finite_value_meaning (cfg_certificate_value_initial certificate))
 (map cfg_finite_value_meaning (cfg_certificate_value_rows certificate))
 (cfg_certificate_value_entry certificate) (cfg_certificate_value_coverage certificate)
 (cfg_certificate_sites certificate) (cfg_certificate_terms certificate) (cfg_certificate_offsets certificate)
 (cfg_certificate_upper certificate) (cfg_certificate_ranks certificate) (cfg_certificate_rank_cap certificate).
Definition memory_lr_finite_check_with input theta rho certificate evidence values project dimensions :=
 let region:=fst (memory_input_region input) in
 memory_lr_input_indexed_check (memory_input_code input) (memory_finite_model input) (memory_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region) (snd (memory_input_region input)) (memory_input_address_budget input)
 evidence theta rho
 (memory_certificate_flow certificate) (memory_certificate_lp certificate) project dimensions values
 (memory_certificate_sites certificate) (memory_certificate_terms certificate) (memory_certificate_offsets certificate)
 (memory_certificate_upper certificate) (memory_certificate_ranks certificate) (memory_certificate_rank_cap certificate).

Definition cfg_lr_check_finite input theta rho certificate : option Q :=
 if fst(cfg_finite_shape_work (cfg_lr_shape_input input) certificate) then
 match (fst(cfg_finite_arrays_work certificate)),
 (fst(finite_table_build_work (cfg_certificate_projection certificate))),
 (fst(finite_table_build_work (cfg_certificate_dimensions certificate))) with
 |Some arrays,Some project,Some dimensions=>
 if cfg_lr_finite_check_with input theta rho certificate (invariant_array_evidence arrays)
 (finite_table_value 0%nat project) (finite_table_lookup dimensions)
 then Some(flow_claimed (cfg_certificate_lp certificate)) else None
 |_,_,_=>None end else None.
Theorem cfg_lr_finite_refines input theta rho certificate bound :
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 exists evidence project dimensions,
 cfg_lr_finite_check_with input theta rho certificate evidence project dimensions=true /\
 bound=flow_claimed(cfg_certificate_lp certificate).
Proof.
 unfold cfg_lr_check_finite.
 rewrite ?cfg_finite_shape_work_reference, ?memory_finite_shape_work_reference.
 rewrite ?cfg_finite_arrays_work_reference, ?memory_finite_arrays_work_reference, ?memory_finite_value_arrays_work_reference, !finite_table_build_work_reference.
 destruct (cfg_finite_shape _ _); [|discriminate].
 destruct (cfg_finite_arrays _) as [arrays|]; [|discriminate].
 destruct (finite_table_build (cfg_certificate_projection certificate)) as [project|]; [|discriminate].
 destruct (finite_table_build (cfg_certificate_dimensions certificate)) as [dimensions|]; [|discriminate].
 destruct (cfg_lr_finite_check_with _ _ _ _ _ _ _ ) eqn:Hcheck; [|discriminate].
 intro H; inversion H; subst bound. do 3 eexists; split; [exact Hcheck|reflexivity].
Qed.

Definition memory_lr_check_finite input theta rho certificate : option Q :=
 if fst(memory_finite_shape_work (memory_lr_shape_input input) certificate) then
 match (fst(memory_finite_arrays_work certificate)),(fst(memory_finite_value_arrays_work certificate)),
 (fst(finite_table_build_work (memory_certificate_projection certificate))),
 (fst(finite_table_build_work (memory_certificate_dimensions certificate))) with
 |Some arrays,Some values,Some project,Some dimensions=>
 if memory_lr_finite_check_with input theta rho certificate (invariant_array_evidence arrays) (invariant_array_evidence values)
 (finite_table_value 0%nat project) (finite_table_lookup dimensions)
 then Some(flow_claimed (memory_certificate_lp certificate)) else None
 |_,_,_,_=>None end else None.
Theorem memory_lr_finite_refines input theta rho certificate bound :
 memory_lr_check_finite input theta rho certificate=Some bound ->
 exists evidence values project dimensions,
 memory_lr_finite_check_with input theta rho certificate evidence values project dimensions=true /\
 bound=flow_claimed(memory_certificate_lp certificate).
Proof.
 unfold memory_lr_check_finite.
 rewrite ?cfg_finite_shape_work_reference, ?memory_finite_shape_work_reference.
 rewrite ?cfg_finite_arrays_work_reference, ?memory_finite_arrays_work_reference, ?memory_finite_value_arrays_work_reference, !finite_table_build_work_reference.
 destruct (memory_finite_shape _ _); [|discriminate].
 destruct (memory_finite_arrays _) as [arrays|]; [|discriminate].
 destruct (memory_finite_value_arrays _) as [values|]; [|discriminate].
 destruct (finite_table_build (memory_certificate_projection certificate)) as [project|]; [|discriminate].
 destruct (finite_table_build (memory_certificate_dimensions certificate)) as [dimensions|]; [|discriminate].
 destruct (memory_lr_finite_check_with _ _ _ _ _ _ _ _ ) eqn:Hcheck; [|discriminate].
 intro H; inversion H; subst bound. do 4 eexists; split; [exact Hcheck|reflexivity].
Qed.

From WcetProof Require Import MachineInstructions MachineRoundCore AssemblyValueSemantics
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderImage CollectingFinite WordMemoryFinite
 CfgInputAdmission CfgMaximalExecution MemoryPipelineInput MemoryPipelineClosure MemoryPipelineMaximal
 MachineLRPaths LRSemantics CfgLRFlow CfgLRMaximal.
Local Open Scope Q_scope.
Definition memory_lr_finite_problem input :=
 let region:=fst(memory_input_region input) in
 memory_input_problem (memory_input_code input) (memory_finite_model input) (memory_input_exit input)
 (cfg_value_registers region) (cfg_value_pc region) (cfg_value_zero region)
 (cfg_value_signed region) (cfg_value_unsigned region) (snd(memory_input_region input))
 (memory_input_address_budget input).

Theorem cfg_lr_finite_maximal_bound input theta rho certificate bound file actualSigned actualUnsigned
 delivered departure labels events after finish :
 let beginning:=cfg_finite_initial input file actualSigned actualUnsigned in
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed(cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(cfg_input_region input)) actualUnsigned ->
 machine_path_resource (CfgRound.cfg_prepare (order_code_image(cfg_input_code input)) (cfg_finite_model input))
 theta rho (fst beginning) (snd beginning) (round_core_model_request_size(cfg_finite_model input)) delivered departure ->
 cfg_lr_observed_trace (cfg_finite_problem input) theta rho beginning (lr_service_initial theta) labels events after finish ->
 cfg_lr_finite_maximal (cfg_finite_problem input) theta rho after finish ->
 cfg_finished_at (order_code_image(cfg_input_code input)) (cfg_input_exit input) after /\ lr_service_clock finish<=bound.
Proof.
 cbn zeta; intros Hcheck Hr Hs Hu Hresource Htrace Hmaximal.
 destruct (cfg_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [project [dimensions [Htyped ->]]]].
 unfold cfg_lr_finite_check_with in Htyped.
 apply cfg_lr_input_indexed_bound_refines in Htyped.
 eapply cfg_lr_input_maximal_bound;
 [exact Htyped|exact Hr|exact Hs|exact Hu|exact Hresource|exact Htrace|exact Hmaximal].
Qed.

Theorem memory_lr_finite_maximal_bound input theta rho certificate bound file actualSigned actualUnsigned memory
 delivered departure labels events after finish :
 let beginning:=memory_finite_initial input file actualSigned actualUnsigned memory in
 memory_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(fst(memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed(fst(memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(fst(memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd(memory_input_region input)) memory ->
 machine_path_resource (MemoryPipelineRound.memory_pipeline_prepare (memory_finite_program input) (memory_finite_model input))
 theta rho (fst beginning) (snd beginning) (round_core_model_request_size(memory_finite_model input)) delivered departure ->
 memory_lr_observed_trace (memory_lr_finite_problem input) theta rho beginning (lr_service_initial theta) labels events after finish ->
 memory_lr_finite_maximal (memory_lr_finite_problem input) theta rho after finish ->
 memory_finished_at (memory_finite_program input) after /\ lr_service_clock finish<=bound.
Proof.
 cbn zeta; intros Hcheck Hr Hs Hu Hm Hresource Htrace Hmaximal.
 destruct (memory_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [values [project [dimensions [Htyped ->]]]]].
 unfold memory_lr_finite_check_with in Htyped.
 apply memory_lr_input_indexed_refines in Htyped.
 eapply memory_lr_input_maximal_bound;
 [exact Htyped|exact Hr|exact Hs|exact Hu|exact Hm|exact Hresource|exact Htrace|exact Hmaximal].
Qed.

From WcetProof Require Import MachineLRInfinite.
Theorem cfg_lr_finite_no_infinite input theta rho certificate bound file actualSigned actualUnsigned states services :
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 states 0%nat=cfg_finite_initial input file actualSigned actualUnsigned ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed(cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(cfg_input_region input)) actualUnsigned ->
 ~machine_lr_infinite_execution (CfgRound.cfg_prepare (order_code_image(cfg_input_code input)) (cfg_finite_model input))
 (fun state=>order_code_image(cfg_input_code input) (order_pc state)<>None) theta rho states services.
Proof.
 intros Hcheck Hstart Hr Hs Hu.
 destruct (cfg_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [project [dimensions [Htyped _]]]].
 unfold cfg_lr_finite_check_with in Htyped.
 apply cfg_lr_input_indexed_bound_refines in Htyped.
 eapply cfg_lr_input_no_infinite; [exact Htyped|exact Hstart|exact Hr|exact Hs|exact Hu].
Qed.
Theorem memory_lr_finite_no_infinite input theta rho certificate bound file actualSigned actualUnsigned memory states services :
 memory_lr_check_finite input theta rho certificate=Some bound ->
 states 0%nat=memory_finite_initial input file actualSigned actualUnsigned memory ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(fst(memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed(fst(memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(fst(memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd(memory_input_region input)) memory ->
 ~machine_lr_infinite_execution (MemoryPipelineRound.memory_pipeline_prepare (memory_finite_program input) (memory_finite_model input))
 (fun state=>AssemblyMemoryCFG.memory_cfg_image (memory_finite_program input) (order_pc(fst state))<>None) theta rho states services.
Proof.
 intros Hcheck Hstart Hr Hs Hu Hm.
 destruct (memory_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [values [project [dimensions [Htyped _]]]]].
 unfold memory_lr_finite_check_with in Htyped.
 apply memory_lr_input_indexed_refines in Htyped.
 eapply memory_lr_input_no_infinite; [exact Htyped|exact Hstart|exact Hr|exact Hs|exact Hu|exact Hm].
Qed.
