(* SPDX-License-Identifier: BSD-3-Clause
   The existing executable finite checker, with a coherent-resource theorem.
   Certificate parsing and all boolean checks are unchanged. *)
From Stdlib Require Import List Bool QArith.
From WcetProof Require Import Flow CfgFiniteCertificate MemoryPipelineFinite CfgLRFinite
 CfgLRIndexed MemoryLRIndexed MachineInstructions MachineRoundCore AssemblyValueSemantics
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderImage CollectingFinite WordMemoryFinite
 CfgInputAdmission CfgMaximalExecution MemoryPipelineInput MemoryPipelineClosure MemoryPipelineMaximal
 MachineLRCoherent MachineLRCoherentObserved LRSemantics CfgLRCoherentProgress
 CfgLRCoherentMaximal CfgLRCoherentInputBound.
Local Open Scope Q_scope.
Theorem cfg_coherent_finite_maximal_bound input theta rho certificate bound file actualSigned actualUnsigned
 delivered departure labels events after finish :
 let beginning:=cfg_finite_initial input file actualSigned actualUnsigned in
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed(cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(cfg_input_region input)) actualUnsigned ->
 machine_coherent_resource (CfgRound.cfg_prepare (order_code_image(cfg_input_code input)) (cfg_finite_model input))
 theta rho departure (fst beginning) (snd beginning) (round_core_model_request_size(cfg_finite_model input)) delivered ->
 cfg_lr_coherent_observed (cfg_finite_problem input) theta rho departure beginning (lr_service_initial theta) labels events after finish ->
 cfg_coherent_finite_maximal (cfg_finite_problem input) theta rho departure after finish ->
 cfg_finished_at (order_code_image(cfg_input_code input)) (cfg_input_exit input) after /\ lr_service_clock finish<=bound.
Proof.
 cbn zeta; intros Hcheck Hr Hs Hu Hresource Htrace Hmaximal.
 destruct (cfg_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [project [dimensions [Htyped ->]]]].
 unfold cfg_lr_finite_check_with in Htyped.
 apply cfg_lr_input_indexed_bound_refines in Htyped.
 eapply cfg_coherent_input_maximal_bound;
 [exact Htyped|exact Hr|exact Hs|exact Hu|exact Hresource|exact Htrace|exact Hmaximal].
Qed.

Theorem memory_coherent_finite_maximal_bound input theta rho certificate bound file actualSigned actualUnsigned memory
 delivered departure labels events after finish :
 let beginning:=memory_finite_initial input file actualSigned actualUnsigned memory in
 memory_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(fst(memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed(fst(memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(fst(memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd(memory_input_region input)) memory ->
 machine_coherent_resource (MemoryPipelineRound.memory_pipeline_prepare (memory_finite_program input) (memory_finite_model input))
 theta rho departure (fst beginning) (snd beginning) (round_core_model_request_size(memory_finite_model input)) delivered ->
 memory_lr_coherent_observed (memory_lr_finite_problem input) theta rho departure beginning (lr_service_initial theta) labels events after finish ->
 memory_coherent_finite_maximal (memory_lr_finite_problem input) theta rho departure after finish ->
 memory_finished_at (memory_finite_program input) after /\ lr_service_clock finish<=bound.
Proof.
 cbn zeta; intros Hcheck Hr Hs Hu Hm Hresource Htrace Hmaximal.
 destruct (memory_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [values [project [dimensions [Htyped ->]]]]].
 unfold memory_lr_finite_check_with in Htyped.
 apply memory_lr_input_indexed_refines in Htyped.
 eapply memory_coherent_input_maximal_bound;
 [exact Htyped|exact Hr|exact Hs|exact Hu|exact Hm|exact Hresource|exact Htrace|exact Hmaximal].
Qed.

From WcetProof Require Import MachineLRInfinite.
Theorem cfg_coherent_finite_no_infinite input theta rho certificate bound file actualSigned actualUnsigned departure states services :
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 states 0%nat=cfg_finite_initial input file actualSigned actualUnsigned ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed(cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(cfg_input_region input)) actualUnsigned ->
 ~machine_lr_coherent_infinite (CfgRound.cfg_prepare (order_code_image(cfg_input_code input)) (cfg_finite_model input))
 (fun state=>order_code_image(cfg_input_code input) (order_pc state)<>None) theta rho departure states services.
Proof.
 intros Hcheck Hstart Hr Hs Hu.
 destruct (cfg_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [project [dimensions [Htyped _]]]].
 unfold cfg_lr_finite_check_with in Htyped.
 apply cfg_lr_input_indexed_bound_refines in Htyped.
 eapply cfg_coherent_input_no_infinite; [exact Htyped|exact Hstart|exact Hr|exact Hs|exact Hu].
Qed.
Theorem memory_coherent_finite_no_infinite input theta rho certificate bound file actualSigned actualUnsigned memory departure states services :
 memory_lr_check_finite input theta rho certificate=Some bound ->
 states 0%nat=memory_finite_initial input file actualSigned actualUnsigned memory ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(fst(memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed(fst(memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(fst(memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd(memory_input_region input)) memory ->
 ~machine_lr_coherent_infinite (MemoryPipelineRound.memory_pipeline_prepare (memory_finite_program input) (memory_finite_model input))
 (fun state=>AssemblyMemoryCFG.memory_cfg_image (memory_finite_program input) (order_pc(fst state))<>None) theta rho departure states services.
Proof.
 intros Hcheck Hstart Hr Hs Hu Hm.
 destruct (memory_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [values [project [dimensions [Htyped _]]]]].
 unfold memory_lr_finite_check_with in Htyped.
 apply memory_lr_input_indexed_refines in Htyped.
 eapply memory_coherent_input_no_infinite; [exact Htyped|exact Hstart|exact Hr|exact Hs|exact Hu|exact Hm].
Qed.

Print Assumptions cfg_coherent_finite_maximal_bound.

Print Assumptions memory_coherent_finite_maximal_bound.

Print Assumptions cfg_coherent_finite_no_infinite.

Print Assumptions memory_coherent_finite_no_infinite.
