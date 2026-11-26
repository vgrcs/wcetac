(* SPDX-License-Identifier: BSD-3-Clause
   The existing executable finite checker, applied to operational RR executions.
   No pending-service or global-history resource premise is assumed.
   Certificate parsing and all boolean checks are unchanged. *)
From Stdlib Require Import List Bool QArith Sorting.Permutation.
From WcetProof Require Import Flow CfgFiniteCertificate MemoryPipelineFinite CfgLRFinite
 CfgLRIndexed MemoryLRIndexed MachineInstructions MachineRoundCore AssemblyValueSemantics
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderImage CollectingFinite WordMemoryFinite
 CfgInputAdmission CfgMaximalExecution MemoryPipelineInput MemoryPipelineClosure MemoryPipelineMaximal
 RoundRobinResource RoundRobinMachineService MachineRoundRobin LRSemantics
 CfgRoundRobinProgress CfgRoundRobinMaximal CfgRoundRobinInputBound.
Local Open Scope Q_scope.
Theorem cfg_rr_finite_maximal_bound input units others target population certificate bound file actualSigned actualUnsigned
 labels events after resource :
 let beginning:=cfg_finite_initial input file actualSigned actualUnsigned in
 cfg_lr_check_finite input (rr_machine_theta population) (rr_machine_rho population) certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed(cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(cfg_input_region input)) actualUnsigned ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size(cfg_finite_model input)=rr_qnat units ->
 cfg_rr_trace (cfg_finite_problem input) units others target beginning (rr_machine_initial population) labels events after resource ->
 cfg_rr_finite_maximal (cfg_finite_problem input) units others target after resource ->
 cfg_finished_at (order_code_image(cfg_input_code input)) (cfg_input_exit input) after /\ rr_qnat(rr_machine_now resource)<=bound.
Proof.
 cbn zeta; intros Hcheck Hr Hs Hu Hpositive Hnd Hin Hsize Htrace Hmaximal.
 destruct (cfg_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [project [dimensions [Htyped ->]]]].
 unfold cfg_lr_finite_check_with in Htyped.
 apply cfg_lr_input_indexed_bound_refines in Htyped.
 eapply cfg_rr_input_maximal_bound;
 [exact Htyped|exact Hr|exact Hs|exact Hu|exact Hpositive|exact Hnd|exact Hin|exact Hsize|exact Htrace|exact Hmaximal].
Qed.

Theorem memory_rr_finite_maximal_bound input units others target population certificate bound file actualSigned actualUnsigned memory
 labels events after resource :
 let beginning:=memory_finite_initial input file actualSigned actualUnsigned memory in
 memory_lr_check_finite input (rr_machine_theta population) (rr_machine_rho population) certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(fst(memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed(fst(memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(fst(memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd(memory_input_region input)) memory ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size(memory_finite_model input)=rr_qnat units ->
 memory_rr_trace (memory_lr_finite_problem input) units others target beginning (rr_machine_initial population) labels events after resource ->
 memory_rr_finite_maximal (memory_lr_finite_problem input) units others target after resource ->
 memory_finished_at (memory_finite_program input) after /\ rr_qnat(rr_machine_now resource)<=bound.
Proof.
 cbn zeta; intros Hcheck Hr Hs Hu Hm Hpositive Hnd Hin Hsize Htrace Hmaximal.
 destruct (memory_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [values [project [dimensions [Htyped ->]]]]].
 unfold memory_lr_finite_check_with in Htyped.
 apply memory_lr_input_indexed_refines in Htyped.
 eapply memory_rr_input_maximal_bound;
 [exact Htyped|exact Hr|exact Hs|exact Hu|exact Hm|exact Hpositive|exact Hnd|exact Hin|exact Hsize|exact Htrace|exact Hmaximal].
Qed.

From WcetProof Require Import MachineLRInfinite.
Theorem cfg_rr_finite_no_infinite input units others target population certificate bound file actualSigned actualUnsigned states resources :
 cfg_lr_check_finite input (rr_machine_theta population) (rr_machine_rho population) certificate=Some bound ->
 states 0%nat=cfg_finite_initial input file actualSigned actualUnsigned ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed(cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(cfg_input_region input)) actualUnsigned ->
 resources 0%nat=rr_machine_initial population ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size(cfg_finite_model input)=rr_qnat units ->
 ~machine_rr_infinite (CfgRound.cfg_prepare (order_code_image(cfg_input_code input)) (cfg_finite_model input))
 (fun state=>order_code_image(cfg_input_code input) (order_pc state)<>None) units others target states resources.
Proof.
 intros Hcheck Hstart Hr Hs Hu Hresource Hpositive Hnd Hin Hsize.
 destruct (cfg_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [project [dimensions [Htyped _]]]].
 unfold cfg_lr_finite_check_with in Htyped.
 apply cfg_lr_input_indexed_bound_refines in Htyped.
 eapply cfg_rr_input_no_infinite; [exact Htyped|exact Hstart|exact Hr|exact Hs|exact Hu|exact Hresource|exact Hpositive|exact Hnd|exact Hin|exact Hsize].
Qed.
Theorem memory_rr_finite_no_infinite input units others target population certificate bound file actualSigned actualUnsigned memory states resources :
 memory_lr_check_finite input (rr_machine_theta population) (rr_machine_rho population) certificate=Some bound ->
 states 0%nat=memory_finite_initial input file actualSigned actualUnsigned memory ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(fst(memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed(fst(memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(fst(memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd(memory_input_region input)) memory ->
 resources 0%nat=rr_machine_initial population ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size(memory_finite_model input)=rr_qnat units ->
 ~machine_rr_infinite (MemoryPipelineRound.memory_pipeline_prepare (memory_finite_program input) (memory_finite_model input))
 (fun state=>AssemblyMemoryCFG.memory_cfg_image (memory_finite_program input) (order_pc(fst state))<>None) units others target states resources.
Proof.
 intros Hcheck Hstart Hr Hs Hu Hm Hresource Hpositive Hnd Hin Hsize.
 destruct (memory_lr_finite_refines _ _ _ _ _ Hcheck) as [evidence [values [project [dimensions [Htyped _]]]]].
 unfold memory_lr_finite_check_with in Htyped.
 apply memory_lr_input_indexed_refines in Htyped.
 eapply memory_rr_input_no_infinite; [exact Htyped|exact Hstart|exact Hr|exact Hs|exact Hu|exact Hm|exact Hresource|exact Hpositive|exact Hnd|exact Hin|exact Hsize].
Qed.

