(* SPDX-License-Identifier: BSD-3-Clause
   Adapter to the unchanged finite consumer: raw resource execution is enough. *)
From Stdlib Require Import List Bool QArith.
From WcetProof Require Import CfgLRResourceRefinement CfgLRCoherentFinite MachineResourceTrace.
From WcetProof Require Import Flow CfgFiniteCertificate MemoryPipelineFinite CfgLRFinite
 CfgLRIndexed MemoryLRIndexed MachineInstructions MachineRoundCore AssemblyValueSemantics
 AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderImage CollectingFinite WordMemoryFinite
 CfgInputAdmission CfgMaximalExecution MemoryPipelineInput MemoryPipelineClosure MemoryPipelineMaximal
 MachineLRCoherent MachineLRCoherentObserved LRSemantics CfgLRCoherentProgress
 CfgLRCoherentMaximal CfgLRCoherentInputBound.
Local Open Scope Q_scope.
Import ListNotations.
Definition cfg_resource_maximal p rho departure state service :=
 ~exists label events after finish,cfg_resource_trace p rho departure state service [label] events after finish.

Theorem cfg_resource_maximal_coherent p theta rho departure state service :
 cfg_resource_maximal p rho departure state service ->
 cfg_coherent_finite_maximal p theta rho departure state service.
Proof.
 intros Hmax [label [events [after [finish Htrace]]]].
 apply Hmax; exists label,events,after,finish.
 eapply machine_coherent_trace_erases; exact Htrace.
Qed.

Theorem cfg_resource_finite_maximal_bound input theta rho certificate bound file actualSigned actualUnsigned
 delivered departure labels events after finish :
 let beginning:=cfg_finite_initial input file actualSigned actualUnsigned in
 0<=theta -> 0<rho ->
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers(cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed(cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned(cfg_input_region input)) actualUnsigned ->
 machine_coherent_resource (CfgRound.cfg_prepare (order_code_image(cfg_input_code input)) (cfg_finite_model input))
 theta rho departure (fst beginning) (snd beginning) (round_core_model_request_size(cfg_finite_model input)) delivered ->
 cfg_resource_trace (cfg_finite_problem input) rho departure beginning (lr_service_initial theta) labels events after finish ->
 cfg_resource_maximal (cfg_finite_problem input) rho departure after finish ->
 cfg_finished_at (order_code_image(cfg_input_code input)) (cfg_input_exit input) after /\ lr_service_clock finish<=bound.
Proof.
 cbn zeta; intros Ht Hrate Hcheck Hr Hs Hu Hresource Htrace Hmaximal.
 eapply cfg_coherent_finite_maximal_bound;
 [exact Hcheck|exact Hr|exact Hs|exact Hu|exact Hresource| |].
 - eapply cfg_resource_trace_coherent; eauto.
 - eapply cfg_resource_maximal_coherent; exact Hmaximal.
Qed.
Print Assumptions cfg_resource_maximal_coherent.
Print Assumptions cfg_resource_finite_maximal_bound.
