(* SPDX-License-Identifier: BSD-3-Clause
   Accepted finite evidence constructs a raw resource execution and bounds it. *)
From Stdlib Require Import List Bool QArith.
From WcetProof Require Import CfgLRResourceTermination CfgLRResourceFinite
 CfgLRResourceRefinement CfgLRFinite CfgLRIndexed CfgLRInputBound CfgLRBound
 CfgBoundComposition CfgFiniteCertificate CfgInputAdmission CfgFetchAddresses
 CfgMaximalExecution MachineInstructions CollectingFinite AssemblyOrderValues
 AssemblyOrderImage MachineLRCoherent MachineRoundCore LRSemantics.
Local Open Scope Q_scope.

Theorem cfg_resource_finite_exists_and_bounded input theta rho certificate bound
 file actualSigned actualUnsigned delivered departure :
 let beginning := cfg_finite_initial input file actualSigned actualUnsigned in
 0<=theta -> 0<rho ->
 cfg_lr_check_finite input theta rho certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning
   (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 machine_coherent_resource
   (CfgRound.cfg_prepare (order_code_image (cfg_input_code input)) (cfg_finite_model input))
   theta rho departure (fst beginning) (snd beginning)
   (round_core_model_request_size (cfg_finite_model input)) delivered ->
 exists labels events after finish,
 cfg_resource_trace (cfg_finite_problem input) rho departure beginning
   (lr_service_initial theta) labels events after finish /\
 cfg_resource_maximal (cfg_finite_problem input) rho departure after finish /\
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\
 lr_service_clock finish<=bound.
Proof.
 cbn zeta; intros Htheta Hrate Hcheck Hr Hs Hu Hresource.
 destruct (cfg_lr_finite_refines _ _ _ _ _ Hcheck)
   as [evidence [project [dimensions [Htyped Hbound]]]].
 unfold cfg_lr_finite_check_with in Htyped.
 apply cfg_lr_input_indexed_bound_refines in Htyped.
 unfold cfg_lr_input_bound_check in Htyped; rewrite !andb_true_iff in Htyped.
 destruct Htyped as [[[Hsupport Hregisters] Hinitial] Hcomponents].
 unfold cfg_lr_bound_components_check in Hcomponents; rewrite andb_true_iff in Hcomponents.
 destruct Hcomponents as [Hparameters Hcomponents].
 destruct (cfg_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcomponents)
   as [_ [_ [Hcount _]]].
 destruct (cfg_resource_initialized_finite_terminal (cfg_finite_problem input) theta rho (cfg_finite_model input) file (cfg_value_pc (cfg_input_region input)) (cfg_value_zero (cfg_input_region input)) actualSigned actualUnsigned delivered departure _ _ _ _ _ _ _ _
   Htheta Hrate (cfg_code_supported_sound _ Hsupport) Hresource Hcount
   (cfg_input_count_initial_contains _ _ _ _ _ _ _ _ _ Hinitial Hr Hs Hu))
   as [labels [events [after [finish [Htrace [Habsent Hmaximal]]]]]].
 exists labels,events,after,finish; split; [exact Htrace|].
 split; [exact Hmaximal|].
 eapply cfg_resource_finite_maximal_bound; eassumption.
Qed.
Print Assumptions cfg_resource_finite_exists_and_bounded.
