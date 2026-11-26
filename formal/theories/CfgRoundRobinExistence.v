(* SPDX-License-Identifier: BSD-3-Clause
   Accepted finite evidence constructs an operational RR execution and bounds it. *)
From Stdlib Require Import List Bool QArith.
From WcetProof Require Import CfgRoundRobinTermination CfgRoundRobinFinite
 CfgRoundRobinProgress CfgRoundRobinMaximal RoundRobinResource RoundRobinMachineService CfgLRFinite CfgLRIndexed CfgLRInputBound CfgLRBound
 CfgBoundComposition CfgFiniteCertificate CfgInputAdmission CfgFetchAddresses
 CfgMaximalExecution MachineInstructions CollectingFinite AssemblyOrderValues
 AssemblyOrderImage MachineRoundCore LRSemantics.
Local Open Scope Q_scope.

Theorem cfg_rr_finite_exists_and_bounded input units others target population certificate bound
 file actualSigned actualUnsigned :
 let beginning := cfg_finite_initial input file actualSigned actualUnsigned in
 cfg_lr_check_finite input (rr_machine_theta population) (rr_machine_rho population) certificate=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning
   (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (cfg_finite_model input)=rr_qnat units ->
 exists labels events after finish,
 cfg_rr_trace (cfg_finite_problem input) units others target beginning
   (rr_machine_initial population) labels events after finish /\
 cfg_rr_finite_maximal (cfg_finite_problem input) units others target after finish /\
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\
 rr_qnat (rr_machine_now finish)<=bound.
Proof.
 cbn zeta; intros Hcheck Hr Hs Hu Hpositive Hnd Hin Hsize.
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
 destruct (cfg_rr_initialized_finite_terminal (cfg_finite_problem input) units others target population (cfg_finite_model input) file (cfg_value_pc (cfg_input_region input)) (cfg_value_zero (cfg_input_region input)) actualSigned actualUnsigned _ _ _ _ _ _ _ _
   Hpositive Hnd Hin Hsize (cfg_code_supported_sound _ Hsupport) Hcount
   (cfg_input_count_initial_contains _ _ _ _ _ _ _ _ _ Hinitial Hr Hs Hu))
   as [labels [events [after [finish [Htrace [Habsent Hmaximal]]]]]].
 exists labels,events,after,finish; split; [exact Htrace|].
 split; [exact Hmaximal|].
 eapply cfg_rr_finite_maximal_bound; eassumption.
Qed.
Print Assumptions cfg_rr_finite_exists_and_bounded.
