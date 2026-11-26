(* SPDX-License-Identifier: BSD-3-Clause
   Source acceptance constructs a finite maximal run using checked retirements. *)
From Stdlib Require Import QArith.
From WcetProof Require Import CfgSourceSoundness CfgFiniteExistence CfgAssemblyCheck CfgAssemblyInput
 CfgFiniteCertificate NumericInputWire CfgDiagnostic CfgComponentResult CfgInputWire CfgLocalTiming
 CfgServiceRealization CfgMaximalExecution LocalRoundTiming MachineInstructions CollectingFinite
 AssemblyOrderValues AssemblyOrderImage LocalMachineProgram CfgInputBound CfgBoundComposition
 CfgInputAdmission CfgFetchAddresses.

Theorem cfg_source_terminates_within_bound limits source model input certificate bound file actualSigned actualUnsigned
 start departure :
 cfg_source_diagnostic_bytes limits source model certificate=CfgAccepted bound ->
 cfg_source_decode_inputs source model=NumericInputDecoded input ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned) start)
 departure (local_machine_delay (cfg_input_parameters input)) ->
 exists labels events after finish,
 cfg_running_trace (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned)
 start labels events after finish /\
 cfg_finite_maximal (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) after finish /\
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Haccepted Hdecoded Hr Hs Hu Hservice.
 destruct (cfg_source_accepted_refines _ _ _ _ _ Haccepted)
   as [decoded [packet [Hi [Hp [Hmeaning [Hbinding Hcheck]]]]]].
 rewrite Hdecoded in Hi; inversion Hi; subst decoded.
 destruct (cfg_finite_accepted_refines _ _ _ Hcheck) as [_ [Htyped _]].
 unfold cfg_finite_typed_check in Htyped.
 destruct (cfg_input_bound_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Htyped)
   as [Hsupport [Hinitial Hcomponents]].
 destruct (cfg_bound_components_checked _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hcomponents)
   as [_ [_ [Hcount _]]].
 destruct (cfg_initialized_finite_terminal _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
   (cfg_code_supported_sound _ Hsupport) Hservice Hcount
   (cfg_input_count_initial_contains _ _ _ _ _ _ _ _ _ Hinitial Hr Hs Hu))
   as [labels [events [after [finish [Htrace Hmaximal]]]]].
 exists labels,events,after,finish; split; [exact Htrace|].
 split; [exact Hmaximal|].
 eapply cfg_source_maximal_bound; eassumption.
Qed.
