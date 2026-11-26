(* SPDX-License-Identifier: BSD-3-Clause
   Public local source acceptance: immutable fixpoint validation composes
   with independent count/progress evidence and timing/LP validation. *)
From Stdlib Require Import QArith.
From WcetProof Require Import CfgAssemblyCheck CfgAssemblyInput CfgFiniteCertificate
 NumericInputWire CfgDiagnostic CfgComponentResult CfgInputWire CfgLocalTiming CfgServiceRealization
 CfgMaximalExecution LocalRoundTiming MachineInstructions CollectingFinite
 AssemblyOrderValues AssemblyOrderImage LocalMachineProgram.

Theorem cfg_source_maximal_bound limits source model input certificate bound file actualSigned actualUnsigned
 start departure labels events after finish :
 cfg_source_diagnostic_bytes limits source model certificate=CfgAccepted bound ->
 cfg_source_decode_inputs source model=NumericInputDecoded input ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned) start)
 departure (local_machine_delay (cfg_input_parameters input)) ->
 cfg_running_trace (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned)
 start labels events after finish ->
 cfg_finite_maximal (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) after finish ->
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Haccepted Hdecoded.
 destruct (cfg_source_accepted_refines _ _ _ _ _ Haccepted)
   as [decoded [packet [Hi [Hp [Hmeaning [Hbinding Hcheck]]]]]].
 rewrite Hdecoded in Hi; inversion Hi; subst decoded.
 exact (cfg_finite_maximal_bound _ _ _ _ _ _ _ _ _ _ _ _ Hcheck).
Qed.

Theorem cfg_source_no_infinite limits source model input certificate bound file actualSigned actualUnsigned states clocks labels events departure :
 cfg_source_diagnostic_bytes limits source model certificate=CfgAccepted bound ->
 cfg_source_decode_inputs source model=NumericInputDecoded input ->
 states 0%nat=cfg_finite_initial input file actualSigned actualUnsigned ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states 0%nat) (clocks 0%nat))
 departure (local_machine_delay (cfg_input_parameters input)) ->
 ~(forall n,cfg_running_update (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Haccepted Hdecoded.
 destruct (cfg_source_accepted_refines _ _ _ _ _ Haccepted)
   as [decoded [packet [Hi [Hp [Hmeaning [Hbinding Hcheck]]]]]].
 rewrite Hdecoded in Hi; inversion Hi; subst decoded.
 exact (cfg_finite_no_infinite _ _ _ _ _ _ _ _ _ _ _ Hcheck).
Qed.

(* Source meaning is sequential correspondence, not a constructed pipeline run. *)
Theorem cfg_source_accepted_steps limits source model input certificate bound :
 cfg_source_diagnostic_bytes limits source model certificate=CfgAccepted bound ->
 cfg_source_decode_inputs source model=NumericInputDecoded input ->
 exists statements, AssemblySourceCorrespondence.source_document_meaning source statements /\
 (forall s t, AssemblyOrderSourceMeaning.order_source_step statements s t <->
 AssemblyOrderSemantics.order_step (order_code_image (cfg_input_code input)) s t) /\
 order_code_image (cfg_input_code input) (cfg_input_exit input)=None.
Proof.
 intros Haccepted Hdecoded.
 destruct (cfg_source_accepted_refines _ _ _ _ _ Haccepted)
   as [decoded [packet [Hi [Hp [Hmeaning [Hbinding Hcheck]]]]]].
 rewrite Hdecoded in Hi; inversion Hi; subst decoded.
 exact (cfg_source_meaning_steps _ _ Hmeaning).
Qed.
