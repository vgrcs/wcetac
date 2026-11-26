(* SPDX-License-Identifier: BSD-3-Clause
   Source termination for the explicit single-client local blocking resource. *)
From Stdlib Require Import QArith.
From WcetProof Require Import CfgSourceSoundness CfgFiniteExistence CfgAssemblyCheck CfgAssemblyInput
 CfgFiniteCertificate NumericInputWire CfgDiagnostic CfgComponentResult CfgInputWire CfgLocalTiming
 CfgServiceRealization CfgMaximalExecution LocalRoundTiming MachineInstructions CollectingFinite
 AssemblyOrderValues AssemblyOrderImage LocalMachineProgram CfgInputBound CfgBoundComposition
 CfgInputAdmission CfgFetchAddresses.

From WcetProof Require Import LocalBlockingService CfgBlockingService CfgSourceTermination.

Definition cfg_blocking_maximal program parameters delay state clock :=
 ~exists label events after finish,
   cfg_blocking_update program parameters delay state clock label events after finish.

Theorem cfg_blocking_maximal_equivalent program parameters delay state clock :
 (0<=delay)%Q ->
 (cfg_finite_maximal program parameters delay state clock <->
  cfg_blocking_maximal program parameters delay state clock).
Proof.
 intro Hd; split.
 - intros Hmax [label [events [after [finish Hstep]]]].
   apply Hmax; exists label,events,after,finish; exact (proj1 Hstep).
 - intros Hmax [label [events [after [finish Hstep]]]].
   apply Hmax; exists label,events,after,(blocking_round_finish delay clock label).
   eapply cfg_blocking_update_retime; eauto.
Qed.

Theorem cfg_source_blocking_terminates_within_bound limits source model input certificate bound file actualSigned actualUnsigned
 start :
 cfg_source_diagnostic_bytes limits source model certificate=CfgAccepted bound ->
 cfg_source_decode_inputs source model=NumericInputDecoded input ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 (0 <= local_machine_delay (cfg_input_parameters input))%Q ->
 exists labels events after finish,
 cfg_blocking_trace (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned)
 start labels events after finish /\
 cfg_finite_maximal (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) after finish /\
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Haccepted Hdecoded Hr Hs Hu Hd.
 pose proof (blocking_pending_service
   (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
   (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned) start)
   (local_machine_delay (cfg_input_parameters input)) Hd) as Hservice.
 destruct (cfg_source_terminates_within_bound _ _ _ _ _ _ _ _ _ _ _
   Haccepted Hdecoded Hr Hs Hu Hservice)
   as [labels [events [after [oldFinish [Htrace [Hmax [Hexit Hbound]]]]]]].
 destruct (cfg_running_trace_blocking_retime _ _ _ _ _ _ _ _ _ Hd Htrace start)
   as [finish Hblocking].
 assert (Hmaximal:cfg_finite_maximal (order_code_image (cfg_input_code input))
   (cfg_finite_model input) (local_machine_delay (cfg_input_parameters input)) after finish).
 { eapply cfg_finished_has_no_running_successor; exact Hexit. }
 exists labels,events,after,finish; split; [exact Hblocking|].
 split; [exact Hmaximal|].
 eapply cfg_source_maximal_bound; try eassumption.
 eapply cfg_blocking_trace_sound; exact Hblocking.
Qed.
Print Assumptions cfg_source_blocking_terminates_within_bound.

Theorem cfg_source_blocking_maximal_bound limits source model input certificate bound file actualSigned actualUnsigned
 start labels events after finish :
 cfg_source_diagnostic_bytes limits source model certificate=CfgAccepted bound ->
 cfg_source_decode_inputs source model=NumericInputDecoded input ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 (0 <= local_machine_delay (cfg_input_parameters input))%Q ->
 cfg_blocking_trace (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned)
 start labels events after finish ->
 cfg_blocking_maximal (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) after finish ->
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Haccepted Hdecoded Hr Hs Hu Hd Htrace HblockingMaximal.
 pose proof (proj2 (cfg_blocking_maximal_equivalent _ _ _ _ _ Hd) HblockingMaximal) as Hmaximal.
 eapply cfg_source_maximal_bound; try eassumption.
 - apply blocking_pending_service; exact Hd.
 - eapply cfg_blocking_trace_sound; exact Htrace.
Qed.

Theorem cfg_source_blocking_no_infinite limits source model input certificate bound file actualSigned actualUnsigned states clocks labels events :
 cfg_source_diagnostic_bytes limits source model certificate=CfgAccepted bound ->
 cfg_source_decode_inputs source model=NumericInputDecoded input ->
 states 0%nat=cfg_finite_initial input file actualSigned actualUnsigned ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 (0 <= local_machine_delay (cfg_input_parameters input))%Q ->
 ~(forall n,cfg_blocking_update (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Haccepted Hdecoded Hinitial Hr Hs Hu Hd Hrun.
 eapply cfg_source_no_infinite; try eassumption.
 - apply blocking_pending_service; exact Hd.
 - intro n; exact (proj1 (Hrun n)).
Qed.
