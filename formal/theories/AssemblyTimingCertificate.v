(* SPDX-License-Identifier: BSD-3-Clause
   Independently checked value/count evidence and collecting timing evidence
   refer to one kernel-derived program. No convergence or inference is trusted. *)
From Stdlib Require Import List ZArith Bool QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineProgram MachineRoundCore
 MachineProgramSequential LocalMachineProgram LocalMachineSequential
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderInvariant AssemblyOrderPotential AssemblyPolynomial AssemblyPolynomialPotential
 AssemblyTimingBridge PotentialCount CollectingFinite CollectingInputWire CollectingInvariant
 CollectingCertificate CollectingFiniteCertificate CollectingByteConsumer CollectingJoint
 CollectingAssemblyConsumer NumericInputWire.
Import ListNotations.
Definition timing_count_initial input := OrderValue
 (ValueState (machine_program_entry (collecting_input_program input))
   (collecting_finite_registers_meaning (collecting_input_registers input)) false)
 (Some false) (Some false).
Record timing_count_evidence := TimingCountEvidence {
 timing_count_rows : list order_value;
 timing_count_sites : list Z;
 timing_count_forms : polynomial_forms;
 timing_count_upper : Z
}.
Definition timing_count_check input evidence := polynomial_potential_check
 (timing_order_image (collecting_input_program input))
 (machine_program_exit (collecting_input_program input)) (timing_count_initial input)
 (timing_count_rows evidence) (timing_count_sites evidence)
 (timing_count_forms evidence) (timing_count_upper evidence).
Definition assembly_timing_check input counts timing :=
 if collecting_input_admitted input && timing_order_supported (collecting_input_program input)
 then if timing_count_check input counts
      then fst (collecting_check_input_with_work input timing)
      else CollectingInvalidEvidence
 else CollectingUnknown.
Lemma timing_count_initial_contains input registers :
 machine_registers_gamma (collecting_finite_registers_meaning (collecting_input_registers input)) registers ->
 order_gamma (timing_count_initial input) (timing_initial (collecting_input_program input) registers).
Proof. intro H; split; [split; [reflexivity|split; [reflexivity|intros k Hk; apply H]]|split; reflexivity]. Qed.
Theorem timing_count_covers_retirement input evidence registers retired final :
 timing_order_supported (collecting_input_program input)=true ->
 timing_count_check input evidence=true ->
 machine_registers_gamma (collecting_finite_registers_meaning (collecting_input_registers input)) registers ->
 machine_program_sequential_prefix (collecting_input_program input) registers retired final ->
 (0 <= timing_retired_count (collecting_input_program input) (timing_count_sites evidence) retired <=
   timing_count_upper evidence)%Z /\
 exists a, In a (timing_count_rows evidence) /\ forall k, (k<15)%nat ->
 interval_gamma (value_registers (order_value_core a) k) (final k).
Proof.
 intros Hsupport Hcheck Hregisters Hprefix.
 pose proof (timing_count_initial_contains _ _ Hregisters) as Hi.
 destruct (timing_sequential_counted_path _ _ _ _ (timing_count_sites evidence) Hsupport Hprefix)
   as [state [Hpath Hmatch]]. split.
 - eapply polynomial_potential_prefix_bound; [exact Hcheck|exact Hi|exact Hpath].
 - eapply timing_sequential_values; [exact Hsupport| |exact Hi|exact Hprefix].
   eapply polynomial_checked_values; exact Hcheck.
Qed.
Definition assembly_timing_joint_result input counts timing bound :=
 collecting_input_execution_bound input bound /\
 collecting_input_joint_result input timing bound /\
 forall registers labels after,
 machine_registers_gamma (collecting_finite_registers_meaning (collecting_input_registers input)) registers ->
 local_machine_path (collecting_input_program input) (collecting_input_parameters input)
   (local_machine_initial (collecting_input_program input) (collecting_input_parameters input) registers 0) labels after ->
 local_machine_maximal (collecting_input_program input) (collecting_input_parameters input) after ->
 (0 <= timing_retired_count (collecting_input_program input) (timing_count_sites counts)
   (length (machine_program_code (collecting_input_program input))) <= timing_count_upper counts)%Z /\
 exists a, In a (timing_count_rows counts) /\ forall k, (k<15)%nat ->
 interval_gamma (value_registers (order_value_core a) k) (round_core_registers (fst after) k).
Theorem assembly_timing_check_sound input counts timing bound :
 assembly_timing_check input counts timing=CollectingAccepted bound ->
 assembly_timing_joint_result input counts timing bound.
Proof.
 unfold assembly_timing_check.
 destruct (collecting_input_admitted input && timing_order_supported (collecting_input_program input)) eqn:Ha;
 [|discriminate]. apply andb_true_iff in Ha as [Hadmit Hsupported].
 destruct (timing_count_check input counts) eqn:Hcounts; [|discriminate]. intro Htiming.
 pose proof (collecting_check_input_joint_sound _ _ _ Hadmit Htiming) as Hjoint.
 split; [exact (collecting_check_input_sound _ _ _ Htiming)|]. split; [exact Hjoint|].
 intros registers labels after Hr Hp Hm.
 destruct (Hjoint _ _ _ Hr Hp Hm) as [_ [Hseq _]].
 eapply timing_count_covers_retirement; eauto.
Qed.
(* Verified assembly parsing/loading supplies the independent typed input.
   Count evidence is deliberately still typed: no new byte codec is claimed. *)
Definition assembly_timing_source_check source model counts timing :=
 match collecting_assembly_decode_inputs source model with
 | NumericInputDecoded input => assembly_timing_check input counts timing
 | NumericInputInvalid => CollectingInvalidEvidence
 | NumericInputUnsupported => CollectingUnknown end.
Theorem assembly_timing_source_sound source model counts timing bound :
 assembly_timing_source_check source model counts timing=CollectingAccepted bound ->
 exists input, collecting_assembly_input_meaning source model input /\
 assembly_timing_joint_result input counts timing bound.
Proof.
 unfold assembly_timing_source_check.
 destruct (collecting_assembly_decode_inputs source model) as [input| |] eqn:Hinput; try discriminate.
 intro H; exists input; split.
 - now apply collecting_assembly_decode_sound in Hinput as [Hinput _].
 - now apply assembly_timing_check_sound.
Qed.
