(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Full independently bound file-to-WCET witnesses. The decimal serializer is
   fixture construction only; acceptance parses all three supplied strings. *)
From Stdlib Require Import List String DecimalString ZArith QArith.
From WcetProof Require Import Wire NumericInputWire MachineProgram LocalMachineProgram
  CollectingInvariant CollectingCertificate CollectingFiniteCertificate CollectingCertificateTests
  CollectingInputWire CollectingCertificateWire CollectingIndexed CollectingEmpty
  CollectingBudget CollectingByteConsumer.
Import ListNotations.
Local Open Scope Q_scope.

Definition cbt_tokens_bytes (tokens : list Z) :=
  fold_right (fun value rest => String.append
    (DecimalString.NilZero.string_of_int (Z.to_int value)) (String.append " "%string rest)) ""%string tokens.
Definition cbt_program := "57435050 1 0 1 4 1 0 1 7"%string.
Definition cbt_model := "57435052 1 1 2 3 2 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0"%string.
Definition cbt_input := CollectingIndependentInput collecting_test_finite_program
  collecting_test_finite_parameters collecting_test_finite_registers.
Definition cbt_packet certificate := CollectingCertificatePacket
  (collecting_program_tokens collecting_test_finite_program)
  (collecting_model_tokens collecting_test_finite_parameters collecting_test_finite_registers) certificate.
Definition cbt_certificate := Eval vm_compute in
  cbt_tokens_bytes (collecting_certificate_tokens (cbt_packet collecting_test_finite_certificate)).
Definition cbt_fractional := Eval vm_compute in
  cbt_tokens_bytes (collecting_certificate_tokens (cbt_packet collecting_test_finite_fractional_certificate)).
Definition cbt_limits := CollectingLimits 100000 100000.

Example cbt_input_decodes : collecting_decode_inputs cbt_program cbt_model = NumericInputDecoded cbt_input.
Proof. vm_compute; reflexivity. Qed.
Example cbt_serialized_packet_decodes :
  collecting_decode_certificate cbt_certificate = NumericInputDecoded (cbt_packet collecting_test_finite_certificate).
Proof. vm_compute; reflexivity. Qed.
Example cbt_program_and_model_binding_matches :
  collecting_packet_bound cbt_program cbt_model (cbt_packet collecting_test_finite_certificate) = true.
Proof. vm_compute; reflexivity. Qed.
Example cbt_complete_byte_path_accepts :
  collecting_check_bytes cbt_limits cbt_program cbt_model cbt_certificate = CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.
Example cbt_complete_byte_path_fractional_dual_accepts :
  collecting_check_bytes cbt_limits cbt_program cbt_model cbt_fractional = CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.
Example cbt_complete_byte_path_keeps_work_statistics :
  collecting_indexed_annotation_visits
    (snd (collecting_check_bytes_with_work cbt_limits cbt_program cbt_model cbt_certificate)) = 10%nat.
Proof. vm_compute; reflexivity. Qed.
Example cbt_bound_applies_to_independently_decoded_input : collecting_input_execution_bound cbt_input 6.
Proof.
  destruct (collecting_bytes_accepted_sound _ _ _ _ _ cbt_complete_byte_path_accepts)
    as [input [packet [Hinput [_ [_ [_ [_ Hsound]]]]]]].
  rewrite cbt_input_decodes in Hinput; inversion Hinput; subst input; exact Hsound.
Qed.
Example cbt_changed_instruction_invalidates_binding :
  collecting_check_bytes cbt_limits "57435050 1 0 1 4 1 0 1 8"%string cbt_model cbt_certificate = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example cbt_changed_capacity_invalidates_binding :
  collecting_check_bytes cbt_limits cbt_program
    "57435052 1 1 4 3 2 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0"%string cbt_certificate = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example cbt_trailing_certificate_token_invalid :
  collecting_check_bytes cbt_limits cbt_program cbt_model (String.append cbt_certificate " 99"%string) = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example cbt_trailing_program_token_invalid :
  collecting_check_bytes cbt_limits (String.append cbt_program " 99"%string) cbt_model cbt_certificate = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example cbt_bad_certificate_magic_invalid :
  collecting_check_bytes cbt_limits cbt_program cbt_model "57434344 3 1"%string = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example cbt_nonnumeric_certificate_invalid :
  collecting_check_bytes cbt_limits cbt_program cbt_model "57434343 3 1 bad"%string = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example cbt_old_certificate_version_unknown :
  collecting_check_bytes cbt_limits cbt_program cbt_model "57434343 2 1"%string = CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.
Example cbt_different_certificate_profile_unknown :
  collecting_check_bytes cbt_limits cbt_program cbt_model "57434343 3 2"%string = CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.
Example cbt_malformed_program_precedes_unknown_certificate :
  collecting_check_bytes cbt_limits "malformed"%string cbt_model "57434343 2 1"%string = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example cbt_exhausted_byte_budget_unknown :
  collecting_check_bytes (CollectingLimits 0 100000) cbt_program cbt_model cbt_certificate = CollectingUnknown.
Proof. reflexivity. Qed.
Example cbt_exhausted_work_budget_unknown :
  collecting_check_bytes (CollectingLimits 100000 0) cbt_program cbt_model cbt_certificate = CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.
Example cbt_exhausted_work_budget_does_not_visit_annotations :
  collecting_check_bytes_with_work (CollectingLimits 100000 0) cbt_program cbt_model cbt_certificate =
    (CollectingUnknown,collecting_indexed_zero_work).
Proof. vm_compute; reflexivity. Qed.
Example cbt_whitespace_does_not_change_token_binding :
  collecting_check_bytes cbt_limits (String.append "  "%string cbt_program)
    (String.append cbt_model "  "%string) cbt_certificate = CollectingAccepted 6.
Proof. vm_compute; reflexivity. Qed.

Definition cbt_empty_program := "57435050 1 0 0"%string.
Definition cbt_empty_input := CollectingIndependentInput (MachineProgram 0 [])
  collecting_test_finite_parameters collecting_test_finite_registers.
Definition cbt_empty_packet := CollectingCertificatePacket [57435050;1;0;0]%Z
  (collecting_model_tokens collecting_test_finite_parameters collecting_test_finite_registers)
  collecting_empty_certificate.
Definition cbt_empty_bytes := Eval vm_compute in cbt_tokens_bytes (collecting_certificate_tokens cbt_empty_packet).
Example cbt_empty_program_accepts_zero :
  collecting_check_bytes cbt_limits cbt_empty_program cbt_model cbt_empty_bytes = CollectingAccepted 0.
Proof. vm_compute; reflexivity. Qed.
Example cbt_empty_program_needs_zero_local_obligations :
  collecting_check_bytes_with_work (CollectingLimits 100000 0) cbt_empty_program cbt_model cbt_empty_bytes =
    (CollectingAccepted 0,collecting_indexed_zero_work).
Proof. vm_compute; reflexivity. Qed.
Example cbt_empty_execution_sound : collecting_input_execution_bound cbt_empty_input 0.
Proof.
  destruct (collecting_bytes_accepted_sound _ _ _ _ _ cbt_empty_program_accepts_zero)
    as [input [packet [Hinput [_ [_ [_ [_ Hsound]]]]]]].
  assert (Hdecoded : collecting_decode_inputs cbt_empty_program cbt_model = NumericInputDecoded cbt_empty_input)
    by (vm_compute; reflexivity).
  rewrite Hdecoded in Hinput; inversion Hinput; subst input; exact Hsound.
Qed.
Example cbt_nonempty_certificate_cannot_certify_empty_program :
  collecting_check_bytes cbt_limits cbt_empty_program cbt_model cbt_certificate = CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.

Definition cbt_oversized_metadata := CollectingFiniteCertificate 0 [] [] []
  (Count.CountGraph 1000 1000 [] []) (Count.CountWitness [] [])
  (Flow.FlowGraph 1000 0 0 []) (Flow.FlowWitness [] [] [] [] [] 0) [].
Definition cbt_oversized_bytes := Eval vm_compute in
  cbt_tokens_bytes (collecting_certificate_tokens (cbt_packet cbt_oversized_metadata)).
Example cbt_large_declared_metadata_stops_before_arrays :
  collecting_check_bytes_with_work (CollectingLimits 100000 1000) cbt_program cbt_model cbt_oversized_bytes =
    (CollectingUnknown,collecting_indexed_zero_work).
Proof. vm_compute; reflexivity. Qed.

Print Assumptions cbt_bound_applies_to_independently_decoded_input.
Print Assumptions cbt_empty_execution_sound.
