(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Transport witnesses. Decoding a record is distinct from accepting its
   semantic evidence. The empty record below is deliberately not an accepted
   execution certificate; it makes byte framing independently inspectable. *)
From Stdlib Require Import List String ZArith QArith.
From WcetProof Require Import Wire NumericInputWire RegisterIdentity Word32
  MachineRoundCore CollectingFinite CollectingInvariant CollectingCertificate
  CollectingFiniteCertificate CollectingCertificateWire CollectingCertificateTests Count Flow.
Import ListNotations.
Local Open Scope Z_scope.

Definition cw_empty_certificate := CollectingFiniteCertificate 0 [] [] []
  (CountGraph 0 0 [] []) (CountWitness [] [])
  (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [].
Definition cw_empty_packet := CollectingCertificatePacket [57435050;1;0;0]
  [57435052;1;4;3;2] cw_empty_certificate.
Definition cw_empty_bytes :=
  "57434343 3 1 4 57435050 1 0 0 5 57435052 1 4 3 2 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 1 0"%string.

Example cw_literal_byte_record_decodes :
  collecting_decode_certificate cw_empty_bytes = NumericInputDecoded cw_empty_packet.
Proof. vm_compute; reflexivity. Qed.
Example cw_empty_record_transport_roundtrip :
  collecting_decode_certificate_tokens (collecting_certificate_tokens cw_empty_packet) =
    NumericInputDecoded cw_empty_packet.
Proof. apply collecting_certificate_token_roundtrip; reflexivity. Qed.
Example cw_program_tokens_preserved :
  collecting_packet_program_tokens cw_empty_packet = [57435050;1;0;0].
Proof. reflexivity. Qed.
Example cw_model_tokens_preserved :
  collecting_packet_model_tokens cw_empty_packet = [57435052;1;4;3;2].
Proof. reflexivity. Qed.
Example cw_old_version_is_unsupported :
  collecting_decode_certificate "57434343 2 1"%string = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example cw_other_profile_is_unsupported :
  collecting_decode_certificate "57434343 3 2"%string = NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example cw_wrong_magic_is_invalid :
  collecting_decode_certificate "57434344 3 1"%string = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cw_short_header_is_invalid :
  collecting_decode_certificate "57434343 3"%string = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cw_noninteger_token_is_invalid :
  collecting_decode_certificate "57434343 3 1 1 x"%string = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cw_trailing_token_is_invalid :
  collecting_decode_certificate (String.append cw_empty_bytes " 99"%string) = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cw_negative_container_is_invalid :
  collecting_decode_certificate "57434343 3 1 -1"%string = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cw_oversized_container_is_invalid :
  collecting_decode_certificate "57434343 3 1 99999999999999999999999999999999999 0"%string = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cw_negative_reference_is_invalid : collecting_read_option_nat [-2] = None.
Proof. reflexivity. Qed.
Example cw_none_reference_is_literal : collecting_read_option_nat [-1;99] = Some (None,[99]).
Proof. reflexivity. Qed.
Example cw_zero_reference_is_literal : collecting_read_option_nat [0;99] = Some (Some 0%nat,[99]).
Proof. reflexivity. Qed.
Example cw_invalid_phase_is_invalid : collecting_read_phase [4] = None.
Proof. reflexivity. Qed.
Example cw_invalid_slot_is_invalid : collecting_read_slot [3] = None.
Proof. reflexivity. Qed.
Example cw_invalid_result_register_is_invalid : collecting_read_result [23;0;0] = None.
Proof. reflexivity. Qed.
Example cw_alias_result_is_preserved :
  collecting_read_result [22;-7;9;99] = Some ((SL,SignedInterval (-7) 9),[99]).
Proof. reflexivity. Qed.
Example cw_negative_cache_age_is_invalid : collecting_read_cache_entry [4;-1] = None.
Proof. reflexivity. Qed.
Example cw_negative_occurrence_is_invalid : collecting_read_task [-1;0;4;1;0;0;0] = None.
Proof. reflexivity. Qed.
Example cw_zero_rational_denominator_is_invalid : read_q [3;0] = None.
Proof. reflexivity. Qed.
Example cw_negative_rational_denominator_is_invalid : read_q [3;-2] = None.
Proof. reflexivity. Qed.
Example cw_unreduced_rational_is_exact : read_q [6;4;99] = Some ((6#4)%Q,[99]).
Proof. reflexivity. Qed.
Example cw_huge_semantic_integer_is_exact :
  collecting_read_interval [(-340282366920938463463374607431768211456);340282366920938463463374607431768211456] =
    Some (SignedInterval (-340282366920938463463374607431768211456) 340282366920938463463374607431768211456,[]).
Proof. reflexivity. Qed.

Definition cw_live_task := CollectingFiniteTask (InstructionOccurrence 17 64) 68 RoundEX
  [SignedInterval (-3) 7;SignedInterval 2 9] [(SL,SignedInterval 0 14)] [(64,0%nat);(32,2%nat)].
Definition cw_live_core := CollectingFiniteCore [SignedInterval (-8) 8] 72
  (CollectingFiniteSlots (CollectingFiniteActive cw_live_task)
    (CollectingFiniteReusable RoundOldDone) (CollectingFiniteReusable RoundReady))
  18 5 [(64,1%nat)].
Example cw_nonempty_pipeline_roundtrip :
  collecting_read_annotation (collecting_annotation_tokens (cw_live_core,(13#2)%Q) ++ [99]) =
    Some ((cw_live_core,(13#2)%Q),[99]).
Proof. apply collecting_read_annotation_literal. Qed.
Example cw_decoding_does_not_silently_admit_bad_register_lengths :
  collecting_finite_core_admitb 4 cw_live_core = false.
Proof. reflexivity. Qed.
Example cw_all_phases_roundtrip phase :
  collecting_read_phase (collecting_phase_tokens phase ++ [99]) = Some (phase,[99]).
Proof. apply collecting_read_phase_literal. Qed.
Example cw_all_register_constructors_roundtrip name interval :
  collecting_read_result (collecting_result_tokens (name,interval) ++ [99]) = Some ((name,interval),[99]).
Proof. apply collecting_read_result_literal. Qed.

Definition cw_valid_packet := CollectingCertificatePacket [57435050;1;0;1;4;1;0;1;7]
  [57435052;1;4;3;2] collecting_test_finite_certificate.
Definition cw_fractional_packet := CollectingCertificatePacket [57435050;1;0;1;4;1;0;1;7]
  [57435052;1;4;3;2] collecting_test_finite_fractional_certificate.
Example cw_valid_full_certificate_roundtrip :
  collecting_decode_certificate_tokens (collecting_certificate_tokens cw_valid_packet) = NumericInputDecoded cw_valid_packet.
Proof. apply collecting_certificate_token_roundtrip; reflexivity. Qed.
Example cw_fractional_full_certificate_roundtrip :
  collecting_decode_certificate_tokens (collecting_certificate_tokens cw_fractional_packet) = NumericInputDecoded cw_fractional_packet.
Proof. apply collecting_certificate_token_roundtrip; reflexivity. Qed.
Example cw_roundtrip_keeps_full_acceptance :
  match collecting_decode_certificate_tokens (collecting_certificate_tokens cw_valid_packet) with
  | NumericInputDecoded packet => collecting_check_finite collecting_test_finite_program
      collecting_test_finite_parameters collecting_test_finite_registers (collecting_packet_certificate packet)
  | _ => CollectingInvalidEvidence end = CollectingAccepted 6%Q.
Proof. rewrite cw_valid_full_certificate_roundtrip; exact collecting_frozen_finite_certificate_accepts. Qed.
