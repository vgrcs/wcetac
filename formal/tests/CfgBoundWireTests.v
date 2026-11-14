(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import NumericInputWire CfgBoundWire CfgCertificateWireTests.
Import ListNotations.
Local Open Scope Z_scope.
Definition cfg_bound_fixture := CfgBoundPacket [1;2] [3] cfg_wire_fixture.
Example cfg_bound_packet_roundtrip : cfg_decode_packet_tokens (cfg_packet_tokens cfg_bound_fixture)=NumericInputDecoded cfg_bound_fixture.
Proof. apply cfg_packet_roundtrip. Qed.
Example cfg_bound_exact : cfg_packet_bound "1 2"%string "3"%string cfg_bound_fixture=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_bound_whitespace : cfg_packet_bound " 1   2 "%string "3 "%string cfg_bound_fixture=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_bound_wrong_program : cfg_packet_bound "1 4"%string "3"%string cfg_bound_fixture=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_bound_wrong_model : cfg_packet_bound "1 2"%string "4"%string cfg_bound_fixture=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_bound_malformed_input : cfg_packet_bound "bad"%string "3"%string cfg_bound_fixture=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_bound_trailing_rejected : cfg_decode_packet_tokens (cfg_packet_tokens cfg_bound_fixture++[42])=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_bound_unbound_marker : cfg_decode_packet_tokens [57434343;3;2;0]=NumericInputUnsupported.
Proof. reflexivity. Qed.
Example cfg_bound_old_profile : cfg_decode_packet_tokens [57434343;3;1;-2]=NumericInputUnsupported.
Proof. reflexivity. Qed.
Example cfg_bound_short_header : cfg_decode_packet_tokens [57434343;3;2]=NumericInputInvalid.
Proof. reflexivity. Qed.
