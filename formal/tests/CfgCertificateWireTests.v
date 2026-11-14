(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import Wire NumericInputWire CfgCertificateWire CfgFiniteCertificateTests CfgFlowCapacityTests FlowTests.
Import ListNotations.
Local Open Scope Z_scope.
Definition cfg_wire_fixture := cfg_make_up_finite_certificate 0 [] [] [] [] cfg_capacity_graph flow_test_witness.
Example cfg_wire_roundtrip : cfg_decode_certificate_tokens (cfg_certificate_tokens cfg_wire_fixture)=NumericInputDecoded cfg_wire_fixture.
Proof. apply cfg_certificate_token_roundtrip. Qed.
Example cfg_wire_trailing_rejected :
 cfg_decode_certificate_tokens (cfg_certificate_tokens cfg_wire_fixture++[42])=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_wire_old_profile_unsupported : cfg_decode_certificate_tokens [57434343;3;1]=NumericInputUnsupported.
Proof. reflexivity. Qed.
Example cfg_wire_old_version_unsupported : cfg_decode_certificate_tokens [57434343;2;2]=NumericInputUnsupported.
Proof. reflexivity. Qed.
Example cfg_wire_wrong_magic_invalid : cfg_decode_certificate_tokens [42;3;2]=NumericInputInvalid.
Proof. reflexivity. Qed.
Example cfg_wire_short_invalid : cfg_decode_certificate_tokens [57434343;3;2]=NumericInputInvalid.
Proof. reflexivity. Qed.
Example cfg_wire_bad_integer_invalid : cfg_decode_certificate "57434343 3 2 nonsense"%string=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_wire_bad_flag : cfg_read_flag [2]=None.
Proof. reflexivity. Qed.
Example cfg_wire_bad_bool : cfg_read_bool [-1]=None.
Proof. reflexivity. Qed.
Example cfg_wire_bad_denominator : read_q [1;0]=None.
Proof. reflexivity. Qed.
Example cfg_wire_negative_size : cfg_read_certificate [0;-1]=None.
Proof. reflexivity. Qed.
Example cfg_wire_overstated_size : cfg_read_certificate [0;100;1]=None.
Proof. reflexivity. Qed.
