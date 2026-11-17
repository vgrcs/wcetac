(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith String.
From WcetProof Require Import WireCfgCertificateWork CfgCertificateWire
 CfgCertificateWireTests NumericInputWire Wire.
Import ListNotations.
Example cfg_work_roundtrip :
 fst (cfg_decode_certificate_tokens_work (cfg_certificate_tokens cfg_wire_fixture)) = NumericInputDecoded cfg_wire_fixture.
Proof. rewrite cfg_decode_certificate_tokens_work_reference; apply cfg_certificate_token_roundtrip. Qed.
Example cfg_work_trailing :
 fst (cfg_decode_certificate_tokens_work (cfg_certificate_tokens cfg_wire_fixture ++ [42%Z])) = NumericInputInvalid.
Proof. rewrite cfg_decode_certificate_tokens_work_reference; apply cfg_wire_trailing_rejected. Qed.
Example cfg_work_huge_length :
 fst (cfg_decode_certificate_tokens_work [57434343%Z;3%Z;2%Z;0%Z;1000000000%Z]) = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example cfg_work_invalid_integer :
 fst (cfg_decode_certificate_work (fun word => (wire_integer word,1%nat)) "57434343 3 2 nonsense"%string) = NumericInputInvalid.
Proof. rewrite cfg_decode_certificate_work_reference by reflexivity; apply cfg_wire_bad_integer_invalid. Qed.
