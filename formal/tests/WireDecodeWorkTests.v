(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import String List ZArith.
From WcetProof Require Import WireDecodeWork.
Import ListNotations.
Local Open Scope string_scope.
Example decode_empty : wire_decode_calls "" = (Some [],2%nat).
Proof. reflexivity. Qed.
Example decode_signed : wire_decode_calls "12 -3" = (Some [12%Z;(-3)%Z],23%nat).
Proof. vm_compute. reflexivity. Qed.
Example decode_invalid : wire_decode_calls "x 2" = (None,15%nat).
Proof. vm_compute. reflexivity. Qed.
Example decode_whitespace : wire_decode_calls "   " = (Some [],5%nat).
Proof. reflexivity. Qed.
