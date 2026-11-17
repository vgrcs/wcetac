(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import WireIntegerWork.
Import ListNotations.
Local Open Scope string_scope.
Example integer_calls_empty : wire_integers_calls [] = (Some [],1%nat).
Proof. reflexivity. Qed.
Example integer_calls_signed : wire_integers_calls ["12";"-3";"0"] =
 (Some [12%Z;(-3)%Z;0%Z],7%nat).
Proof. vm_compute. reflexivity. Qed.
Example integer_calls_invalid_prefix : wire_integers_calls ["bad";"12";"3"] = (None,7%nat).
Proof. vm_compute. reflexivity. Qed.
Example integer_calls_invalid_suffix : wire_integers_calls ["12";"3";"bad"] = (None,7%nat).
Proof. vm_compute. reflexivity. Qed.
