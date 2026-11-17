(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WireCfgTagsWork.
Import ListNotations.
Local Open Scope Z_scope.
Example cfg_bool_invalid_tag : cfg_read_bool_work [2;9] = (None,2%nat).
Proof. reflexivity. Qed.
Example cfg_flag_unknown_tag : cfg_read_flag_work [-1;9] = (Some(None,[9]),2%nat).
Proof. reflexivity. Qed.
Example cfg_reference_invalid_tag : cfg_read_reference_work [-2;9] = (None,2%nat).
Proof. reflexivity. Qed.
Example cfg_coverage_nested : cfg_read_coverage_work [2;2;-1;0;0;9] =
 (Some([[None;Some 0%nat];[]],[9]),21%nat).
Proof. reflexivity. Qed.
Example cfg_coverage_invalid : cfg_read_coverage_work [1;1;-2] = (None,10%nat).
Proof. reflexivity. Qed.
