(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WireCfgValueWork CfgFiniteCertificate Word32.
Import ListNotations.
Local Open Scope Z_scope.
Example cfg_value_work_empty_regs : cfg_read_value_work [0;0;1;-1;0;9] =
 (Some(CfgFiniteValue 0 [] true None (Some false),[9]),16%nat).
Proof. reflexivity. Qed.
Example cfg_value_work_interval : cfg_read_value_work [0;1;-2;3;1;-1;0;9] =
 (Some(CfgFiniteValue 0 [SignedInterval (-2) 3] true None (Some false),[9]),23%nat).
Proof. reflexivity. Qed.
Example cfg_value_work_invalid_bool : cfg_read_value_work [0;0;2] = (None,9%nat).
Proof. reflexivity. Qed.
Example cfg_value_work_invalid_final_flag : cfg_read_value_work [0;0;1;-1;2] = (None,15%nat).
Proof. reflexivity. Qed.
