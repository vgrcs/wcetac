(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WireCfgCountWork RegisterIdentity.
Import ListNotations.
Local Open Scope Z_scope.
Example cfg_pair_work_signed : cfg_read_zpair_work [4;-7;9] = (Some((4,-7),[9]),5%nat).
Proof. reflexivity. Qed.
Example cfg_term_work_signed : cfg_read_term_work [0;-2;9] = (Some((R0,-2),[9]),6%nat).
Proof. reflexivity. Qed.
Example cfg_register_work_invalid : read_register_work [-1] = (None,25%nat).
Proof. reflexivity. Qed.
Example cfg_term_work_truncated : cfg_read_term_work [0] = (None,5%nat).
Proof. reflexivity. Qed.
