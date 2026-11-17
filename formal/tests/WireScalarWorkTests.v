(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import WireScalarWork WireParserWork.
Import ListNotations.
Local Open Scope Z_scope.
Example scalar_nat_negative : read_nat_work [-1;4] = (None,2%nat).
Proof. reflexivity. Qed.
Example scalar_nat_success : read_nat_work [7;4] = (Some(7%nat,[4]),2%nat).
Proof. reflexivity. Qed.
Example scalar_q_fraction : read_q_work [-3;2;4] = (Some(Qmake (-3) 2,[4]),3%nat).
Proof. reflexivity. Qed.
Example scalar_q_zero_denominator : read_q_work [3;0;4] = (None,3%nat).
Proof. reflexivity. Qed.
Example scalar_q_negative_denominator : read_q_work [3;-2;4] = (None,3%nat).
Proof. reflexivity. Qed.
Example scalar_q_truncated : read_q_work [3] = (None,2%nat).
Proof. reflexivity. Qed.
Example scalar_q_list : read_list_work read_q_work [2;1;2;3;4;8] =
 (Some([Qmake 1 2;Qmake 3 4],[8]),13%nat).
Proof. reflexivity. Qed.
