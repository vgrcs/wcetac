(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WireParserWork.
Import ListNotations.
Local Open Scope Z_scope.
Example parser_work_success :
 read_list_work read_z_work [2;5;6;7] = (Some ([5;6],[7]),9%nat).
Proof. reflexivity. Qed.
Example parser_work_large_header :
 read_list_work read_z_work [1000000000;5] = (None,3%nat).
Proof. vm_compute. reflexivity. Qed.
Example parser_work_negative_header :
 read_list_work read_z_work [-1;5] = (None,2%nat).
Proof. reflexivity. Qed.
Example parser_work_zero_header :
 read_list_work read_z_work [0;5] = (Some ([],[5]),3%nat).
Proof. reflexivity. Qed.
Example parser_work_truncated_many :
 read_many_work 3 read_z_work [5] = (None,4%nat).
Proof. reflexivity. Qed.
