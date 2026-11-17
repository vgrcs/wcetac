(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WireCountWork Count.
Import ListNotations.
Local Open Scope Z_scope.
Example count_record_populated :
 read_count_witness_work [2;1;3;1;0;1;3;9] =
 (Some(CountWitness [[3];[0]] [3],[9]),28%nat).
Proof. reflexivity. Qed.
Example count_record_empty :
 read_count_witness_work [0;0] = (Some(CountWitness [] [],[]),9%nat).
Proof. reflexivity. Qed.
Example count_record_bad_inner_length :
 read_count_witness_work [1;-1] = (None,7%nat).
Proof. reflexivity. Qed.
Example count_record_empty_rows :
 read_count_witness_work [2;0;0;0] = (Some(CountWitness [[];[]] [],[]),19%nat).
Proof. reflexivity. Qed.
