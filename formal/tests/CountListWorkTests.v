(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith.
From WcetProof Require Import CountListWork.
Import ListNotations.

Example count_list_empty : count_list_check_work (fun n : nat => (true,n)) [] = (true,1).
Proof. reflexivity. Qed.
Example count_list_success_cost :
  count_list_check_work (fun n : nat => (true,n)) [2;3;4] = (true,13).
Proof. reflexivity. Qed.
Example count_list_failure_stops :
  count_list_check_work (fun n : nat => (Nat.eqb n 2,n)) [2;3;100] = (false,7).
Proof. reflexivity. Qed.
