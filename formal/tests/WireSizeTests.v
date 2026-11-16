(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import WireSize Wire.
Import ListNotations.
Local Open Scope Z_scope.

Example size_guard_small_prefix :
 read_size_with_work [1;42;99;100] = (Some (1%nat,[42;99;100]),3%nat).
Proof. reflexivity. Qed.

Example size_guard_zero :
 read_size_with_work [0;42] = (Some (0%nat,[42]),2%nat).
Proof. reflexivity. Qed.

Example size_guard_negative :
 read_size_with_work [-1;42] = (None,2%nat).
Proof. reflexivity. Qed.

Example size_guard_truncated :
 read_size_with_work [3;42;99] = (None,4%nat).
Proof. reflexivity. Qed.

Example size_guard_huge_claim :
 read_size_with_work [1000000000000000000000000000000;42;99] = (None,4%nat).
Proof. reflexivity. Qed.

Example size_guard_suffix_cost suffix :
 snd (read_size_with_work (1::42::suffix)) = 3%nat.
Proof. destruct suffix; reflexivity. Qed.

Example size_guard_empty : read_size_with_work [] = (None,1%nat).
Proof. reflexivity. Qed.

(* Each container guard inspects its own declared prefix, not the rest of
   the packet. This is a guard regression, not a complete decoder theorem. *)
Example two_small_guards (suffix:list Z) :
 (snd (read_size_with_work (1%Z::42%Z::1%Z::99%Z::suffix)) +
  snd (read_size_with_work (1%Z::99%Z::suffix)))%nat = 6%nat.
Proof. destruct suffix; reflexivity. Qed.
