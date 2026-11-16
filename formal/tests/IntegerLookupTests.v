(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import IntegerLookup.
Import ListNotations.
Local Open Scope Z_scope.
Definition sparse_bindings : list(Z*Z) :=
 [(0,7); (4294967292,8); (-4,9); (0,99)].
Example sparse_zero : integer_lookup (integer_table sparse_bindings) 0=Some 7.
Proof. reflexivity. Qed.
Example sparse_high : integer_lookup (integer_table sparse_bindings) 4294967292=Some 8.
Proof. reflexivity. Qed.
Example sparse_negative : integer_lookup (integer_table sparse_bindings) (-4)=Some 9.
Proof. reflexivity. Qed.
Example sparse_absent : integer_lookup (integer_table sparse_bindings) 4=None.
Proof. reflexivity. Qed.
Example sparse_zero_cost : snd(integer_lookup_work(integer_table sparse_bindings) 0)=1%nat.
Proof. reflexivity. Qed.
Example sparse_word_cost :
 (snd(integer_lookup_work(integer_table sparse_bindings) 4294967292)<=33)%nat.
Proof. apply integer_lookup_work_bound. Qed.
Example arbitrary_precision_key :
 integer_lookup (integer_table [(1000000000000000000000000,7)])
 1000000000000000000000000=Some 7.
Proof. reflexivity. Qed.
Example first_match_for_all_tables A key (value:A) rest :
 integer_lookup(integer_table((key,value)::rest))key=Some value.
Proof. rewrite integer_table_lookup; cbn; now rewrite Z.eqb_refl. Qed.

Example sparse_construction_work :
 snd(integer_table_with_work sparse_bindings)=44%nat.
Proof. reflexivity. Qed.
Example empty_construction_work :
 snd(integer_table_with_work ([]:list(Z*Z)))=1%nat.
Proof. reflexivity. Qed.
Example duplicate_construction_work :
 snd(integer_table_with_work [(0,1);(0,2)])=5%nat.
Proof. reflexivity. Qed.
