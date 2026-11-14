(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List.
From WcetProof Require Import FiniteTable.
Import ListNotations.
Definition finite_test_read {A} (xs:list A) i :=
 match finite_table_build xs with Some a=>finite_table_lookup a i | None=>None end.
Example finite_table_first : finite_test_read [7;9] 0=Some 7.
Proof. vm_compute; reflexivity. Qed.
Example finite_table_last : finite_test_read [7;9] 1=Some 9.
Proof. vm_compute; reflexivity. Qed.
Example finite_table_outside : finite_test_read [7;9] 2=None.
Proof. vm_compute; reflexivity. Qed.
Example finite_table_empty : finite_test_read ([]:list nat) 0=None.
Proof. vm_compute; reflexivity. Qed.
Example finite_table_empty_row_present : finite_test_read [[];[3;4]] 0=Some [].
Proof. vm_compute; reflexivity. Qed.
