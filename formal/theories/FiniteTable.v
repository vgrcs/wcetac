(* SPDX-License-Identifier: BSD-3-Clause
   Checked finite tables with explicit absent-entry and default-value semantics. *)
From Stdlib Require Import List PArray.
From WcetProof Require Import CountArray InvariantArray.
Definition finite_table_build {A} (xs:list A) := count_array_of_list None (map (@Some A) xs).
Definition finite_table_lookup {A} (a:PArray.array@{count_array_universe} (option A)) := invariant_array_lookup a.
Definition finite_table_value {A} (default:A) a i :=
 match finite_table_lookup a i with Some value=>value | None=>default end.
Theorem finite_table_lookup_spec {A} (xs:list A) a i :
 finite_table_build xs=Some a -> finite_table_lookup a i=nth_error xs i.
Proof. apply invariant_array_of_list_lookup. Qed.
Theorem finite_table_value_spec {A} default (xs:list A) a i :
 finite_table_build xs=Some a -> finite_table_value default a i=nth i xs default.
Proof.
 intro H. unfold finite_table_value. rewrite (finite_table_lookup_spec _ _ _ H).
 destruct (nth_error xs i) as [x|] eqn:Hx.
 - symmetry; eapply nth_error_nth; exact Hx.
 - apply nth_error_None in Hx. symmetry; apply nth_overflow; exact Hx.
Qed.
