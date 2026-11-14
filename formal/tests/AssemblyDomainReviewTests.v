(* SPDX-License-Identifier: BSD-3-Clause
   Review witnesses: saved flags, exact enumeration and branch precision. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import AssemblyValues AssemblyOrderSemantics AssemblyOrderValues.
Import ListNotations.
Open Scope Z_scope.
Theorem review_flag_choices_exact a b :
 In b (order_flag_choices a) <-> order_flag_gamma a b.
Proof.
 destruct a as [known|]; cbn.
 - split; [intros [H|[]]; exact H|intro H; now left].
 - destruct b; cbn; tauto.
Qed.
Definition review_unknown := OrderValue (ValueState 0 (fun _ => value_top) false) None None.
Example review_unknown_branch_has_both_targets :
 option_map (map (fun b => value_pc (order_value_core b)))
 (order_successors (fun _ => Some (OrderBranch SignedLT 12)) review_unknown)=Some [4;4;12;12].
Proof. reflexivity. Qed.
(* Choosing an outcome relocates the row but does not refine its saved flags.
   Consequently no best-transformer claim is made for this branch operation. *)
Example review_taken_branch_retains_unknown_flag :
 value_pc (order_value_core (order_branch_value review_unknown SignedLT 12 true false))=12 /\
 order_value_signed (order_branch_value review_unknown SignedLT 12 true false)=None /\
 order_flag_gamma (order_value_signed (order_branch_value review_unknown SignedLT 12 true false)) false.
Proof. repeat split; reflexivity. Qed.
