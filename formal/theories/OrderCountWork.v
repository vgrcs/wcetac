(* SPDX-License-Identifier: BSD-3-Clause
   Structural accounting for affine count rows and their successor inequalities.
   Units count list constructors and local inequality calls. Instruction-effect
   calculation, interval operations, lookups and integer bit costs are separate.
   This module does not measure invariant validation. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import CountListWork OrderCountLookup AssemblyValues
 AssemblyOrderValues AssemblyOrderPotential AssemblyAffineForm PotentialLookup.
Local Open Scope Z_scope.

Definition order_potential_row_work program (site:Z->bool) terms (offset:Z->Z) a :=
 let nonnegative :=
   (0 <=? affine_lower terms (value_registers (order_value_core a)) +
           offset (value_pc (order_value_core a))) in
 match program (value_pc (order_value_core a)) with
 | None => (nonnegative, 1%nat)
 | Some ins => match order_effects terms a ins with
   | None => (false, 1%nat)
   | Some effects =>
     let '(valid,work) := count_list_check_work
       (fun e => (fst e + offset (snd e) +
         indexed_charge site (value_pc (order_value_core a)) <=?
         offset (value_pc (order_value_core a)), 1%nat)) effects in
     (nonnegative && valid, S work)
   end
 end.

Theorem order_potential_row_work_reference program site terms offset a :
 fst (order_potential_row_work program site terms offset a) =
 order_lookup_potential_row program site terms offset a.
Proof.
 unfold order_potential_row_work, order_lookup_potential_row.
 destruct (program (value_pc (order_value_core a))) as [ins|];
   [|now rewrite Bool.andb_true_r].
 destruct (order_effects terms a ins) as [effects|];
   [|now rewrite Bool.andb_false_r].
 pose proof (count_list_check_reference
   (fun e => (fst e + offset (snd e) +
     indexed_charge site (value_pc (order_value_core a)) <=?
     offset (value_pc (order_value_core a)), 1%nat)) effects) as H.
 destruct (count_list_check_work _ effects); simpl in *; now rewrite H.
Qed.

Definition order_potential_rows_work program site terms offset rows :=
 count_list_check_work (order_potential_row_work program site terms offset) rows.

Theorem order_potential_rows_work_reference program site terms offset rows :
 fst (order_potential_rows_work program site terms offset rows) =
 forallb (order_lookup_potential_row program site terms offset) rows.
Proof.
 unfold order_potential_rows_work. rewrite count_list_check_reference.
 apply lookup_forallb_ext; intro a; apply order_potential_row_work_reference.
Qed.

Theorem order_potential_rows_work_bound program site terms offset rows :
 (snd (order_potential_rows_work program site terms offset rows) <=
 S (length rows) + count_list_local_work
   (order_potential_row_work program site terms offset) rows)%nat.
Proof. apply count_list_check_bound. Qed.

Theorem order_potential_rows_work_success program site terms offset rows :
 fst (order_potential_rows_work program site terms offset rows) = true ->
 snd (order_potential_rows_work program site terms offset rows) =
 (S (length rows) + count_list_local_work
   (order_potential_row_work program site terms offset) rows)%nat.
Proof. apply count_list_check_success. Qed.

Print Assumptions order_potential_row_work_reference.
Print Assumptions order_potential_rows_work_reference.
Print Assumptions order_potential_rows_work_bound.
Print Assumptions order_potential_rows_work_success.

(* An upper bound for one row, including its generated successor list.
   This specification is not evaluated by the measured checker. *)
Definition order_potential_row_budget program terms a : nat :=
 match program (value_pc (order_value_core a)) with
 | None => 1%nat
 | Some ins => match order_effects terms a ins with
   | None => 1%nat
   | Some effects => (2 + 2 * length effects)%nat
   end
 end.

Lemma count_list_unit_local A (predicate:A->bool) rows :
 count_list_local_work (fun x => (predicate x,1%nat)) rows = length rows.
Proof. induction rows; simpl; congruence. Qed.

Theorem order_potential_row_work_bound program site terms offset a :
 (snd (order_potential_row_work program site terms offset a) <=
 order_potential_row_budget program terms a)%nat.
Proof.
 unfold order_potential_row_work, order_potential_row_budget.
 destruct (program (value_pc (order_value_core a))) as [ins|]; [|simpl; lia].
 destruct (order_effects terms a ins) as [effects|]; [|simpl; lia].
 pose proof (count_list_check_bound
   (fun e => (fst e + offset (snd e) +
     indexed_charge site (value_pc (order_value_core a)) <=?
     offset (value_pc (order_value_core a)), 1%nat)) effects) as H.
 rewrite count_list_unit_local in H.
 destruct (count_list_check_work _ effects); simpl in *; lia.
Qed.

Theorem order_potential_rows_work_linear program site terms offset rows :
 (snd (order_potential_rows_work program site terms offset rows) <=
 S (length rows) + fold_right
   (fun a total => order_potential_row_budget program terms a + total)%nat
   0%nat rows)%nat.
Proof.
 apply count_list_check_local_bound. intros; apply order_potential_row_work_bound.
Qed.

Print Assumptions order_potential_row_work_bound.
Print Assumptions order_potential_rows_work_linear.

Definition order_progress_row_work program (site:Z->bool) (rank:Z->Z) cap a :=
 let pc := value_pc (order_value_core a) in
 let bounded := (0 <=? rank pc) && (rank pc <=? cap) in
 if site pc then (bounded,1%nat) else
 match program pc with
 | None => (bounded,1%nat)
 | Some _ => match order_successors program a with
   | None => (false,1%nat)
   | Some outputs =>
     let '(valid,work) := count_list_check_work
       (fun b => (rank (value_pc (order_value_core b)) <? rank pc,1%nat)) outputs in
     (bounded && valid,S work)
   end
 end.

Theorem order_progress_row_work_reference program site rank cap a :
 fst (order_progress_row_work program site rank cap a) =
 order_lookup_progress_row program site rank cap a.
Proof.
 unfold order_progress_row_work, order_lookup_progress_row.
 destruct (site (value_pc (order_value_core a))); [now rewrite Bool.andb_true_r|].
 destruct (program (value_pc (order_value_core a))); [|now rewrite Bool.andb_true_r].
 destruct (order_successors program a) as [outputs|]; [|now rewrite Bool.andb_false_r].
 pose proof (count_list_check_reference
   (fun b => (rank (value_pc (order_value_core b)) <?
              rank (value_pc (order_value_core a)),1%nat)) outputs) as H.
 destruct (count_list_check_work _ outputs); simpl in *; now rewrite H.
Qed.

Definition order_progress_row_budget program (site:Z->bool) a : nat :=
 if site (value_pc (order_value_core a)) then 1%nat else
 match program (value_pc (order_value_core a)) with
 | None => 1%nat
 | Some _ => match order_successors program a with
   | None => 1%nat | Some outputs => (2 + 2 * length outputs)%nat end
 end.

Theorem order_progress_row_work_bound program site rank cap a :
 (snd (order_progress_row_work program site rank cap a) <=
 order_progress_row_budget program site a)%nat.
Proof.
 unfold order_progress_row_work, order_progress_row_budget.
 destruct (site (value_pc (order_value_core a))); [simpl; lia|].
 destruct (program (value_pc (order_value_core a))); [|simpl; lia].
 destruct (order_successors program a) as [outputs|]; [|simpl; lia].
 pose proof (count_list_check_bound
   (fun b => (rank (value_pc (order_value_core b)) <?
              rank (value_pc (order_value_core a)),1%nat)) outputs) as H.
 rewrite count_list_unit_local in H.
 destruct (count_list_check_work _ outputs); simpl in *; lia.
Qed.

Definition order_progress_work program exit rows site rank cap :=
 let '(valid,work) := count_list_check_work
   (order_progress_row_work program site rank cap) rows in
 ((0 <=? cap) && (match program exit with None=>true|Some _=>false end) && valid,
  work).

Theorem order_progress_work_reference program exit rows site rank cap :
 fst (order_progress_work program exit rows site rank cap) =
 order_lookup_progress program exit rows site rank cap.
Proof.
 unfold order_progress_work, order_lookup_progress.
 pose proof (count_list_check_reference
   (order_progress_row_work program site rank cap) rows) as H.
 assert (E : forallb (fun row => fst (order_progress_row_work program site rank cap row)) rows =
             forallb (order_lookup_progress_row program site rank cap) rows).
 { apply lookup_forallb_ext; intro a; apply order_progress_row_work_reference. }
 destruct (count_list_check_work _ rows); simpl in *; now rewrite H,E.
Qed.

Theorem order_progress_work_linear program exit rows site rank cap :
 (snd (order_progress_work program exit rows site rank cap) <=
 S (length rows) + fold_right
   (fun a total => order_progress_row_budget program site a + total)%nat
   0%nat rows)%nat.
Proof.
 unfold order_progress_work.
 pose proof (count_list_check_local_bound
   (order_progress_row_work program site rank cap)
   (order_progress_row_budget program site) rows) as H.
 assert (B : forall a, In a rows ->
   (snd (order_progress_row_work program site rank cap a) <=
    order_progress_row_budget program site a)%nat).
 { intros; apply order_progress_row_work_bound. }
 specialize (H B). destruct (count_list_check_work _ rows); exact H.
Qed.

Print Assumptions order_progress_row_work_reference.
Print Assumptions order_progress_row_work_bound.
Print Assumptions order_progress_work_reference.
Print Assumptions order_progress_work_linear.

Definition order_potential_work program initial rows site terms offset upper :=
 let '(valid,work) := order_potential_rows_work program site terms offset rows in
 (affine_valid terms &&
  (affine_upper terms (value_registers (order_value_core initial)) +
   offset (value_pc (order_value_core initial)) <=? upper) && valid, work).

Theorem order_potential_work_reference program initial rows site terms offset upper :
 fst (order_potential_work program initial rows site terms offset upper) =
 order_lookup_potential program initial rows site terms offset upper.
Proof.
 unfold order_potential_work, order_lookup_potential.
 pose proof (order_potential_rows_work_reference program site terms offset rows) as H.
 destruct (order_potential_rows_work program site terms offset rows); simpl in *.
 now rewrite H.
Qed.

Theorem order_potential_work_linear program initial rows site terms offset upper :
 (snd (order_potential_work program initial rows site terms offset upper) <=
 S (length rows) + fold_right
   (fun a total => order_potential_row_budget program terms a + total)%nat
   0%nat rows)%nat.
Proof.
 unfold order_potential_work.
 pose proof (order_potential_rows_work_linear program site terms offset rows) as H.
 destruct (order_potential_rows_work program site terms offset rows); exact H.
Qed.

Print Assumptions order_potential_work_reference.
Print Assumptions order_potential_work_linear.
