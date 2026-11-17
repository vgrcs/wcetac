(* SPDX-License-Identifier: BSD-3-Clause
   Additional prices for the calculations performed by count/progress rows.
   Bounds may overcharge skipped callbacks. They never replace Word32 effects
   with integer effects and never affect acceptance. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import CountCalculationWork CountQueryWork
 OrderQueryRows MemoryQueryRows.
Local Open Scope nat_scope.
Record count_calculation_prices := CountCalculationPrices {
 count_lower_price : nat;
 count_effect_price : nat;
 count_successor_price : nat;
 count_inequality_price : nat
}.
(* Potential rows evaluate one lower interval bound and at most one effect
   calculation. Their old local work is at least the number of tested effect
   inequalities plus the nonnegativity test. Progress rows have at most one
   successor calculation and two entry rank inequalities. *)
Definition potential_calculation_fixed p := count_lower_price p+count_effect_price p.
Definition progress_calculation_fixed p := count_successor_price p+2*count_inequality_price p.
Definition potential_calculation_wrap p :=
 count_calculation_wrap (potential_calculation_fixed p)(count_inequality_price p).
Definition progress_calculation_wrap p :=
 count_calculation_wrap (progress_calculation_fixed p)(count_inequality_price p).
Definition order_potential_calculation_row prices program site terms offset a :=
 potential_calculation_wrap prices(order_potential_row_queries program site terms offset a).
Definition order_progress_calculation_row prices program site rank cap a :=
 progress_calculation_wrap prices(order_progress_row_queries program site rank cap a).
Definition memory_potential_calculation_row prices program site terms offset a :=
 potential_calculation_wrap prices(memory_potential_row_queries program site terms offset a).
Definition memory_progress_calculation_row prices program site rank cap a :=
 progress_calculation_wrap prices(memory_progress_row_queries program site rank cap a).

Theorem order_potential_calculation_reference prices program site terms offset rows :
 fst(count_calculation_list(order_potential_calculation_row prices program site terms offset)rows)=
 count_query_list(order_potential_row_queries program site terms offset)rows.
Proof. apply count_calculation_list_reference. Qed.
Theorem order_progress_calculation_reference prices program site rank cap rows :
 fst(count_calculation_list(order_progress_calculation_row prices program site rank cap)rows)=
 count_query_list(order_progress_row_queries program site rank cap)rows.
Proof. apply count_calculation_list_reference. Qed.
Theorem memory_potential_calculation_reference prices program site terms offset rows :
 fst(count_calculation_list(memory_potential_calculation_row prices program site terms offset)rows)=
 count_query_list(memory_potential_row_queries program site terms offset)rows.
Proof. apply count_calculation_list_reference. Qed.
Theorem memory_progress_calculation_reference prices program site rank cap rows :
 fst(count_calculation_list(memory_progress_calculation_row prices program site rank cap)rows)=
 count_query_list(memory_progress_row_queries program site rank cap)rows.
Proof. apply count_calculation_list_reference. Qed.

Theorem order_potential_calculation_bound prices program site terms offset rows :
 snd(count_calculation_list(order_potential_calculation_row prices program site terms offset)rows)<=
 potential_calculation_fixed prices*length rows+count_inequality_price prices*
 snd(fst(count_query_list(order_potential_row_queries program site terms offset)rows)).
Proof. apply count_calculation_list_structural_bound. Qed.
Theorem order_progress_calculation_bound prices program site rank cap rows :
 snd(count_calculation_list(order_progress_calculation_row prices program site rank cap)rows)<=
 progress_calculation_fixed prices*length rows+count_inequality_price prices*
 snd(fst(count_query_list(order_progress_row_queries program site rank cap)rows)).
Proof. apply count_calculation_list_structural_bound. Qed.
Theorem memory_potential_calculation_bound prices program site terms offset rows :
 snd(count_calculation_list(memory_potential_calculation_row prices program site terms offset)rows)<=
 potential_calculation_fixed prices*length rows+count_inequality_price prices*
 snd(fst(count_query_list(memory_potential_row_queries program site terms offset)rows)).
Proof. apply count_calculation_list_structural_bound. Qed.
Theorem memory_progress_calculation_bound prices program site rank cap rows :
 snd(count_calculation_list(memory_progress_calculation_row prices program site rank cap)rows)<=
 progress_calculation_fixed prices*length rows+count_inequality_price prices*
 snd(fst(count_query_list(memory_progress_row_queries program site rank cap)rows)).
Proof. apply count_calculation_list_structural_bound. Qed.
Print Assumptions order_potential_calculation_bound.
Print Assumptions memory_progress_calculation_bound.
