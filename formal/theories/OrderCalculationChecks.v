(* SPDX-License-Identifier: BSD-3-Clause
   Register count checks: preserve structural/query work and retain additional
   calculation costs. Initial validity/upper-bound prices remain explicit. *)
From Stdlib Require Import List ZArith Arith Lia Bool.
From WcetProof Require Import CountCalculationWork CountCalculationRows
 CountQueryWork OrderQueryRows AssemblyValues AssemblyOrderValues AssemblyAffineForm.
Local Open Scope Z_scope.
Definition order_potential_calculations prices validity_price upper_price
    program initial rows site terms offset upper :=
 let checked:=count_calculation_list
   (order_potential_calculation_row prices program site terms offset)rows in
 let first:=offset(value_pc(order_value_core initial)) in
 (((affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core initial))+fst first<=?upper)&&
 fst(fst(fst checked)),snd(fst(fst checked))),
 (snd(fst checked)+snd first)%nat),
 (snd checked+validity_price+upper_price+count_inequality_price prices)%nat).
Definition order_progress_calculations prices program exit rows site rank cap :=
 let checked:=count_calculation_list
   (order_progress_calculation_row prices program site rank cap)rows in
 ((((0<=?cap)&&(match program exit with None=>true|Some _=>false end)&&
 fst(fst(fst checked)),snd(fst(fst checked))),snd(fst checked)),
 (snd checked+count_inequality_price prices)%nat).
Theorem order_potential_calculations_reference prices validity_price upper_price
 program initial rows site terms offset upper :
 fst(order_potential_calculations prices validity_price upper_price program initial rows site terms offset upper)=
 order_potential_queries program initial rows site terms offset upper.
Proof.
 unfold order_potential_calculations,order_potential_queries.
 rewrite <-order_potential_calculation_reference with(prices:=prices).
 reflexivity.
Qed.
Theorem order_progress_calculations_reference prices program exit rows site rank cap :
 fst(order_progress_calculations prices program exit rows site rank cap)=
 order_progress_queries program exit rows site rank cap.
Proof.
 unfold order_progress_calculations,order_progress_queries.
 rewrite <-order_progress_calculation_reference with(prices:=prices).
 reflexivity.
Qed.
Theorem order_potential_calculations_bound prices validity_price upper_price
 program initial rows site terms offset upper :
 (snd(order_potential_calculations prices validity_price upper_price program initial rows site terms offset upper)<=
 potential_calculation_fixed prices*length rows+
 count_inequality_price prices*snd(fst(order_potential_queries program initial rows site terms offset upper))+
 validity_price+upper_price+count_inequality_price prices)%nat.
Proof.
 pose proof(order_potential_calculation_bound prices program site terms offset rows).
 unfold order_potential_calculations,order_potential_queries;cbn [snd fst];lia.
Qed.
Theorem order_progress_calculations_bound prices program exit rows site rank cap :
 (snd(order_progress_calculations prices program exit rows site rank cap)<=
 progress_calculation_fixed prices*length rows+
 count_inequality_price prices*snd(fst(order_progress_queries program exit rows site rank cap))+
 count_inequality_price prices)%nat.
Proof.
 pose proof(order_progress_calculation_bound prices program site rank cap rows).
 unfold order_progress_calculations,order_progress_queries;cbn [snd fst];lia.
Qed.
Print Assumptions order_potential_calculations_reference.
Print Assumptions order_progress_calculations_bound.
Definition potential_calculation_price prices validity_price upper_price :=
 (potential_calculation_fixed prices+validity_price+upper_price+
 2*count_inequality_price prices)%nat.
Definition progress_calculation_price prices :=
 (progress_calculation_fixed prices+2*count_inequality_price prices)%nat.
Theorem order_potential_calculations_reached prices validity_price upper_price
 program initial rows site terms offset upper :
 (snd(order_potential_calculations prices validity_price upper_price program initial rows site terms offset upper)<=
 potential_calculation_price prices validity_price upper_price*
 snd(fst(order_potential_queries program initial rows site terms offset upper)))%nat.
Proof.
 pose proof(count_calculation_wrap_reached_bound _
 (order_potential_row_queries program site terms offset)
 (potential_calculation_fixed prices)(count_inequality_price prices)rows)as H.
 pose proof(count_query_list_positive _ (order_potential_row_queries program site terms offset)rows)as Hp.
 unfold order_potential_calculations,order_potential_queries,potential_calculation_price.
 cbn [fst snd];unfold order_potential_calculation_row,potential_calculation_wrap;nia.
Qed.
Theorem order_progress_calculations_reached prices program exit rows site rank cap :
 (snd(order_progress_calculations prices program exit rows site rank cap)<=
 progress_calculation_price prices*
 snd(fst(order_progress_queries program exit rows site rank cap)))%nat.
Proof.
 pose proof(count_calculation_wrap_reached_bound _
 (order_progress_row_queries program site rank cap)
 (progress_calculation_fixed prices)(count_inequality_price prices)rows)as H.
 pose proof(count_query_list_positive _ (order_progress_row_queries program site rank cap)rows)as Hp.
 unfold order_progress_calculations,order_progress_queries,progress_calculation_price.
 cbn [fst snd];unfold order_progress_calculation_row,progress_calculation_wrap;nia.
Qed.
Print Assumptions order_potential_calculations_reached.
Print Assumptions order_progress_calculations_reached.
