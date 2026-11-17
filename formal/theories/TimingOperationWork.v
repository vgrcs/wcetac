(* SPDX-License-Identifier: BSD-3-Clause
   Timing-domain invocation budgets. Charge attempts may conservatively count
   a call skipped by Boolean short circuiting; no reachable call is omitted.
   Prices bound callback bodies separately from structural and bit costs. *)
From Stdlib Require Import Arith Lia.
Record timing_operation_work := TimingOperationWork {
 timing_successors:nat; timing_terminals:nat; timing_charges:nat
}.
Definition timing_operation_zero:=TimingOperationWork 0 0 0.
Definition timing_operation_add a b:=TimingOperationWork
 (timing_successors a+timing_successors b)(timing_terminals a+timing_terminals b)
 (timing_charges a+timing_charges b).
Definition timing_operation_cost prices work:=
 timing_successors prices*timing_successors work+
 timing_terminals prices*timing_terminals work+timing_charges prices*timing_charges work.
Lemma timing_operation_cost_zero prices:timing_operation_cost prices timing_operation_zero=0.
Proof. unfold timing_operation_cost,timing_operation_zero;cbn;lia. Qed.
Lemma timing_operation_cost_add prices a b:
 timing_operation_cost prices(timing_operation_add a b)=timing_operation_cost prices a+timing_operation_cost prices b.
Proof. unfold timing_operation_cost,timing_operation_add;cbn;nia. Qed.
