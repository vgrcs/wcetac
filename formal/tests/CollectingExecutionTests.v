(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Generic adapter witnesses with a fractional miss bound and exact LP data.
   No instruction semantics or optimizer is assumed by this test graph. *)
From Stdlib Require Import List ZArith QArith Qminmax Lqa Lia.
From WcetProof Require Import Count Flow CountFlow MachineRankedRuns LocalRoundTiming CollectingExecution.
Import ListNotations.
Local Open Scope Q_scope.

Inductive execution_test_step : nat -> local_round_label -> nat -> Prop :=
| ExecutionTestMiss : execution_test_step 0 LocalCacheMiss 1
| ExecutionTestHit : execution_test_step 1 LocalCacheHit 2.
Definition execution_test_count := CountGraph 3 2 [0%nat]
  [CountEdge 0 1 (Some 0%nat);CountEdge 1 2 (Some 1%nat)].
Definition execution_test_flow := FlowGraph 3 0 2
  [FlowEdge 0 1 1 2;FlowEdge 1 2 1 1].
Definition execution_test_counts := CountWitness [[0%Z;0%Z];[1%Z;0%Z];[1%Z;1%Z]] [1%Z;1%Z].
Definition execution_test_dual := FlowWitness [0%nat;1%nat] [1;1] [3;1;0] [0;0] [0;0] 3.
Definition execution_test_projection := [0%nat;1%nat;2%nat].
Definition execution_test_represented (node state : nat) := node = state.

Lemma execution_test_coverage : collecting_execution_coverage execution_test_step (3#2)
  execution_test_count execution_test_flow execution_test_represented.
Proof.
  constructor; intros node before label after Hrepresented Hstep.
  unfold execution_test_represented in Hrepresented; subst node; destruct Hstep.
  - exists (CountEdge 0 1 (Some 0%nat)),0%nat; repeat split; simpl; auto.
    + cbn; lia.
    + rewrite Q.max_r by lra. change ((3#2) <= 2); lra.
  - exists (CountEdge 1 2 (Some 1%nat)),1%nat; repeat split; simpl; auto.
    change (1 <= 1); lra.
Qed.
Example execution_test_count_checked : check_count execution_test_count execution_test_counts = true.
Proof. vm_compute; reflexivity. Qed.
Example execution_test_projection_checked :
  check_count_flow execution_test_count execution_test_flow execution_test_projection = true.
Proof. vm_compute; reflexivity. Qed.
Example execution_test_lp_checked : check_flow execution_test_flow execution_test_dual = true.
Proof. vm_compute; reflexivity. Qed.
Lemma execution_test_capacity_agreement :
  count_flow_capacities execution_test_count execution_test_counts execution_test_flow.
Proof.
  split; [reflexivity|]. intros index Hindex.
  destruct index as [|[|index]]; try reflexivity; cbn in Hindex; lia.
Qed.
Lemma execution_test_path :
  machine_ranked_path execution_test_step 0%nat [LocalCacheMiss;LocalCacheHit] 2%nat.
Proof. econstructor; [constructor|]. econstructor; constructor. Qed.

Example execution_fractional_path_constructs_integer_traversal_counts :
  exists node counts, count_prefix execution_test_count node counts 2 /\ node = 2%nat /\
    local_round_charge_sum (3#2) [LocalCacheMiss;LocalCacheHit] <= count_flow_charge execution_test_flow counts.
Proof.
  exact (collecting_execution_prefix execution_test_step (3#2) execution_test_count execution_test_flow
    execution_test_represented execution_test_coverage 0%nat [LocalCacheMiss;LocalCacheHit] 2%nat 0%nat
    ltac:(simpl; auto) eq_refl execution_test_path).
Qed.
Example execution_fractional_time_is_bounded_by_checked_integer_charges : (5#2) <= flow_claimed execution_test_dual.
Proof.
  eapply (collecting_execution_elapsed_bound execution_test_step (3#2) execution_test_count
    execution_test_flow execution_test_represented execution_test_coverage
    execution_test_counts execution_test_dual execution_test_projection
    0%nat [LocalCacheMiss;LocalCacheHit] 2%nat 0%nat (5#2)).
  - apply execution_test_count_checked.
  - apply execution_test_projection_checked.
  - apply execution_test_lp_checked.
  - apply execution_test_capacity_agreement.
  - simpl; auto.
  - reflexivity.
  - apply execution_test_path.
  - intros node Hnode; unfold execution_test_represented in Hnode; subst node; reflexivity.
  - cbn [local_round_charge_sum local_round_charge]. rewrite Q.max_r by lra. lra.
Qed.
Example execution_understated_cost_cannot_cover_fractional_miss :
  ~ (local_round_charge (3#2) LocalCacheMiss <= inject_Z 1).
Proof. unfold local_round_charge; rewrite Q.max_r by lra; change (~ ((3#2) <= 1)); lra. Qed.
Example execution_missing_graph_edge_cannot_cover_real_step :
  ~ collecting_execution_coverage execution_test_step (3#2)
    (CountGraph 3 2 [0%nat] []) execution_test_flow execution_test_represented.
Proof.
  intro Hcoverage.
  destruct (collecting_execution_step_covered _ _ _ _ _ Hcoverage 0%nat 0%nat LocalCacheMiss 1%nat
    eq_refl ExecutionTestMiss) as [edge [dimension [Hin _]]]. contradiction.
Qed.

Print Assumptions execution_fractional_time_is_bounded_by_checked_integer_charges.
