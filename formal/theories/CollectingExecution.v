(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Reusable execution-to-count adapter. Checked machine-specific obligations
   must establish the coverage record below. The generic count and exact LP
   theorems are reused unchanged. Costs are integer graph charges covering
   rational round costs; no integral service-delay restriction is imposed. *)
From Stdlib Require Import List Arith ZArith QArith Qring Lqa Lia.
From WcetProof Require Import Count Flow CountFlow MachineRankedRuns LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.

Record collecting_execution_coverage {State : Type}
    (step : State -> local_round_label -> State -> Prop) (delay : Q)
    (cg : count_graph) (fg : flow_graph) (represented : nat -> State -> Prop) : Prop := {
  collecting_execution_step_covered : forall node before label after,
    represented node before -> step before label after ->
    exists edge dimension,
      In edge (count_edges cg) /\ count_source edge = node /\
      count_dimension edge = Some dimension /\ (dimension < flow_size fg)%nat /\
      represented (count_target edge) after /\
      local_round_charge delay label <= inject_Z (flow_cost (flow_edge_at fg dimension))
}.

Lemma collecting_count_charge_zero fg : count_flow_charge fg (fun _ => 0%Z) == 0.
Proof.
  unfold count_flow_charge, flow_objective.
  transitivity (flow_sum (flow_size fg) (fun _ => 0)); [|apply flow_sum_zero].
  apply flow_sum_ext; intros; ring.
Qed.
Lemma collecting_count_charge_increment fg counts edge dimension :
  count_dimension edge = Some dimension -> (dimension < flow_size fg)%nat ->
  count_flow_charge fg (fun i => (counts i + count_increment edge i)%Z) ==
    count_flow_charge fg counts + inject_Z (flow_cost (flow_edge_at fg dimension)).
Proof.
  intros Hdimension Hbound; unfold count_flow_charge.
  transitivity (flow_objective fg (fun i => inject_Z (counts i) + flow_delta dimension i)).
  - unfold flow_objective; apply flow_sum_ext; intros index Hindex.
    rewrite inject_Z_plus. unfold count_increment, flow_delta. rewrite Hdimension, Nat.eqb_sym.
    destruct (Nat.eqb index dimension); reflexivity.
  - now apply flow_objective_increment.
Qed.

Section Execution.
  Context {State : Type}.
  Variable step : State -> local_round_label -> State -> Prop.
  Variable delay : Q.
  Variable cg : count_graph.
  Variable fg : flow_graph.
  Variable represented : nat -> State -> Prop.
  Hypothesis Hcoverage : collecting_execution_coverage step delay cg fg represented.

  Theorem collecting_execution_continue before labels after :
    machine_ranked_path step before labels after ->
    forall node counts traversals,
      represented node before -> count_prefix cg node counts traversals ->
      exists finalNode finalCounts,
        count_prefix cg finalNode finalCounts (traversals + length labels)%nat /\
        represented finalNode after /\
        count_flow_charge fg counts + local_round_charge_sum delay labels <=
          count_flow_charge fg finalCounts.
  Proof.
    intro Hpath; induction Hpath; intros node counts traversals Hrepresented Hprefix.
    - exists node, counts; rewrite Nat.add_0_r; split; [exact Hprefix|].
      split; [exact Hrepresented|simpl; lra].
    - destruct (collecting_execution_step_covered _ _ _ _ _ Hcoverage _ _ _ _ Hrepresented H)
        as [edge [dimension [Hin [Hsource [Hdimension [Hbound [Hmiddle Hcharge]]]]]]].
      assert (Hnext : count_prefix cg (count_target edge)
        (fun i => (counts i + count_increment edge i)%Z) (S traversals)).
      { constructor; [now rewrite Hsource|exact Hin]. }
      destruct (IHHpath _ _ _ Hmiddle Hnext) as [finalNode [finalCounts [Hfinal [Hafter Hcost]]]].
      exists finalNode,finalCounts; split.
      + replace (traversals + length (event :: events))%nat with (S traversals + length events)%nat by (simpl; lia).
        exact Hfinal.
      + split; [exact Hafter|].
        rewrite (collecting_count_charge_increment _ _ _ _ Hdimension Hbound) in Hcost.
        simpl; lra.
  Qed.

  Theorem collecting_execution_prefix before labels after entry :
    In entry (count_entries cg) -> represented entry before ->
    machine_ranked_path step before labels after ->
    exists node counts, count_prefix cg node counts (length labels) /\
      represented node after /\ local_round_charge_sum delay labels <= count_flow_charge fg counts.
  Proof.
    intros Hentry Hrepresented Hpath.
    destruct (collecting_execution_continue _ _ _ Hpath entry (fun _ => 0%Z) 0%nat
      Hrepresented (CountInitial cg entry Hentry)) as [node [counts [Hprefix [Hafter Hcharge]]]].
    exists node,counts; split; [exact Hprefix|]. split; [exact Hafter|].
    rewrite collecting_count_charge_zero in Hcharge; lra.
  Qed.

  Theorem collecting_execution_completed_bound cw fw projection before labels after entry :
    check_count cg cw = true -> check_count_flow cg fg projection = true -> check_flow fg fw = true ->
    count_flow_capacities cg cw fg ->
    In entry (count_entries cg) -> represented entry before ->
    machine_ranked_path step before labels after ->
    (forall node, represented node after -> count_flow_project projection node = flow_exit fg) ->
    local_round_charge_sum delay labels <= flow_claimed fw.
  Proof.
    intros Hcount Hprojection Hflow Hcapacities Hentry Hrepresented Hpath Hexit.
    destruct (collecting_execution_prefix _ _ _ _ Hentry Hrepresented Hpath)
      as [node [counts [Hprefix [Hafter Hcharge]]]].
    eapply Qle_trans; [exact Hcharge|].
    eapply checked_count_flow_completed_bound; eauto.
  Qed.

  Theorem collecting_execution_elapsed_bound cw fw projection before labels after entry elapsed :
    check_count cg cw = true -> check_count_flow cg fg projection = true -> check_flow fg fw = true ->
    count_flow_capacities cg cw fg ->
    In entry (count_entries cg) -> represented entry before ->
    machine_ranked_path step before labels after ->
    (forall node, represented node after -> count_flow_project projection node = flow_exit fg) ->
    elapsed <= local_round_charge_sum delay labels -> elapsed <= flow_claimed fw.
  Proof.
    intros Hcount Hprojection Hflow Hcapacities Hentry Hrepresented Hpath Hexit Helapsed.
    eapply Qle_trans; [exact Helapsed|].
    eapply collecting_execution_completed_bound; eauto.
  Qed.
End Execution.

Print Assumptions collecting_execution_prefix.
Print Assumptions collecting_execution_completed_bound.
Print Assumptions collecting_execution_elapsed_bound.
