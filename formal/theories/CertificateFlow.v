(* SPDX-License-Identifier: BSD-3-Clause *)
(* The exact interface between calculated-history accounting and the checked
   LP certificate.  The remaining premises are semantic interfaces, not
   axioms: a concrete machine instantiation must construct the history and
   traversal vector and prove their containment. *)
From Stdlib Require Import List ZArith QArith Lia.
From WcetProof Require Import Certificate Flow.
Set Implicit Arguments.

Section Composition.
  Context {CalculatedState Label : Type}.
  Variable calculated_step : CalculatedState -> Label -> CalculatedState -> Prop.
  Variable clock : CalculatedState -> Z.
  Variable charge : Label -> Z.
  Hypothesis local_charge_sound : forall s label t,
    calculated_step s label t -> (clock t - clock s <= charge label)%Z.

  Theorem checked_flow_bounds_covering_history
      g w s labels t (traversals : nat -> Q) actual_elapsed :
    check_flow g w = true ->
    calculated_path calculated_step s labels t ->
    (actual_elapsed <= clock t - clock s)%Z ->
    flow_feasible g traversals ->
    (inject_Z (charge_sum charge labels) <= flow_objective g traversals)%Q ->
    (inject_Z actual_elapsed <= flow_claimed w)%Q.
  Proof.
    intros Hcheck Hpath Hdom Hfeasible Hcharge.
    destruct (checked_flow_sound _ _ Hcheck) as [_ [_ Hupper]].
    pose proof (@charge_telescoping CalculatedState Label calculated_step
      clock charge local_charge_sound s labels t Hpath) as Htel.
    assert (actual_elapsed <= charge_sum charge labels)%Z as Htime by lia.
    rewrite Zle_Qle in Htime.
    eapply Qle_trans; [exact Htime |].
    eapply Qle_trans; [exact Hcharge |].
    exact (Hupper traversals Hfeasible).
  Qed.

  Theorem checked_flow_bounds_completed_covering_history
      g w s labels t (traversals : nat -> Q) graph_charge actual_elapsed :
    check_flow g w = true ->
    calculated_path calculated_step s labels t ->
    (actual_elapsed <= clock t - clock s)%Z ->
    flow_prefix g (flow_exit g) traversals graph_charge ->
    (forall i, (i < flow_size g)%nat ->
      (traversals i <= inject_Z (flow_capacity (flow_edge_at g i)))%Q) ->
    (inject_Z (charge_sum charge labels) <= graph_charge)%Q ->
    (inject_Z actual_elapsed <= flow_claimed w)%Q.
  Proof.
    intros Hcheck Hpath Hdom Hflow Hcapacities Hcharge.
    pose proof (@charge_telescoping CalculatedState Label calculated_step
      clock charge local_charge_sound s labels t Hpath) as Htel.
    assert (actual_elapsed <= charge_sum charge labels)%Z as Htime by lia.
    rewrite Zle_Qle in Htime.
    eapply Qle_trans; [exact Htime |].
    eapply Qle_trans; [exact Hcharge |].
    eapply checked_flow_bounds_completed_path; eauto.
  Qed.
End Composition.

Print Assumptions checked_flow_bounds_covering_history.
