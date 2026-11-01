(* SPDX-License-Identifier: BSD-3-Clause *)
(* Integrality is a mathematical consequence of the reconstructed bounded
   network LP.  The sparse consumer continues to accept exact fractional
   primal/dual witnesses and performs no integer optimization. *)
From Stdlib Require Import ZArith QArith.
From WcetProof Require Import Flow FlowArray FlowIntegral.

Theorem checked_flow_array_has_integral_optimum g w :
  check_flow_array g w = true ->
  exists z : nat -> Z,
    flow_feasible g (fun i => inject_Z (z i)) /\
    Qeq (flow_objective g (fun i => inject_Z (z i))) (flow_array_claimed w).
Proof.
  intro Hcheck.
  pose proof (checked_flow_array_graph g w Hcheck) as Hg.
  destruct (checked_flow_array_sound g w Hcheck) as [Hp [Hclaim Hbound]].
  destruct (graph_integral_maximum Hg (ex_intro _ (flow_array_x w) Hp))
    as [z [Hz Hmax]].
  exists z; split; [exact Hz|].
  apply Qle_antisym.
  - apply Hbound; exact Hz.
  - setoid_rewrite Hclaim. apply Hmax; exact Hp.
Qed.

Print Assumptions checked_flow_array_has_integral_optimum.

Theorem checked_flow_indexed_has_integral_optimum g w :
  check_flow_indexed g w = true ->
  exists z : nat -> Z,
    flow_feasible g (fun i => inject_Z (z i)) /\
    Qeq (flow_objective g (fun i => inject_Z (z i))) (flow_claimed w).
Proof.
  intro Hcheck.
  destruct (check_flow_indexed_array_acceptance g w Hcheck)
    as [a [Hconvert [Ha Hclaim]]].
  rewrite <- Hclaim.
  apply checked_flow_array_has_integral_optimum; exact Ha.
Qed.

Print Assumptions checked_flow_indexed_has_integral_optimum.
