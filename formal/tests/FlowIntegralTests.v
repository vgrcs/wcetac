(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import Lists.List ZArith QArith.
From WcetProof Require Import Flow FlowArray FlowIntegral FlowArrayIntegral.
Import ListNotations.
Open Scope Q_scope.

Definition fractional_network := FlowGraph 3 0 2
  [FlowEdge 0 1 1 1; FlowEdge 1 2 1 2; FlowEdge 0 2 1 3].
Definition fractional_witness := FlowWitness [0%nat; 1%nat; 2%nat]
  [1#2; 1#2; 1#2] [3; 2; 0] [0; 0; 0] [0; 0; 0] 3.

Example fractional_submitted_primal_is_accepted :
  check_flow fractional_network fractional_witness = true.
Proof. vm_compute; reflexivity. Qed.

Example fractional_certificate_establishes_an_integer_optimum :
  exists z : nat -> Z,
    flow_feasible fractional_network (fun i => inject_Z (z i)) /\
    Qeq (flow_objective fractional_network (fun i => inject_Z (z i))) 3.
Proof.
  apply (@checked_flow_has_integral_optimum fractional_network fractional_witness).
  exact fractional_submitted_primal_is_accepted.
Qed.

(* Parallel arcs, a self-loop, and a nonidentity column permutation. *)
Definition parallel_loop_network := FlowGraph 2 0 1
  [FlowEdge 0 1 1 3; FlowEdge 0 1 1 3; FlowEdge 0 0 2 4].
Definition parallel_loop_witness := FlowWitness [2%nat; 0%nat; 1%nat]
  [1#2; 2; 1#2] [3; 0] [0; 0; 0] [0; 0; 4] 11.
Example sparse_fractional_parallel_loop_accepts :
  check_flow_indexed parallel_loop_network parallel_loop_witness = true.
Proof. vm_compute; reflexivity. Qed.
Example sparse_fractional_parallel_loop_has_integer_optimum :
  exists z : nat -> Z,
    flow_feasible parallel_loop_network (fun i => inject_Z (z i)) /\
    Qeq (flow_objective parallel_loop_network (fun i => inject_Z (z i))) 11.
Proof.
  apply (@checked_flow_indexed_has_integral_optimum parallel_loop_network parallel_loop_witness).
  exact sparse_fractional_parallel_loop_accepts.
Qed.
