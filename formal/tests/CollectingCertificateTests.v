(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Exact count/flow witnesses for the generated numeric invariant fixture.
   Witness generation is untrusted. No optimizer, determinant enumeration or
   producer proof is used when checking these concrete certificate values. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import Count Flow CountFlow Invariant CollectingInvariant
  CollectingInvariantTests LocalMachineProgram CollectingCertificate CollectingFiniteCertificate.
Import ListNotations.
Local Open Scope Q_scope.

Definition collecting_test_count_edges :=
  [CountEdge 0 1 (Some 0%nat); CountEdge 0 2 (Some 1%nat);
   CountEdge 1 3 (Some 2%nat); CountEdge 2 4 (Some 3%nat);
   CountEdge 3 5 (Some 4%nat); CountEdge 4 6 (Some 5%nat);
   CountEdge 5 7 (Some 6%nat); CountEdge 6 8 (Some 7%nat);
   CountEdge 8 9 (Some 8%nat)].
Definition collecting_test_count_graph := CountGraph 10 9 [0%nat] collecting_test_count_edges.

Definition collecting_test_count_row (traversed : list nat) :=
  map (fun dimension => if existsb (Nat.eqb dimension) traversed then 1%Z else 0%Z) (seq 0 9).
Definition collecting_test_count_witness := CountWitness
  (map collecting_test_count_row
    [[]; [0%nat]; [1%nat]; [0%nat;2%nat]; [1%nat;3%nat];
     [0%nat;2%nat;4%nat]; [1%nat;3%nat;5%nat]; [0%nat;2%nat;4%nat;6%nat];
     [1%nat;3%nat;5%nat;7%nat]; [1%nat;3%nat;5%nat;7%nat;8%nat]])
  (repeat 1%Z 9).

Definition collecting_test_projection := [0%nat;1%nat;2%nat;3%nat;4%nat;5%nat;6%nat;7%nat;8%nat;7%nat].
Definition collecting_test_flow_graph := FlowGraph 9 0 7
  [FlowEdge 0 1 1 1; FlowEdge 0 2 1 2;
   FlowEdge 1 3 1 1; FlowEdge 2 4 1 1;
   FlowEdge 3 5 1 1; FlowEdge 4 6 1 1;
   FlowEdge 5 7 1 1; FlowEdge 6 8 1 1;
   FlowEdge 8 7 1 1].
Definition collecting_test_flow_witness := FlowWitness (seq 0 9)
  [0;1;0;1;0;1;0;1;1]
  [6;3;4;2;3;1;2;0;1]
  [2;0;0;0;0;0;0;0;0]
  (repeat 0 9) 6.

Definition collecting_test_edge_references (index : nat) : option (list nat) :=
  nth_error [[0%nat;1%nat]; [2%nat]; [3%nat]; [4%nat]; [5%nat];
    [6%nat]; [7%nat]; []; [8%nat]; []] index.

Example collecting_fixture_count_inequalities_accept :
  check_count collecting_test_count_graph collecting_test_count_witness = true.
Proof. vm_compute. reflexivity. Qed.

Example collecting_fixture_all_transitions_are_counted :
  check_epsilon_rank collecting_test_count_graph (repeat 0%nat 10) = true.
Proof. vm_compute. reflexivity. Qed.

Example collecting_fixture_flow_projection_accepts :
  check_count_flow collecting_test_count_graph collecting_test_flow_graph
    collecting_test_projection = true.
Proof. vm_compute. reflexivity. Qed.

Example collecting_fixture_exact_lp_witness_accepts :
  check_flow collecting_test_flow_graph collecting_test_flow_witness = true.
Proof. vm_compute. reflexivity. Qed.

Example collecting_fixture_final_nodes_share_one_flow_exit :
  count_flow_project collecting_test_projection 7 = flow_exit collecting_test_flow_graph /\
  count_flow_project collecting_test_projection 9 = flow_exit collecting_test_flow_graph.
Proof. split; reflexivity. Qed.

Example collecting_fixture_capacities_are_checked_counter_bounds :
  count_flow_capacities collecting_test_count_graph collecting_test_count_witness collecting_test_flow_graph.
Proof.
  split; [reflexivity|]. intros index Hindex. change (index < 9)%nat in Hindex.
  do 9 (destruct index as [|index]; [reflexivity|]). lia.
Qed.

Definition collecting_test_fractional_dual := FlowWitness (seq 0 9)
  [0;1;0;1;0;1;0;1;1]
  (map (fun potential => potential + (1#2)) [6;3;4;2;3;1;2;0;1])
  [2;0;0;0;0;0;0;0;0]
  (repeat 0 9) 6.

Example collecting_fixture_fractional_exact_dual_accepts :
  check_flow collecting_test_flow_graph collecting_test_fractional_dual = true.
Proof. vm_compute. reflexivity. Qed.

Example collecting_fixture_unjustified_zero_capacity_fails :
  check_count collecting_test_count_graph
    (CountWitness (count_rows collecting_test_count_witness)
      [1%Z;0%Z;1%Z;1%Z;1%Z;1%Z;1%Z;1%Z;1%Z]) = false.
Proof. vm_compute. reflexivity. Qed.

Example collecting_fixture_understated_lp_claim_fails :
  check_flow collecting_test_flow_graph
    (FlowWitness (flow_columns collecting_test_flow_witness)
      (flow_primal collecting_test_flow_witness) (flow_potential collecting_test_flow_witness)
      (flow_lower collecting_test_flow_witness) (flow_upper collecting_test_flow_witness) 5) = false.
Proof. vm_compute. reflexivity. Qed.

Example collecting_fixture_negative_dual_multiplier_fails :
  check_flow collecting_test_flow_graph
    (FlowWitness (flow_columns collecting_test_flow_witness)
      (flow_primal collecting_test_flow_witness) (flow_potential collecting_test_flow_witness)
      [-1;0;0;0;0;0;0;0;0] (flow_upper collecting_test_flow_witness) 6) = false.
Proof. vm_compute. reflexivity. Qed.

Example collecting_fixture_duplicate_column_permutation_fails :
  check_flow collecting_test_flow_graph
    (FlowWitness [0%nat;0%nat;2%nat;3%nat;4%nat;5%nat;6%nat;7%nat;8%nat]
      (flow_primal collecting_test_flow_witness) (flow_potential collecting_test_flow_witness)
      (flow_lower collecting_test_flow_witness) (flow_upper collecting_test_flow_witness) 6) = false.
Proof. vm_compute. reflexivity. Qed.

Definition collecting_test_certificate := CollectingCertificate invariant_test_evidence
  collecting_test_count_graph collecting_test_count_witness collecting_test_flow_graph
  collecting_test_flow_witness collecting_test_projection collecting_test_edge_references.

Definition collecting_test_certificate_with_flow graph witness :=
  CollectingCertificate invariant_test_evidence collecting_test_count_graph
    collecting_test_count_witness graph witness collecting_test_projection collecting_test_edge_references.

Definition collecting_test_certificate_with_evidence evidence references :=
  CollectingCertificate evidence collecting_test_count_graph collecting_test_count_witness
    collecting_test_flow_graph collecting_test_flow_witness collecting_test_projection references.

Example collecting_full_certificate_accepts :
  check_collecting_certificate invariant_test_program invariant_test_parameters
    invariant_test_required_registers collecting_test_certificate = true.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_returns_six :
  collecting_check invariant_test_program invariant_test_parameters
    invariant_test_required_registers collecting_test_certificate = CollectingAccepted 6.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_fractional_dual_accepts :
  collecting_check invariant_test_program invariant_test_parameters invariant_test_required_registers
    (collecting_test_certificate_with_flow collecting_test_flow_graph collecting_test_fractional_dual) =
      CollectingAccepted 6.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_rejects_missing_edge_reference :
  collecting_check invariant_test_program invariant_test_parameters invariant_test_required_registers
    (collecting_test_certificate_with_evidence invariant_test_evidence
      (fun index => if Nat.eqb index 0 then Some [0%nat] else collecting_test_edge_references index)) =
    CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_rejects_wrong_edge_binding :
  collecting_check invariant_test_program invariant_test_parameters invariant_test_required_registers
    (collecting_test_certificate_with_evidence invariant_test_evidence
      (fun index => if Nat.eqb index 0 then Some [1%nat;0%nat] else collecting_test_edge_references index)) =
    CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_rejects_false_terminal :
  collecting_check invariant_test_program invariant_test_parameters invariant_test_required_registers
    (collecting_test_certificate_with_evidence
      (invariant_test_change_row invariant_test_evidence 1 [])
      (fun index => if Nat.eqb index 1 then Some [] else collecting_test_edge_references index)) =
    CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_rejects_understated_clock :
  collecting_check invariant_test_program invariant_test_parameters invariant_test_required_registers
    (collecting_test_certificate_with_evidence
      (invariant_test_change_annotation invariant_test_evidence 1
        (fun annotation => (fst annotation, 0%Q))) collecting_test_edge_references) =
    CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Definition collecting_test_undercharged_graph := FlowGraph 9 0 7
  [FlowEdge 0 1 1 1; FlowEdge 0 2 1 1;
   FlowEdge 1 3 1 1; FlowEdge 2 4 1 1;
   FlowEdge 3 5 1 1; FlowEdge 4 6 1 1;
   FlowEdge 5 7 1 1; FlowEdge 6 8 1 1;
   FlowEdge 8 7 1 1].
Definition collecting_test_undercharged_witness := FlowWitness (seq 0 9)
  [0;1;0;1;0;1;0;1;1] [5;3;4;2;3;1;2;0;1]
  [1;0;0;0;0;0;0;0;0] (repeat 0 9) 5.

Example collecting_undercharged_lp_is_algebraically_valid :
  check_flow collecting_test_undercharged_graph collecting_test_undercharged_witness = true.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_rejects_undercharged_valid_lp :
  collecting_check invariant_test_program invariant_test_parameters invariant_test_required_registers
    (collecting_test_certificate_with_flow collecting_test_undercharged_graph
      collecting_test_undercharged_witness) = CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_rejects_unjustified_capacity :
  collecting_check invariant_test_program invariant_test_parameters invariant_test_required_registers
    (CollectingCertificate invariant_test_evidence collecting_test_count_graph
      (CountWitness (count_rows collecting_test_count_witness)
        [1%Z;0%Z;1%Z;1%Z;1%Z;1%Z;1%Z;1%Z;1%Z])
      collecting_test_flow_graph collecting_test_flow_witness collecting_test_projection
      collecting_test_edge_references) = CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_rejects_changed_program :
  collecting_check
    (MachineProgram.MachineProgram 0
      [MachineInstructions.MachineMove RegisterIdentity.R0 (MachineInstructions.MachineConstant 9)])
    invariant_test_parameters invariant_test_required_registers collecting_test_certificate =
      CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_rejects_changed_delay :
  collecting_check invariant_test_program (LocalMachineParameters 2 3)
    invariant_test_required_registers collecting_test_certificate = CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_negative_delay_is_unknown :
  collecting_check invariant_test_program (LocalMachineParameters 2 (-1))
    invariant_test_required_registers collecting_test_certificate = CollectingUnknown.
Proof. vm_compute. reflexivity. Qed.

Example collecting_full_certificate_bounds_every_maximal_run before labels after :
  collecting_initial_states invariant_test_program invariant_test_parameters
    invariant_test_required_registers before ->
  local_machine_path invariant_test_program invariant_test_parameters before labels after ->
  local_machine_maximal invariant_test_program invariant_test_parameters after ->
  local_machine_terminal invariant_test_program after = true /\ snd after <= 6.
Proof.
  apply (collecting_certificate_maximal_bound invariant_test_program invariant_test_parameters
    invariant_test_required_registers collecting_test_certificate before labels after).
  exact collecting_full_certificate_accepts.
Qed.

Example collecting_full_certificate_excludes_infinite_runs states labels :
  collecting_initial_states invariant_test_program invariant_test_parameters
    invariant_test_required_registers (states 0%nat) ->
  ~ (forall index, local_machine_step invariant_test_program invariant_test_parameters
      (states index) (labels index) (states (S index))).
Proof.
  apply (collecting_certificate_no_infinite_run invariant_test_program invariant_test_parameters
    invariant_test_required_registers collecting_test_certificate states labels).
  exact collecting_full_certificate_accepts.
Qed.

(* Freeze the untrusted fixture at proof-build time. Extraction contains
   immutable finite data, not the fuel search or reference-search generator.
   The public typed kernel boundary accepts only this finite record shape. *)
Definition collecting_test_finite_program := Eval vm_compute in invariant_test_program.
Definition collecting_test_finite_parameters := Eval vm_compute in invariant_test_parameters.
Definition collecting_test_finite_registers := Eval vm_compute in invariant_test_required_registers.
Definition collecting_test_frozen_annotations := Eval vm_compute in invariant_test_annotations.
Definition collecting_test_frozen_coverage := Eval vm_compute in
  map (fun index => match coverage_at invariant_test_evidence index with
    | Some row => row | None => [] end) (seq 0 10).
Definition collecting_test_frozen_edges := Eval vm_compute in
  map (fun index => match collecting_test_edge_references index with
    | Some row => row | None => [] end) (seq 0 10).
Definition collecting_test_finite_certificate := Eval vm_compute in
  CollectingFiniteCertificate 0 collecting_test_frozen_annotations collecting_test_frozen_coverage
    collecting_test_frozen_edges collecting_test_count_graph collecting_test_count_witness
    collecting_test_flow_graph collecting_test_flow_witness collecting_test_projection.
Definition collecting_test_finite_fractional_certificate := Eval vm_compute in
  CollectingFiniteCertificate 0 collecting_test_frozen_annotations collecting_test_frozen_coverage
    collecting_test_frozen_edges collecting_test_count_graph collecting_test_count_witness
    collecting_test_flow_graph collecting_test_fractional_dual collecting_test_projection.
Definition collecting_test_finite_undercharged_certificate := Eval vm_compute in
  CollectingFiniteCertificate 0 collecting_test_frozen_annotations collecting_test_frozen_coverage
    collecting_test_frozen_edges collecting_test_count_graph collecting_test_count_witness
    collecting_test_undercharged_graph collecting_test_undercharged_witness collecting_test_projection.

Example collecting_frozen_finite_certificate_accepts :
  collecting_check_finite collecting_test_finite_program collecting_test_finite_parameters
    collecting_test_finite_registers collecting_test_finite_certificate = CollectingAccepted 6.
Proof. vm_compute. reflexivity. Qed.

Example collecting_frozen_fractional_certificate_accepts :
  collecting_check_finite collecting_test_finite_program collecting_test_finite_parameters
    collecting_test_finite_registers collecting_test_finite_fractional_certificate = CollectingAccepted 6.
Proof. vm_compute. reflexivity. Qed.

Example collecting_frozen_undercharged_certificate_is_invalid :
  collecting_check_finite collecting_test_finite_program collecting_test_finite_parameters
    collecting_test_finite_registers collecting_test_finite_undercharged_certificate = CollectingInvalidEvidence.
Proof. vm_compute. reflexivity. Qed.

Print Assumptions collecting_fixture_count_inequalities_accept.
Print Assumptions collecting_fixture_exact_lp_witness_accepts.
Print Assumptions collecting_full_certificate_bounds_every_maximal_run.
Print Assumptions collecting_full_certificate_excludes_infinite_runs.
Print Assumptions collecting_frozen_finite_certificate_accepts.
