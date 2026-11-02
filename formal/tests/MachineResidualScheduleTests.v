(* SPDX-License-Identifier: BSD-3-Clause
   Residual scheduling witnesses; no LR timing bound or whole-machine
   correspondence is inferred from these computations. *)
From Stdlib Require Import List Bool Arith Sorting.Permutation.
From WcetProof Require Import MachineRoundCore MachineResidualSeed MachineResidualSeedTests
  MachineResidualSchedule.
Import ListNotations.
Local Open Scope nat_scope.
Definition residual_test_resources (_ : nat) := [0].

Example residual_seed_mem_entry_does_not_invent_second_fetch :
  let first := machine_residual_step residual_test_resources (Some true)
      (machine_residual_view residual_test_core) in
  residual_issue first = Some 1 /\ residual_retires first = [0] /\
  residual_live (residual_after first) = [(1,RoundMissFI)] /\
  residual_issue (machine_residual_step residual_test_resources (Some true) (residual_after first)) = Some 2.
Proof. vm_compute; repeat split; reflexivity. Qed.
Example residual_permuted_three_di_selects_oldest :
  let prepared := machine_residual_step residual_test_resources (Some false)
    (MachineResidualState [(2,RoundDI);(0,RoundDI);(1,RoundDI)] 3) in
  residual_issue prepared = None /\ residual_decode prepared = Some 0 /\
  residual_live (residual_after prepared) = [(2,RoundDI);(0,RoundEX);(1,RoundDI)].
Proof. vm_compute; repeat split; reflexivity. Qed.
Example residual_incoming_mem_blocks_until_next_round :
  let first := machine_residual_step residual_test_resources None
    (MachineResidualState [(0,RoundMEM);(1,RoundDI)] 2) in
  residual_decode first = None /\ residual_retires first = [0] /\
  residual_decode (machine_residual_step residual_test_resources None (residual_after first)) = Some 1.
Proof. vm_compute; repeat split; reflexivity. Qed.
Example residual_retirement_does_not_free_same_round_capacity :
  let first := machine_residual_step residual_test_resources (Some false)
    (MachineResidualState [(0,RoundMEM);(1,RoundDI);(2,RoundDI)] 3) in
  residual_issue first = None /\ residual_retires first = [0] /\
  residual_issue (machine_residual_step residual_test_resources (Some false) (residual_after first)) = Some 3.
Proof. vm_compute; repeat split; reflexivity. Qed.
Example residual_unknown_cache_hit_cannot_use_clock_erasure_alone :
  let state := MachineResidualState [] 0 in
  residual_live (residual_after (machine_residual_step residual_test_resources (Some false) state)) = [(0,RoundDI)] /\
  residual_live (residual_after (machine_residual_step residual_test_resources (Some true) state)) = [(0,RoundMissFI)].
Proof. vm_compute; split; reflexivity. Qed.
Example residual_exhausted_source_still_drains_mem :
  let prepared := machine_residual_step residual_test_resources None
    (MachineResidualState [(7,RoundMEM)] 8) in
  residual_issue prepared = None /\ residual_retires prepared = [7] /\
  residual_live (residual_after prepared) = [] /\ residual_next_issue (residual_after prepared) = 8.
Proof. vm_compute; repeat split; reflexivity. Qed.
Example residual_slot_permutation_preserves_observations :
  machine_residual_prepared_equivalent
    (machine_residual_step residual_test_resources (Some false)
      (MachineResidualState [(0,RoundMEM);(1,RoundDI)] 2))
    (machine_residual_step residual_test_resources (Some false)
      (MachineResidualState [(1,RoundDI);(0,RoundMEM)] 2)).
Proof. apply machine_residual_step_permutation. split; [reflexivity|apply perm_swap]. Qed.
