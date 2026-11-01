(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Structural preservation is for arbitrary admitted annotations, including
   sparse occurrence numbers and incoming Done/MEM combinations. No producer
   reachability or recomputed least invariant is part of these fixtures. *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore
  MachineBlockingTests MachineRoundStructure.
Import ListNotations.
Local Open Scope Z_scope.

Definition mrs_done_and_mem := MachineRoundCore mb_registers 12
  (MachineRoundSlots (RoundActive mb_retiring_task)
    (RoundReusable RoundOldDone) (RoundReusable RoundReady))
  1%nat 1%nat mb_warm_cache (round_core_service mb_retiring).
Definition mrs_prepared core := match machine_prepare_round mb_model core with
| RoundCoreSuccess prepared => prepared
| RoundCoreUnknown _ => MachineRoundPrepared core core None [] end.

Example mrs_incoming_done_and_mem_is_admitted :
  machine_round_core_admitted mb_model mrs_done_and_mem = true.
Proof. vm_compute; reflexivity. Qed.
Example mrs_old_done_has_priority_over_ready :
  machine_round_reuse_index (round_core_slots mrs_done_and_mem) = Some 1%nat.
Proof. vm_compute; reflexivity. Qed.
Example mrs_absent_image_consumes_old_done_while_mem_retires :
  round_core_slots (machine_round_prepared_after (mrs_prepared mrs_done_and_mem)) =
    MachineRoundSlots (RoundReusable RoundOldDone) (RoundReusable RoundReady) (RoundReusable RoundReady).
Proof. vm_compute; reflexivity. Qed.
Example mrs_retirement_and_empty_issue_preserve_structure :
  machine_round_structural_admitted (machine_round_prepared_after (mrs_prepared mrs_done_and_mem)) = true /\
  machine_round_live_ids_bounded (machine_round_prepared_after (mrs_prepared mrs_done_and_mem)) = true.
Proof. apply machine_prepare_round_structure_and_freshness with (model := mb_model) (core := mrs_done_and_mem).
  vm_compute; reflexivity. Qed.

Definition mrs_di serial := MachineRoundTask (InstructionOccurrence serial 0) 4 RoundDI
  mb_registers [] mb_warm_cache.
Definition mrs_sparse := MachineRoundCore mb_registers 4
  (MachineRoundSlots (RoundActive (mrs_di 8)) (RoundActive (mrs_di 3)) (RoundReusable RoundReady))
  10%nat 0%nat mb_warm_cache (round_core_service mb_initial).
Example mrs_sparse_unordered_live_identifiers_are_admitted :
  machine_round_core_admitted mb_model mrs_sparse = true.
Proof. vm_compute; reflexivity. Qed.
Example mrs_sparse_decode_selects_oldest_identifier :
  machine_round_decode_index (round_core_slots mrs_sparse) = Some 1%nat.
Proof. vm_compute; reflexivity. Qed.
Example mrs_sparse_publication_retains_both_old_identifiers_and_one_fresh_identifier :
  flat_map machine_round_slot_id
    (machine_round_slot_list (round_core_slots (machine_round_prepared_after (mrs_prepared mrs_sparse)))) =
    [8%nat;3%nat;10%nat].
Proof. vm_compute; reflexivity. Qed.
Example mrs_sparse_publication_keeps_one_ex_and_one_new_miss :
  map (machine_round_is_phase RoundEX)
    (machine_round_slot_list (round_core_slots (machine_round_prepared_after (mrs_prepared mrs_sparse)))) =
    [false;true;false] /\
  map (machine_round_is_phase RoundMissFI)
    (machine_round_slot_list (round_core_slots (machine_round_prepared_after (mrs_prepared mrs_sparse)))) =
    [false;false;true].
Proof. vm_compute; split; reflexivity. Qed.
Example mrs_sparse_success_preserves_structure_without_reachability_evidence :
  machine_round_structural_admitted (machine_round_prepared_after (mrs_prepared mrs_sparse)) = true /\
  machine_round_live_ids_bounded (machine_round_prepared_after (mrs_prepared mrs_sparse)) = true.
Proof. apply machine_prepare_round_structure_and_freshness with (model := mb_model) (core := mrs_sparse).
  vm_compute; reflexivity. Qed.

Definition mrs_duplicate := MachineRoundCore mb_registers 4
  (MachineRoundSlots (RoundActive (mrs_di 3)) (RoundActive (mrs_di 3)) (RoundReusable RoundReady))
  10%nat 0%nat mb_warm_cache (round_core_service mb_initial).
Example mrs_duplicate_identifiers_are_not_admitted :
  machine_prepare_round mb_model mrs_duplicate = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; reflexivity. Qed.
Definition mrs_exhausted_freshness := MachineRoundCore mb_registers 4
  (MachineRoundSlots (RoundActive (mrs_di 10)) (RoundReusable RoundReady) (RoundReusable RoundReady))
  10%nat 0%nat mb_warm_cache (round_core_service mb_initial).
Example mrs_reusing_a_live_identifier_is_not_admitted :
  machine_prepare_round mb_model mrs_exhausted_freshness = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; reflexivity. Qed.

Print Assumptions mrs_retirement_and_empty_issue_preserve_structure.
Print Assumptions mrs_sparse_success_preserves_structure_without_reachability_evidence.
