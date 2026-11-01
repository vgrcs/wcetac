(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Preservation of the executable ordinary core's representation conditions.
   The statement quantifies over every admitted input, including unreachable
   ones; no producer provenance or postcondition is assumed.

   This is not yet full machine-semantic well-formedness: phase/age order,
   captured-operand and snapshot provenance, full LRU cardinality, valid source
   exits and the loader/CFG correspondence remain separate obligations. The
   existing cache predicate checks resident ages and immutable values only.
   Successful transition preservation also does not imply next-step progress. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundFacts MachineRoundValues
  MachineRoundStructure MachineRoundCache.

Definition machine_round_representation_wf model core :=
  machine_round_core_admitted model core = true /\ machine_round_caches_wf model core.

Theorem machine_prepare_round_admitted model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_core_admitted model (machine_round_prepared_after prepared) = true.
Proof.
  intros Hprepare.
  destruct (machine_prepare_round_inputs _ _ _ Hprepare) as [_ [Hbefore _]].
  destruct (machine_prepare_round_values _ _ _ Hprepare) as [Hregisters Hslots].
  pose proof (machine_prepare_round_structure _ _ _ Hprepare) as Hstructure.
  pose proof (machine_prepare_round_service _ _ _ Hprepare) as Hservice.
  unfold machine_round_core_admitted in Hbefore |- *.
  unfold machine_round_structural_admitted in Hstructure.
  rewrite Hservice,Hregisters,Hslots.
  rewrite !andb_true_iff in *; tauto.
Qed.

Theorem machine_round_initial_representation_wf model registers entry :
  machine_round_file_admitted registers = true ->
  machine_round_representation_wf model (machine_round_initial model registers entry).
Proof.
  intros Hfile; split.
  - apply machine_round_initial_admitted; exact Hfile.
  - apply machine_round_initial_caches_wf.
Qed.

Theorem machine_prepare_round_representation_wf model core prepared :
  machine_round_representation_wf model core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_representation_wf model (machine_round_prepared_after prepared).
Proof.
  intros [_ Hcaches] Hprepare; split.
  - exact (machine_prepare_round_admitted _ _ _ Hprepare).
  - exact (machine_prepare_round_caches_wf _ _ _ Hcaches Hprepare).
Qed.

(* Admission is a representation property. These theorems deliberately do not
   replace the stronger history invariant used by LR timing or assert that a
   structurally admitted alternative arose from initialization. *)
Theorem machine_prepare_round_preserves_slot_identity model core prepared slot task :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In slot (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) ->
  slot = RoundActive task ->
  round_core_task_sequential_pc task =
    (occurrence_address (round_core_task_occurrence task) + 4)%Z /\
  (occurrence_number (round_core_task_occurrence task) <
    round_core_next_issue (machine_round_prepared_after prepared))%nat.
Proof.
  intros Hprepare Hin ->.
  pose proof (machine_round_admitted_slots _ _ (machine_prepare_round_admitted _ _ _ Hprepare)) as Hslots.
  apply forallb_forall with (x := RoundActive task) in Hslots; [|exact Hin].
  exact (machine_round_task_admitted_pc _ _ _ Hslots).
Qed.

Print Assumptions machine_prepare_round_admitted.
Print Assumptions machine_round_initial_representation_wf.
Print Assumptions machine_prepare_round_representation_wf.
Print Assumptions machine_prepare_round_preserves_slot_identity.
