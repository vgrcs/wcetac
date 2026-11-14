(* SPDX-License-Identifier: BSD-3-Clause
   Coordinate interface for the local pipeline. Source position is independent
   of occurrence names. This is not yet a transition bisimulation. *)
From Stdlib Require Import List Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore
 MachineRetirement MachineProgram CollectingSlots.
Import ListNotations.
Set Implicit Arguments.

Definition round_rename_task f task := MachineRoundTask
 (rename_occurrence f (round_core_task_occurrence task))
 (round_core_task_sequential_pc task) (round_core_task_phase task)
 (round_core_task_operands task) (round_core_task_results task) (round_core_task_cache task).
Definition round_rename_slot f slot := match slot with
 | RoundReusable reuse => RoundReusable reuse
 | RoundActive task => RoundActive (round_rename_task f task) end.
Definition round_rename_slots f slots := MachineRoundSlots
 (round_rename_slot f (round_core_slot0 slots))
 (round_rename_slot f (round_core_slot1 slots))
 (round_rename_slot f (round_core_slot2 slots)).
Definition round_rename_core f core := MachineRoundCore
 (round_core_registers core) (round_core_fetch_pc core)
 (round_rename_slots f (round_core_slots core)) (f (round_core_next_issue core))
 (round_core_next_request core) (round_core_cache core) (round_core_service core).

Record positioned_round := PositionedRound {
 positioned_source_index : nat;
 positioned_core : machine_round_core
}.
Definition positioned_cursor program state :=
 (positioned_source_index state <= length (machine_program_code program))%nat /\
 round_core_fetch_pc (positioned_core state) =
 machine_program_address program (positioned_source_index state).
Definition positioned_rename f state := PositionedRound
 (positioned_source_index state) (round_rename_core f (positioned_core state)).
Definition positioned_legacy core := PositionedRound (round_core_next_issue core) core.

Theorem positioned_legacy_cursor program core :
 positioned_cursor program (positioned_legacy core) <-> machine_program_cursor program core.
Proof. reflexivity. Qed.
Theorem positioned_rename_cursor program f state :
 positioned_cursor program (positioned_rename f state) <-> positioned_cursor program state.
Proof. reflexivity. Qed.
Theorem round_rename_instruction model f occurrence :
 machine_round_instruction model (rename_occurrence f occurrence) =
 machine_round_instruction model occurrence.
Proof. unfold machine_round_instruction, retirement_lookup.
 rewrite rename_preserves_pc. reflexivity. Qed.
Theorem round_rename_capture core f occurrence :
 machine_round_capture (round_rename_core f core) (rename_occurrence f occurrence) =
 machine_round_capture core occurrence.
Proof. unfold machine_round_capture. rewrite rename_preserves_pc. reflexivity. Qed.

Definition collecting_rename_task f task := CollectingTask
 (rename_occurrence f (collecting_task_occurrence task))
 (collecting_task_sequential_pc task) (collecting_task_phase task)
 (collecting_task_operands task) (collecting_task_results task) (collecting_task_cache task).
Definition collecting_rename_slot f slot := match slot with
 | CollectingReusable reuse => CollectingReusable reuse
 | CollectingActive task => CollectingActive (collecting_rename_task f task) end.
Definition collecting_rename_slots f slots := CollectingSlots
 (collecting_rename_slot f (collecting_slot0 slots))
 (collecting_rename_slot f (collecting_slot1 slots))
 (collecting_rename_slot f (collecting_slot2 slots)).
Definition collecting_rename_core f core := CollectingCore
 (collecting_registers core) (collecting_fetch_pc core)
 (collecting_rename_slots f (collecting_core_slots core)) (f (collecting_next_issue core))
 (collecting_next_request core) (collecting_cache core).

Theorem collecting_rename_task_contains f a c :
 collecting_task_gamma a c ->
 collecting_task_gamma (collecting_rename_task f a) (round_rename_task f c).
Proof. intros H; destruct H as [Ho Hp Hph Hop Hr Hcache]; constructor; simpl; auto. now rewrite Ho. Qed.
Theorem collecting_rename_slot_contains f a c :
 collecting_slot_gamma a c ->
 collecting_slot_gamma (collecting_rename_slot f a) (round_rename_slot f c).
Proof. intros H; destruct H; simpl; constructor. now apply collecting_rename_task_contains. Qed.
Theorem collecting_rename_slots_contains f a c :
 collecting_slots_gamma a c ->
 collecting_slots_gamma (collecting_rename_slots f a) (round_rename_slots f c).
Proof. intros H; destruct H; constructor; simpl; now apply collecting_rename_slot_contains. Qed.
Theorem collecting_rename_core_contains f a c :
 collecting_core_gamma a c ->
 collecting_core_gamma (collecting_rename_core f a) (round_rename_core f c).
Proof.
 intros H; destruct H as [Hr Hp Hs Hi Hq Hc]; constructor; simpl; auto.
 - now apply collecting_rename_slots_contains.
Qed.

(* A legal naming map must also preserve order on live names and the fresh
   name. Containment alone does not authorize collapsing identities. *)
Definition round_live_names core := flat_map (fun slot => match slot with
 | RoundReusable _ => []
 | RoundActive task => [occurrence_number (round_core_task_occurrence task)] end)
 (machine_round_slot_list (round_core_slots core)).
Definition round_naming_support core := round_core_next_issue core :: round_live_names core.
Definition round_name_order f core := forall i j,
 In i (round_naming_support core) -> In j (round_naming_support core) ->
 (i < j)%nat -> (f i < f j)%nat.
Theorem round_name_injective f core : round_name_order f core ->
 forall i j, In i (round_naming_support core) -> In j (round_naming_support core) ->
 f i = f j -> i = j.
Proof. intros H i j Hi Hj Heq. destruct (Nat.lt_trichotomy i j) as [Hlt|[->|Hlt]];
 [pose proof (H i j Hi Hj Hlt)|reflexivity|pose proof (H j i Hj Hi Hlt)]; lia. Qed.
Theorem round_name_owner f core i j : round_name_order f core ->
 In i (round_naming_support core) -> In j (round_naming_support core) ->
 (f i = f j <-> i = j).
Proof. intros H Hi Hj; split; [now apply (round_name_injective H Hi Hj)|congruence]. Qed.

Print Assumptions collecting_rename_core_contains.
Print Assumptions round_name_owner.

Definition round_canonical_names core := occurrence_rank (round_naming_support core).
Theorem round_canonical_order core : round_name_order (round_canonical_names core) core.
Proof. intros i j Hi Hj Hlt. now apply occurrence_rank_strict. Qed.

Theorem round_rename_slot_reservations model f slot :
 machine_round_slot_reservations model (round_rename_slot f slot) =
 machine_round_slot_reservations model slot.
Proof.
 destruct slot as [reuse|task]; [reflexivity|].
 unfold machine_round_slot_reservations; simpl.
 destruct (round_core_task_phase task); try reflexivity;
 now rewrite round_rename_instruction.
Qed.
Theorem round_rename_reservations model f core :
 machine_round_reservations model (round_rename_core f core) =
 machine_round_reservations model core.
Proof.
 unfold machine_round_reservations, machine_round_slot_list; simpl.
 now rewrite !round_rename_slot_reservations.
Qed.
Theorem round_rename_dependencies model f core instruction :
 machine_round_dependencies_clear model (round_rename_core f core) instruction =
 machine_round_dependencies_clear model core instruction.
Proof. unfold machine_round_dependencies_clear. now rewrite round_rename_reservations. Qed.

Print Assumptions round_canonical_order.
Print Assumptions round_rename_dependencies.
