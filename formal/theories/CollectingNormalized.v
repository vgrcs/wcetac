(* SPDX-License-Identifier: BSD-3-Clause
   Explicit source positions and clock-free normalized certificate inclusion.
   This interface does not yet replace the consumer's transition graph. *)
From Stdlib Require Import List Bool Arith.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore
 MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition
 CollectingSlots CollectingFinite CollectingReification.
Import ListNotations.
Set Implicit Arguments.

Definition collecting_slot_names slot := match slot with
 | CollectingReusable _ => []
 | CollectingActive task => [occurrence_number (collecting_task_occurrence task)] end.
Definition collecting_naming_support core := collecting_next_issue core ::
 flat_map collecting_slot_names (collecting_slot_list (collecting_core_slots core)).
Definition collecting_normalize_names core :=
 collecting_rename_core (occurrence_rank (collecting_naming_support core)) core.
Definition round_normalize_names core := round_rename_core (round_canonical_names core) core.

Lemma collecting_slot_names_same a c : collecting_slot_gamma a c ->
 collecting_slot_names a = machine_round_slot_id c.
Proof. intro H; destruct H; [reflexivity|]. simpl. now rewrite (collecting_task_occurrence_same _ _ H). Qed.
Theorem collecting_naming_support_same a c : collecting_core_gamma a c ->
 collecting_naming_support a = round_naming_support c.
Proof.
 intro H. unfold collecting_naming_support, round_naming_support, round_live_names,
 collecting_slot_list, machine_round_slot_list.
 destruct H as [Hr Hp Hs Hi Hq Hcache]; destruct Hs as [H0 H1 H2].
 cbn [flat_map]. rewrite Hi.
 change ((round_core_next_issue c :: collecting_slot_names (collecting_slot0 (collecting_core_slots a)) ++ collecting_slot_names (collecting_slot1 (collecting_core_slots a)) ++ collecting_slot_names (collecting_slot2 (collecting_core_slots a)) ++ []) =
 (round_core_next_issue c :: machine_round_slot_id (round_core_slot0 (round_core_slots c)) ++ machine_round_slot_id (round_core_slot1 (round_core_slots c)) ++ machine_round_slot_id (round_core_slot2 (round_core_slots c)) ++ [])).
 now rewrite (collecting_slot_names_same H0), (collecting_slot_names_same H1), (collecting_slot_names_same H2).
Qed.
Theorem collecting_normalize_contains a c : collecting_core_gamma a c ->
 collecting_core_gamma (collecting_normalize_names a) (round_normalize_names c).
Proof.
 intro H; unfold collecting_normalize_names, round_normalize_names, round_canonical_names.
 rewrite (collecting_naming_support_same H). now apply collecting_rename_core_contains.
Qed.
Record positioned_annotation := PositionedAnnotation {
 annotation_source_index : nat;
 annotation_configuration : collecting_finite_core
}.
Definition positioned_annotation_gamma annotation state :=
 annotation_source_index annotation = positioned_source_index state /\
 collecting_core_gamma (collecting_finite_core_meaning (annotation_configuration annotation))
 (round_normalize_names (positioned_core state)).
Definition positioned_annotation_leb lower upper :=
 Nat.eqb (annotation_source_index lower) (annotation_source_index upper) &&
 collecting_finite_core_leb (annotation_configuration lower) (annotation_configuration upper).
Theorem positioned_inclusion_sound lower upper state :
 positioned_annotation_leb lower upper = true ->
 positioned_annotation_gamma lower state -> positioned_annotation_gamma upper state.
Proof.
 unfold positioned_annotation_leb, positioned_annotation_gamma.
 rewrite andb_true_iff, Nat.eqb_eq. intros [Hindex Hle] [Hp Hg]; split; [congruence|].
 eapply collecting_finite_core_leb_contains; eauto.
Qed.
Definition positioned_annotation_normalize addresses source core :=
 PositionedAnnotation source (collecting_reify addresses (collecting_normalize_names core)).
Theorem positioned_normalize_contains addresses source abstract concrete :
 collecting_core_gamma abstract concrete ->
 positioned_annotation_gamma (positioned_annotation_normalize addresses source abstract)
 (PositionedRound source concrete).
Proof.
 intro H; split; [reflexivity|]. apply collecting_reify_contains.
 now apply collecting_normalize_contains.
Qed.

(* Count observed fetches, not occurrence numbers, to advance the source index.
   A successful ordinary round issues at most one fetch. This adapter does not
   infer terminality or validate a source cursor from a supplied certificate. *)
Fixpoint positioned_fetch_count events := match events with
 | [] => 0
 | RoundFetchObservation _ _ :: rest => S (positioned_fetch_count rest)
 | _ :: rest => positioned_fetch_count rest end.
Lemma positioned_fetch_count_rename f events :
 positioned_fetch_count (map (round_rename_event f) events) = positioned_fetch_count events.
Proof. induction events as [|event rest IH]; [reflexivity|]. destruct event; simpl; congruence. Qed.
Definition positioned_publish state prepared := PositionedRound
 (positioned_source_index state + positioned_fetch_count (machine_round_prepared_events prepared))
 (machine_round_prepared_after prepared).
Theorem positioned_publish_rename f state prepared :
 positioned_publish (positioned_rename f state) (round_rename_prepared f prepared) =
 positioned_rename f (positioned_publish state prepared).
Proof.
 unfold positioned_publish, positioned_rename; cbn [round_rename_prepared
 machine_round_prepared_events machine_round_prepared_after positioned_source_index positioned_core].
 now rewrite positioned_fetch_count_rename.
Qed.
Definition positioned_prepare model state :=
 round_result_map (positioned_publish state)
 (machine_round_prepare_valid model (positioned_core state)).
Theorem positioned_prepare_rename model f state :
 round_name_order f (positioned_core state) ->
 f (S (round_core_next_issue (positioned_core state))) = S (f (round_core_next_issue (positioned_core state))) ->
 positioned_prepare model (positioned_rename f state) =
 round_result_map (positioned_rename f) (positioned_prepare model state).
Proof.
 intros Ho Hfresh; unfold positioned_prepare; cbn [positioned_rename positioned_core].
 rewrite round_rename_prepare by assumption.
 destruct (machine_round_prepare_valid model (positioned_core state)); cbn [round_result_map];
 [now rewrite positioned_publish_rename|reflexivity].
Qed.
Print Assumptions positioned_normalize_contains.
Print Assumptions positioned_inclusion_sound.
Print Assumptions positioned_prepare_rename.
