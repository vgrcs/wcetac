(* SPDX-License-Identifier: BSD-3-Clause
   Representation admission is independent of reachability/producer origin. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore
 MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition
 MachineRoundCache MachineRoundPreservation MachineRoundOrdering.
Import ListNotations.
Set Implicit Arguments.

Lemma rename_slot_list f core :
 machine_round_slot_list (round_core_slots (round_rename_core f core)) =
 map (round_rename_slot f) (machine_round_slot_list (round_core_slots core)).
Proof. reflexivity. Qed.
Lemma rename_slot_ids f slots :
 flat_map machine_round_slot_id (map (round_rename_slot f) slots) =
 map f (flat_map machine_round_slot_id slots).
Proof. induction slots as [|slot rest IH]; simpl; [reflexivity|]. destruct slot; simpl; now rewrite IH. Qed.
Lemma rename_filter_length f slots predicate :
 (forall slot, predicate (round_rename_slot f slot) = predicate slot) ->
 length (filter predicate (map (round_rename_slot f) slots)) = length (filter predicate slots).
Proof. intro H; induction slots; simpl; [reflexivity|]. rewrite H; destruct (predicate a); simpl; congruence. Qed.
Lemma rename_task_admitted model f core task :
 round_name_order f core ->
 In (occurrence_number (round_core_task_occurrence task)) (round_live_names core) ->
 machine_round_task_admitted model core task = true ->
 machine_round_task_admitted model (round_rename_core f core) (round_rename_task f task) = true.
Proof.
 intros Horder Hin Hvalid.
 unfold machine_round_task_admitted in *.
 apply andb_true_iff in Hvalid as [Hage Hrest].
 apply Nat.ltb_lt in Hage.
 cbn [round_rename_core round_rename_task round_core_next_issue round_core_task_occurrence
 round_core_task_sequential_pc round_core_task_phase round_core_task_operands round_core_task_results].
 rewrite rename_preserves_pc, round_rename_instruction.
 cbn [rename_occurrence occurrence_number].
 apply andb_true_iff; split.
 - apply Nat.ltb_lt. apply Horder; [right; exact Hin|left; reflexivity|exact Hage].
 - destruct (occurrence_pc (Some (round_core_task_occurrence task))); [|exact Hrest].
   destruct (machine_round_instruction model (round_core_task_occurrence task)); [|exact Hrest].
   destruct (round_core_task_phase task); try exact Hrest.
Qed.

Theorem round_rename_admitted model f core :
 round_name_order f core -> machine_round_core_admitted model core = true ->
 machine_round_core_admitted model (round_rename_core f core) = true.
Proof.
 intros Horder Hvalid.
 unfold machine_round_core_admitted in *.
 rewrite rename_slot_list.
 cbn [round_rename_core round_core_registers round_core_service].
 rewrite !andb_true_iff in *.
 destruct Hvalid as [[[[[[[[Hregs Hclock] Hwork] Hslots] Hnd] Hfi] Hex] Hmem] Hdone].
 assert (Hslots' : forallb (machine_round_slot_admitted model (round_rename_core f core))
  (map (round_rename_slot f) (machine_round_slot_list (round_core_slots core))) = true).
 { apply forallb_forall. intros slot Hin. apply in_map_iff in Hin as [old [<- Hin]].
   apply forallb_forall with (x:=old) in Hslots; [|exact Hin].
   destruct old as [reuse|task]; [reflexivity|].
   apply rename_task_admitted; auto.
   unfold round_live_names. apply in_flat_map. exists (RoundActive task); split; auto. simpl; auto. }
 assert (Hnd' : frame_nodupb (flat_map machine_round_slot_id
  (map (round_rename_slot f) (machine_round_slot_list (round_core_slots core)))) = true).
 { rewrite rename_slot_ids. apply frame_nodupb_spec, nodup_map_local.
   - now apply frame_nodupb_spec.
   - intros i j Hi Hj He. apply (round_name_injective Horder); auto; right; assumption. }
 rewrite !rename_filter_length.
 - tauto.
 - intros [reuse|task]; [destruct reuse|]; reflexivity.
 - intros [reuse|task]; reflexivity.
 - intros [reuse|task]; reflexivity.
 - intros [reuse|task]; reflexivity.
Qed.

Theorem round_canonical_admitted model core :
 machine_round_core_admitted model core = true ->
 machine_round_core_admitted model (round_rename_core (round_canonical_names core) core) = true.
Proof. apply round_rename_admitted, round_canonical_order. Qed.
Print Assumptions round_rename_admitted.
Print Assumptions round_canonical_admitted.

Lemma rename_caches_wf model f core :
 machine_round_caches_wf model (round_rename_core f core) <-> machine_round_caches_wf model core.
Proof.
 unfold machine_round_caches_wf; rewrite rename_slot_list.
 cbn [round_rename_core round_core_cache]. rewrite Forall_map.
 assert (H : forall slot, machine_round_slot_cache_wf model (round_rename_slot f slot) <->
                         machine_round_slot_cache_wf model slot) by (intros []; reflexivity).
 rewrite !Forall_forall. split; intros [Hg Hs]; split; auto; intros x Hin;
 specialize (Hs x Hin); apply H; exact Hs.
Qed.
Theorem round_rename_representation model f core :
 round_name_order f core -> machine_round_representation_wf model core ->
 machine_round_representation_wf model (round_rename_core f core).
Proof.
 intros Ho [Ha Hc]; split.
 - now apply round_rename_admitted.
 - now apply rename_caches_wf.
Qed.
Lemma active_name_in core task :
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 In (machine_round_task_serial task) (round_naming_support core).
Proof.
 intro H; right. unfold round_live_names, machine_round_task_serial.
 apply in_flat_map. exists (RoundActive task); split; auto; simpl; auto.
Qed.
Theorem round_rename_ordered f core :
 round_name_order f core -> machine_round_ordered core ->
 machine_round_ordered (round_rename_core f core).
Proof.
 intros Ho Hordered older younger Hold Hyoung.
 rewrite rename_slot_list in Hold,Hyoung.
 apply in_map_iff in Hold as [old [He Hold]].
 apply in_map_iff in Hyoung as [young [Hy Hyoung]].
 destruct old as [reuse|old]; [discriminate|].
 destruct young as [reuse|young]; [discriminate|].
 inversion He; inversion Hy; subst.
 specialize (Hordered old young Hold Hyoung).
 unfold machine_round_tasks_ordered, machine_round_task_serial in *.
 cbn [round_rename_task round_core_task_occurrence round_core_task_phase rename_occurrence occurrence_number].
 intro Hlt; apply Hordered.
 destruct (Nat.lt_trichotomy (occurrence_number (round_core_task_occurrence old))
   (occurrence_number (round_core_task_occurrence young))) as [H|[H|H]]; auto.
 - rewrite H in Hlt; lia.
 - pose proof (Ho _ _ (active_name_in core Hyoung) (active_name_in core Hold) H); unfold machine_round_task_serial in *; lia.
Qed.
Theorem round_rename_checked_prepare model f core :
 round_name_order f core -> machine_round_core_admitted model core = true ->
 f (S (round_core_next_issue core)) = S (f (round_core_next_issue core)) ->
 machine_prepare_round model (round_rename_core f core) =
 round_result_map (round_rename_prepared f) (machine_prepare_round model core).
Proof.
 intros Ho Ha Hfresh. unfold machine_prepare_round.
 rewrite Ha, (@round_rename_admitted model f core Ho Ha).
 destruct (machine_round_model_admitted model); [now apply round_rename_prepare|reflexivity].
Qed.
Print Assumptions round_rename_representation.
Print Assumptions round_rename_ordered.
Print Assumptions round_rename_checked_prepare.

Theorem round_rename_ordered_representation model f core :
 round_name_order f core -> machine_round_ordered_representation_wf model core ->
 machine_round_ordered_representation_wf model (round_rename_core f core).
Proof.
 intros Ho [Hr Hordered]; split.
 - now apply round_rename_representation.
 - now apply round_rename_ordered.
Qed.
Print Assumptions round_rename_ordered_representation.
