(* SPDX-License-Identifier: BSD-3-Clause
   Same-case containment for comparison's pre-retirement stages. Registers are
   intervals; slot shapes determine shared resource decisions. No new domain,
   elapsed bound, reachability premise or traversal count is introduced. *)
From Stdlib Require Import List Bool.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
 CollectingSlots ComparisonRound.
Import ListNotations.
Set Implicit Arguments.
Definition collecting_comparison_clear program core keys :=
 forallb (fun slot=>match comparison_round_reservations program slot with
 | None=>false
 | Some occupied=>forallb (fun key=>negb (existsb (Nat.eqb key) occupied)) keys end)
 (machine_round_slot_list (collecting_slots_shape (collecting_core_slots core))).
Lemma collecting_comparison_reservation_same program a c : collecting_slot_gamma a c ->
 comparison_round_reservations program (collecting_slot_shape a) = comparison_round_reservations program c.
Proof.
 intro H. destruct H; [reflexivity|]. destruct H as [Ho Hp Hphase Hr Hv Hcache]; unfold comparison_round_reservations.
 cbn [collecting_slot_shape round_core_task_phase round_core_task_occurrence].
 now rewrite Hphase,Ho.
Qed.
Theorem collecting_comparison_clear_same program a c keys : collecting_core_gamma a c ->
 collecting_comparison_clear program a keys = comparison_round_clear program c keys.
Proof.
 intro H. destruct (collecting_core_slots_contain _ _ H) as [H0 H1 H2].
 unfold collecting_comparison_clear,comparison_round_clear.
 cbn [collecting_slots_shape machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 forallb].
 rewrite (collecting_comparison_reservation_same program H0),
 (collecting_comparison_reservation_same program H1),
 (collecting_comparison_reservation_same program H2). reflexivity.
Qed.
Definition collecting_comparison_stage program core decode index task keys :=
 match collecting_task_phase task with
 | RoundMissFI=>RoundCoreSuccess (CollectingSlotOutput
   (CollectingActive (collecting_task_phase_set task RoundDI)) None)
 | RoundDI=>RoundCoreSuccess (CollectingSlotOutput
   (if machine_round_chosen decode index && collecting_comparison_clear program core keys
    then CollectingActive (collecting_task_decoded core task) else CollectingActive task) None)
 | RoundEX=>RoundCoreSuccess (CollectingSlotOutput
   (CollectingActive (collecting_task_executed task [])) None)
 | RoundMEM=>RoundCoreUnknown RoundSimultaneousRetirement end.

Theorem collecting_comparison_stage_contains program ac cc decode index a c keys output :
 collecting_core_gamma ac cc -> collecting_task_gamma a c ->
 collecting_comparison_stage program ac decode index a keys = RoundCoreSuccess output ->
 exists actual,
 comparison_round_comparison_stage program cc decode index c keys = RoundCoreSuccess actual /\
 collecting_output_gamma output actual.
Proof.
 intros Hcore Htask.
 pose proof (collecting_task_phase_same _ _ Htask) as Hphase.
 unfold collecting_comparison_stage,comparison_round_comparison_stage.
 rewrite <- Hphase, <- (collecting_comparison_clear_same program keys Hcore).
 destruct (collecting_task_phase a); try discriminate.
 - intro H; inversion H; subst. eexists; split; [reflexivity|].
   constructor; simpl; [constructor; apply collecting_phase_set_contains; exact Htask|constructor].
 - destruct (machine_round_chosen decode index && collecting_comparison_clear program ac keys).
   + intro H; inversion H; subst. eexists; split; [reflexivity|].
     constructor; simpl; [constructor; eapply collecting_decoded_contains; eauto|constructor].
   + intro H; inversion H; subst. eexists; split; [reflexivity|].
     constructor; simpl; constructor; auto.
 - intro H; inversion H; subst. eexists; split; [reflexivity|].
   constructor; simpl; [constructor; apply collecting_executed_contains; [exact Htask|constructor]|constructor].
Qed.
