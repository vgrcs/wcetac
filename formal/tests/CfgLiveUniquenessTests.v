(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Lia Relation_Operators.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineRoundCoreTests
 CfgRound CfgFreshness CfgLiveAccounting CfgLiveUniqueness CfgPipelineOrder
 CfgCountdownTests CfgPipelineOrderTests.
Import ListNotations.
Theorem cfg_countdown_prefix_unique after :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after -> cfg_live_unique (snd after).
Proof.
 intro Hrun. apply (proj2 (cfg_prefix_live_unique _ _ _ _ Hrun
 (conj (cfg_initial_freshness _ _ _) (cfg_initial_live_unique _ _ _)))).
Qed.
Example cfg_unique_allows_same_source_address : cfg_live_unique cfg_repeated_address_core.
Proof.
 intros i j first second Hi Hj Heq.
 destruct i as [|[|[|i]]],j as [|[|[|j]]]; cbn [cfg_live_at cfg_repeated_address_core round_test_core machine_round_slot_list
 round_core_slots round_core_slot0 round_core_slot1 round_core_slot2 map nth_error cfg_live_occurrence round_core_task_occurrence round_test_task] in Hi,Hj;
 try (destruct i; discriminate); try (destruct j; discriminate); try discriminate;
 inversion Hi; inversion Hj; subst; simpl in Heq; congruence.
Qed.
Definition cfg_duplicate_identity := round_test_core round_test_zero (MachineRoundSlots
 (RoundActive (round_test_task RoundDI 10 0 round_test_zero []))
 (RoundActive (round_test_task RoundEX 10 4 round_test_zero []))
 (RoundReusable RoundReady)) 11 8.
Example cfg_two_slots_cannot_own_same_identity : ~cfg_live_unique cfg_duplicate_identity.
Proof.
 intro H. pose proof (H 0%nat 1%nat (InstructionOccurrence 10 0) (InstructionOccurrence 10 4) eq_refl eq_refl eq_refl) as E.
 discriminate.
Qed.
Example cfg_oldest_is_strict_even_at_repeated_address :
 (occurrence_number (InstructionOccurrence 10 0)<occurrence_number (InstructionOccurrence 11 0))%nat.
Proof.
 eapply cfg_oldest_strictly_before_others with (core:=cfg_repeated_address_core)
 (index:=0%nat) (other_index:=1%nat) (task:=round_test_task RoundMEM 10 0 round_test_zero []).
 - exact cfg_unique_allows_same_source_address.
 - reflexivity.
 - reflexivity.
 - reflexivity.
 - discriminate.
Qed.
Theorem cfg_countdown_prefix_single_mem after i j first second :
 clos_refl_trans _ (cfg_successful_step countdown_program round_test_model)
 (countdown_state,countdown_core) after ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) i=Some (RoundActive first) ->
 nth_error (machine_round_slot_list (round_core_slots (snd after))) j=Some (RoundActive second) ->
 round_core_task_phase first=RoundMEM -> round_core_task_phase second=RoundMEM -> i=j.
Proof.
 intros Hrun Hi Hj Hf Hs. eapply cfg_phase_unique_slot; eauto.
 - apply cfg_countdown_prefix_unique; exact Hrun.
 - exact (proj2 (proj2 (proj2 (cfg_countdown_prefix_remains_in_order _ Hrun)))).
Qed.
Definition cfg_duplicate_same_task := round_test_core round_test_zero (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 10 0 round_test_zero []))
 (RoundActive (round_test_task RoundMEM 10 0 round_test_zero []))
 (RoundReusable RoundReady)) 11 4.
Example cfg_old_serial_condition_did_not_exclude_duplicate_slots :
 cfg_phase_serial_unique RoundMEM cfg_duplicate_same_task.
Proof.
 intros first second Hfirst Hsecond Hp Hq.
 cbn [cfg_duplicate_same_task round_test_core round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2] in Hfirst,Hsecond.
 destruct Hfirst as [Hfirst|[Hfirst|[Hfirst|[]]]];
 destruct Hsecond as [Hsecond|[Hsecond|[Hsecond|[]]]];
 inversion Hfirst; inversion Hsecond; subst; reflexivity.
Qed.
Example cfg_duplicate_same_task_violates_unique_ownership : ~cfg_live_unique cfg_duplicate_same_task.
Proof.
 intro H. pose proof (H 0%nat 1%nat (InstructionOccurrence 10 0) (InstructionOccurrence 10 0)
 eq_refl eq_refl eq_refl) as E; discriminate.
Qed.
