(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineControlTasks.
Import ListNotations.

Definition control_fixture : list (control_task nat nat) :=
  [ControlDone 2 11 404 17;
   ControlPending ControlEX 7 22 408 19;
   ControlPending ControlFI 9 33 412 23].
Definition control_fixture_flushed : list (control_task nat nat) :=
  [ControlReady 11 17;
   ControlPending ControlEX 7 22 408 19;
   ControlReady 33 23].
Definition control_test_update stage target history :=
  match stage with
  | ControlEX => (target + 96, history + 1)
  | ControlMEM => (target + 4, history + 2)
  | _ => (target, S history)
  end.
Definition control_fixture_done : list (control_task nat nat) :=
  [ControlReady 99 17; ControlDone 7 22 508 22; ControlReady 99 23].

Example control_test_pending_activates_gate : control_selected_pending 7 control_fixture = true.
Proof. reflexivity. Qed.
Example control_test_old_done_fetch_suppressed :
  control_gate_action 7 control_fixture (ControlDone 2 11 404 17) = ControlIdle.
Proof. reflexivity. Qed.
Example control_test_ready_fetch_suppressed :
  control_gate_action 7 control_fixture (ControlReady 44 29) = ControlIdle.
Proof. reflexivity. Qed.
Example control_test_gate_replaces_stale_ready_cache :
  control_gate_task 99 7 control_fixture (ControlReady 44 29) = ControlReady 99 29.
Proof. reflexivity. Qed.
Example control_test_gate_replaces_old_done_cache :
  control_gate_task 99 7 control_fixture (ControlDone 2 11 404 17) = ControlReady 99 17.
Proof. reflexivity. Qed.
Example control_test_gate_keeps_selected_snapshot :
  control_gate_task 99 7 control_fixture (ControlPending ControlEX 7 22 408 19) =
    ControlPending ControlEX 7 22 408 19.
Proof. reflexivity. Qed.
Example control_test_round_preserves_live_ownership i :
  control_owned_lookup 7 i (control_round control_test_update 99 7 control_fixture) =
    control_owned_lookup 7 i control_fixture.
Proof. apply control_round_owned_lookup. reflexivity. Qed.
Example control_test_pending_continues :
  control_gate_action 7 control_fixture (ControlPending ControlEX 7 22 408 19) = ControlAdvance.
Proof. reflexivity. Qed.
Example control_test_flush_exact : control_flush 7 control_fixture = control_fixture_flushed.
Proof. reflexivity. Qed.
Example control_test_flush_keeps_all_cache_values :
  map control_task_snapshot (control_flush 7 control_fixture) = [11;22;33].
Proof. reflexivity. Qed.
Example control_test_flush_keeps_all_finishes :
  map control_task_history (control_flush 7 control_fixture) = [17;19;23].
Proof. reflexivity. Qed.
Example control_test_selected_snapshot_live :
  control_owned_lookup 7 7 (control_flush 7 control_fixture) = Some 22.
Proof. reflexivity. Qed.
Example control_test_young_snapshot_ownership_discarded :
  control_owned_lookup 7 9 (control_flush 7 control_fixture) = None.
Proof. reflexivity. Qed.
Example control_test_old_done_not_owner : control_owned_lookup 7 2 control_fixture = None.
Proof. reflexivity. Qed.
Example control_test_old_done_still_carries_cache_value : control_snapshot_lookup 2 control_fixture = Some 11.
Proof. reflexivity. Qed.
Example control_test_pending_owns_snapshot : control_owned_lookup 7 9 control_fixture = Some 33.
Proof. reflexivity. Qed.
Example control_test_pending_target_not_installed : control_redirect 7 300 control_fixture = 300.
Proof. reflexivity. Qed.
Example control_test_wrong_done_does_not_redirect :
  control_redirect 7 300 [ControlDone 2 11 900 17] = 300.
Proof. reflexivity. Qed.

Example control_test_unique_occurrence :
  control_unique_layout 7 (ControlPending ControlEX 7 22 408 19) control_fixture.
Proof.
  exists [ControlDone 2 11 404 17], [ControlPending ControlFI 9 33 412 23].
  repeat split; repeat constructor; simpl; discriminate.
Qed.
Example control_test_selected_progress_changes_target_and_finish :
  control_driver control_test_update 99 7 control_fixture_flushed 2 control_fixture_done.
Proof.
  apply control_driver_round; [reflexivity|reflexivity|].
  apply control_driver_round; [reflexivity|reflexivity|].
  apply control_driver_stop. reflexivity.
Qed.
Example control_test_result_target_from_done : control_redirect 7 300 control_fixture_done = 508.
Proof. reflexivity. Qed.
Example control_test_done_keeps_snapshot_until_sync : control_owned_lookup 7 7 control_fixture_done = Some 22.
Proof. reflexivity. Qed.
Example control_test_driver_rebases_inert_cache_values :
  map control_task_snapshot control_fixture_done = [99;22;99].
Proof. reflexivity. Qed.
Example control_test_done_does_not_gate_by_itself : control_selected_pending 7 control_fixture_done = false.
Proof. reflexivity. Qed.
Example control_test_gate_alone_would_allow_fetch_after_done :
  control_gate_action 7 control_fixture_done (ControlDone 7 22 508 22) = ControlIssue.
Proof. reflexivity. Qed.
Example control_test_driver_stops_before_that_fetch rounds final :
  control_driver control_test_update 99 7 control_fixture_done rounds final ->
  rounds = 0 /\ final = control_fixture_done.
Proof. intros H. eapply control_driver_stops_done; [exact H|reflexivity]. Qed.
Example control_test_no_phantom_extra_round final :
  ~ control_driver control_test_update 99 7 control_fixture_flushed 3 final.
Proof.
  intros H. pose proof (control_driver_deterministic _ _ _ _ _ _ _ _
    control_test_selected_progress_changes_target_and_finish H) as [Hbad _]. discriminate.
Qed.
Example control_test_flush_then_advance_has_same_three_slots :
  exists final, control_driver control_test_update 99 7 (control_flush 7 control_fixture) 2 final /\
    control_selected_done 7 final = true /\ length final = 3.
Proof.
  destruct (control_flushed_pending_completes control_test_update 99 7 control_fixture ControlEX 22 408 19
    control_test_unique_occurrence) as [final [Hrun [Hdone [Hlength _]]]].
  exists final. repeat split; assumption.
Qed.
Example control_test_miss_stage_four_rounds :
  exists target history,
    control_driver control_test_update 99 7
      [ControlPending ControlFI 7 22 408 19; ControlReady 1 0; ControlReady 2 0]
      4 [ControlDone 7 22 target history; ControlReady 99 0; ControlReady 99 0].
Proof.
  apply (control_pending_context_completes control_test_update 99 7 [] [ControlReady 1 0;ControlReady 2 0]
    ControlFI 22 408 19); repeat constructor.
Qed.
Example control_test_missing_selected_cannot_run rounds final :
  ~ control_driver control_test_update 99 7 [ControlReady 1 0; ControlReady 2 0; ControlDone 8 3 100 1] rounds final.
Proof. intros H. inversion H; discriminate. Qed.
Example control_test_duplicate_selected_fails_unique_layout :
  ~ control_unique_layout 7 (ControlPending ControlEX 7 22 408 19)
    [ControlPending ControlEX 7 22 408 19;ControlDone 7 33 900 20].
Proof.
  intros [before [after [Hslots [Hselected [Hbefore Hafter]]]]].
  destruct before as [|first [|second rest]].
  - simpl in Hslots. inversion Hslots; subst. inversion Hafter; subst. apply H1. reflexivity.
  - simpl in Hslots. inversion Hslots; subst.
  - apply (f_equal (@length (control_task nat nat))) in Hslots. simpl in Hslots.
    rewrite length_app in Hslots. simpl in Hslots. lia.
Qed.

Print Assumptions control_flush_selected_owned_lookup.
Print Assumptions control_flush_other_owned_lookup.
Print Assumptions control_flushed_pending_completes.
Print Assumptions control_driver_stops_done.
Print Assumptions control_round_owned_lookup.
Print Assumptions control_test_selected_progress_changes_target_and_finish.
