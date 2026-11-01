(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelineObserved.
Import ListNotations.
Open Scope nat_scope.

Definition observed_no_resources (_ : nat) : list nat := [].
Definition observed_one_resource (_ : nat) := [0].
Definition observed_three_hits := observed_execute observed_no_resources
  [Some false; Some false; Some false] observed_empty.
Definition observed_first_retired := observed_step observed_no_resources (Some false) observed_three_hits.

Example observed_three_hits_shape :
  observed_round observed_three_hits = 3 /\
  observed_issues observed_three_hits =
    [ObservedIssue 0 false; ObservedIssue 1 false; ObservedIssue 2 false] /\
  observed_decodes observed_three_hits = [1;2] /\ observed_retires observed_three_hits = [].
Proof. vm_compute. repeat split; reflexivity. Qed.
Example observed_prefix_has_no_hypothetical_completion :
  observed_partial_retire (observed_prefix_partial observed_three_hits) 0 = None /\
  observed_partial_retire (observed_prefix_partial observed_three_hits) 1 = None /\
  observed_partial_retire (observed_prefix_partial observed_three_hits) 2 = None /\
  observed_partial_decode (observed_prefix_partial observed_three_hits) 2 = None.
Proof. vm_compute. repeat split; reflexivity. Qed.
Example observed_three_hits_admitted : observed_wf observed_three_hits.
Proof. eapply observed_run_wf; [apply observed_empty_wf|apply observed_execute_run]. Qed.
Example observed_three_slots_full : observed_live_ids observed_three_hits = [0;1;2].
Proof. reflexivity. Qed.
Example observed_first_retirement_keeps_younger_pending :
  observed_issues observed_first_retired = observed_issues observed_three_hits /\
  observed_retires observed_first_retired = [3] /\
  observed_live_ids observed_first_retired = [1;2].
Proof. vm_compute. repeat split; reflexivity. Qed.
Example observed_full_slot_not_reused_on_retirement_round :
  observed_issued observed_first_retired = 3.
Proof. reflexivity. Qed.
Example observed_slot_reused_following_round :
  observed_issued (observed_step observed_no_resources (Some false) observed_first_retired) = 4 /\
  observed_retires (observed_step observed_no_resources (Some false) observed_first_retired) = [3;4].
Proof. vm_compute. auto. Qed.
Example observed_decode_and_retire_are_distinct_occurrences :
  observed_decodes observed_first_retired = [1;2;3] /\
  observed_retires observed_first_retired = [3].
Proof. vm_compute. auto. Qed.
Example observed_control_gate_no_new_issue :
  observed_issues (observed_step observed_no_resources None observed_first_retired) =
    observed_issues observed_first_retired.
Proof. apply observed_control_gate. Qed.
Example observed_gate_still_observes_pending_completion :
  observed_retires (observed_step observed_no_resources None observed_first_retired) = [3;4].
Proof. reflexivity. Qed.

Definition observed_initial_miss := observed_execute observed_no_resources
  [Some true; Some false; Some false] observed_empty.
Example observed_miss_adds_fetch_round : observed_decodes observed_initial_miss = [2].
Proof. reflexivity. Qed.
Example observed_younger_hit_does_not_bypass_miss :
  observed_partial_decode (observed_prefix_partial observed_initial_miss) 1 = None.
Proof. reflexivity. Qed.
Example observed_adjacent_miss_hit_become_ready_together :
  observed_ready (ObservedIssue 0 true) = observed_ready (ObservedIssue 1 false).
Proof. reflexivity. Qed.
Example observed_miss_prefix_has_no_completion : observed_retires observed_initial_miss = [].
Proof. reflexivity. Qed.
Example observed_missing_source_does_not_issue :
  observed_issued (observed_execute observed_no_resources [None;None;None] observed_empty) = 0.
Proof. reflexivity. Qed.

Definition observed_conflict_prefix := observed_execute observed_one_resource
  [Some false; Some false; Some false; Some false] observed_empty.
Example observed_reservation_blocks_younger_decode :
  observed_decodes observed_conflict_prefix = [1] /\ observed_retires observed_conflict_prefix = [3].
Proof. vm_compute. auto. Qed.
Example observed_reservation_released_following_round :
  observed_decodes (observed_step observed_one_resource None observed_conflict_prefix) = [1;4].
Proof. reflexivity. Qed.
Example observed_reservation_prefix_wf : observed_wf observed_conflict_prefix.
Proof. eapply observed_run_wf; [apply observed_empty_wf|apply observed_execute_run]. Qed.
Example observed_pending_tails_never_overdue resources inputs :
  observed_tail_pending (observed_execute resources inputs observed_empty).
Proof.
  eapply observed_run_tail_pending; [apply observed_empty_wf|apply observed_empty_tail_pending|].
  apply observed_execute_run.
Qed.
Example observed_younger_decode_may_still_be_pending :
  observed_tail_pending observed_first_retired /\
  observed_partial_retire (observed_prefix_partial observed_first_retired) 2 = None.
Proof.
  split; [|reflexivity]. apply observed_step_tail_pending.
  - exact (proj1 (proj2 (proj2 observed_three_hits_admitted))).
  - apply observed_pending_tails_never_overdue.
Qed.
Example observed_every_prefix_fits_three_slots resources inputs :
  length (observed_live_ids (observed_execute resources inputs observed_empty)) <= 3.
Proof.
  apply observed_live_ids_capacity. apply (proj1
    (observed_run_wf resources observed_empty inputs _ observed_empty_wf
      (observed_execute_run resources inputs observed_empty))).
Qed.
Example observed_future_resource_changes_do_not_affect_round :
  observed_step (fun i => if i <? 3 then [] else [99]) None observed_three_hits =
  observed_step observed_no_resources None observed_three_hits.
Proof.
  apply observed_step_resource_locality. intros i Hi.
  change (i <= 2) in Hi. unfold observed_no_resources.
  assert (i <? 3 = true) as H by (apply Nat.ltb_lt; lia). now rewrite H.
Qed.

Definition observed_test_program := PipelineProgram (fun _ => false) (fun _ => [0]).
Definition observed_test_timing := PipelineTiming (fun i => i) (fun i => 1+3*i) (fun i => 3+3*i).
Example observed_partial_guard_retains_outstanding_reservation :
  observed_partial_decode_guard observed_test_program (observed_cut_schedule observed_test_timing 2) 1 2 = false.
Proof. reflexivity. Qed.
Example observed_partial_guard_releases_past_retirement :
  observed_partial_decode_guard observed_test_program (observed_cut_schedule observed_test_timing 4) 1 4 = true.
Proof. reflexivity. Qed.
Example observed_partial_guard_uses_no_future_retirement p t i r :
  observed_partial_decode_guard p (observed_cut_schedule t r) i r = pipeline_decode_enabled p t i r.
Proof. apply observed_partial_guard_is_schedule_guard. Qed.
Example observed_issue_guard_uses_no_future_retirement t i r :
  observed_partial_issue_guard (observed_cut_schedule t r) i = pipeline_issue_enabled t i r.
Proof. apply observed_partial_issue_is_schedule_guard. Qed.
Example observed_cut_after_issue_before_decode :
  observed_partial_issue (observed_cut_schedule observed_test_timing 2) 1 = Some 1 /\
  observed_partial_decode (observed_cut_schedule observed_test_timing 2) 1 = None /\
  observed_partial_retire (observed_cut_schedule observed_test_timing 2) 1 = None.
Proof. vm_compute. auto. Qed.
Example observed_unseen_completion_times_irrelevant :
  forall i, observed_cut (fun j => if j =? 0 then 1 else 20+j) 3 i =
    observed_cut (fun j => if j =? 0 then 1 else 1000+j) 3 i.
Proof.
  apply observed_cut_agrees_before. intros i H. destruct i; [reflexivity|].
  simpl in H. lia.
Qed.

Print Assumptions observed_three_hits_admitted.
Print Assumptions observed_every_prefix_fits_three_slots.
Print Assumptions observed_partial_guard_uses_no_future_retirement.
