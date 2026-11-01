(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import PipelineObserved PipelineControlTasks PipelineSelectedPrefix.
Import ListNotations.
Open Scope nat_scope.

Definition selected_test_resources (_ : nat) : list nat := [].
Definition selected_test_conflict (_ : nat) := [0].
Definition selected_test_fi := observed_execute selected_test_resources [Some true] observed_empty.
Definition selected_test_di := observed_execute selected_test_resources [Some false] observed_empty.
Definition selected_test_ex := observed_execute selected_test_resources [Some false;Some false] observed_empty.
Definition selected_test_mem := observed_execute selected_test_resources [Some false;Some false;Some false] observed_empty.
Definition selected_test_later := observed_execute selected_test_resources
  [Some false;Some false;Some false;Some false] observed_empty.
Definition selected_test_stalled := observed_execute selected_test_conflict
  [Some false;Some false;Some false;Some false] observed_empty.
Definition selected_test_late_issue := observed_execute selected_test_resources
  [Some false;None;None;Some true] observed_empty.

Lemma selected_test_generated_wf resources inputs : observed_wf (observed_execute resources inputs observed_empty).
Proof. eapply observed_run_wf; [apply observed_empty_wf|apply observed_execute_run]. Qed.
Lemma selected_test_generated_tail resources inputs :
  observed_tail_pending (observed_execute resources inputs observed_empty).
Proof.
  eapply observed_run_tail_pending; [apply observed_empty_wf|apply observed_empty_tail_pending|apply observed_execute_run].
Qed.
Example selected_cold_initial_phase_is_derived : selected_status_at selected_test_fi 0 = SelectedPending ControlFI.
Proof. reflexivity. Qed.
Example selected_warm_initial_phase_is_derived : selected_status_at selected_test_di 0 = SelectedPending ControlDI.
Proof. reflexivity. Qed.
Example selected_execute_phase_is_derived : selected_status_at selected_test_ex 0 = SelectedPending ControlEX.
Proof. reflexivity. Qed.
Example selected_memory_phase_is_derived : selected_status_at selected_test_mem 0 = SelectedPending ControlMEM.
Proof. reflexivity. Qed.
Example selected_later_identity_is_oldest_live :
  observed_retired selected_test_later = 1 /\ selected_status_at selected_test_later 1 = SelectedPending ControlMEM.
Proof. reflexivity || (split; reflexivity). Qed.
Example selected_after_dependency_release_is_decode :
  selected_status_at selected_test_stalled 1 = SelectedPending ControlDI.
Proof. reflexivity. Qed.
Example selected_gated_history_allows_later_fetch_phase :
  selected_status_at selected_test_late_issue 1 = SelectedPending ControlFI.
Proof. reflexivity. Qed.
Example selected_future_younger_retirement_is_absent :
  nth_error (observed_retires selected_test_mem) 1 = None /\
  nth_error (observed_retires selected_test_mem) 2 = None.
Proof. split; reflexivity. Qed.

Example selected_fi_one_round_to_di :
  selected_status_at (observed_step selected_test_resources None selected_test_fi) 0 = SelectedPending ControlDI.
Proof. reflexivity. Qed.
Example selected_di_one_round_to_ex :
  selected_status_at (observed_step selected_test_resources None selected_test_di) 0 = SelectedPending ControlEX.
Proof. reflexivity. Qed.
Example selected_ex_one_round_to_mem :
  selected_status_at (observed_step selected_test_resources None selected_test_ex) 0 = SelectedPending ControlMEM.
Proof. reflexivity. Qed.
Example selected_mem_one_round_to_done :
  selected_status_at (observed_step selected_test_resources None selected_test_mem) 0 = SelectedDone.
Proof. reflexivity. Qed.
Example selected_younger_decode_does_not_change_selected :
  observed_decodes (observed_step selected_test_resources None selected_test_ex) = [1;2] /\
  selected_status_at (observed_step selected_test_resources None selected_test_ex) 0 = SelectedPending ControlMEM.
Proof. split; reflexivity. Qed.
Example selected_same_round_younger_decode_before_discard :
  observed_decodes (observed_step selected_test_resources None selected_test_mem) = [1;2;3] /\
  observed_retires (observed_step selected_test_resources None selected_test_mem) = [3].
Proof. split; reflexivity. Qed.
Example selected_update_then_discard_matches_isolated_update :
  selected_isolate (observed_step selected_test_resources None selected_test_mem) 0 =
  observed_step selected_test_conflict None (selected_isolate selected_test_mem 0).
Proof. reflexivity. Qed.
Example selected_later_update_then_discard_matches_isolated_update :
  selected_isolate (observed_step selected_test_resources None selected_test_later) 1 =
  observed_step selected_test_conflict None (selected_isolate selected_test_later 1).
Proof. reflexivity. Qed.
Example selected_gating_preserves_already_issued_younger_history :
  observed_issues (observed_step selected_test_resources None selected_test_mem) = observed_issues selected_test_mem /\
  observed_issued (observed_step selected_test_resources None selected_test_mem) = 3.
Proof. split; reflexivity. Qed.
Example selected_only_oldest_retires_this_round :
  nth_error (observed_retires (observed_step selected_test_resources None selected_test_mem)) 1 = None.
Proof. reflexivity. Qed.

Example selected_cold_drain_four_steps :
  selected_drain selected_test_resources 0 selected_test_fi 4
    (observed_execute selected_test_resources (repeat None 4) selected_test_fi).
Proof.
  repeat (eapply selected_drain_round; [reflexivity|reflexivity|]).
  apply selected_drain_stop; reflexivity.
Qed.
Example selected_warm_drain_three_steps :
  selected_drain selected_test_resources 0 selected_test_di 3
    (observed_execute selected_test_resources (repeat None 3) selected_test_di).
Proof.
  repeat (eapply selected_drain_round; [reflexivity|reflexivity|]).
  apply selected_drain_stop; reflexivity.
Qed.
Example selected_ex_drain_two_steps :
  selected_drain selected_test_resources 0 selected_test_ex 2
    (observed_execute selected_test_resources (repeat None 2) selected_test_ex).
Proof.
  repeat (eapply selected_drain_round; [reflexivity|reflexivity|]).
  apply selected_drain_stop; reflexivity.
Qed.
Example selected_mem_drain_one_step :
  selected_drain selected_test_resources 0 selected_test_mem 1
    (observed_step selected_test_resources None selected_test_mem).
Proof. econstructor; [reflexivity|reflexivity|]. apply selected_drain_stop; reflexivity. Qed.
Example selected_stops_before_next_younger_retirement rounds final :
  selected_drain selected_test_resources 0
    (observed_step selected_test_resources None selected_test_mem) rounds final -> rounds = 0.
Proof. intros H. apply (proj1 (selected_drain_stops_done _ _ _ _ _ H eq_refl)). Qed.

Example selected_computed_completion_needs_no_future_schedule :
  exists final,
    selected_drain selected_test_resources (observed_retired selected_test_ex) selected_test_ex
      (selected_rank (selected_status_at selected_test_ex (observed_retired selected_test_ex))) final /\
    selected_status_at final (observed_retired selected_test_ex) = SelectedDone /\
    observed_round final = observed_round selected_test_ex +
      selected_rank (selected_status_at selected_test_ex (observed_retired selected_test_ex)) /\
    selected_rank (selected_status_at selected_test_ex (observed_retired selected_test_ex)) <= 4.
Proof.
  apply selected_prefix_completes_computed; [apply selected_test_generated_wf|apply selected_test_generated_tail|].
  vm_compute. lia.
Qed.
Example selected_completion_theorem_handles_any_generated_live_prefix resources inputs :
  observed_retired (observed_execute resources inputs observed_empty) <
    observed_issued (observed_execute resources inputs observed_empty) ->
  exists stage final,
    selected_status_at (observed_execute resources inputs observed_empty)
      (observed_retired (observed_execute resources inputs observed_empty)) = SelectedPending stage /\
    selected_drain resources (observed_retired (observed_execute resources inputs observed_empty))
      (observed_execute resources inputs observed_empty) (control_stage_rank stage) final.
Proof.
  intros Hlive. destruct (selected_prefix_completes resources _
    (selected_test_generated_wf resources inputs) (selected_test_generated_tail resources inputs) Hlive)
    as [stage [final [Hstage [_ [Hrun _]]]]]. eauto.
Qed.

Print Assumptions selected_cold_drain_four_steps.
Print Assumptions selected_computed_completion_needs_no_future_schedule.
