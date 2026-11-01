(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import PipelineSchedule PipelineControlTasks PipelineControlTiming.
Import ListNotations.
Open Scope nat_scope.

Definition control_hit_program := PipelineProgram (fun _ => false) (fun _ => []).
Definition control_actual_program := PipelineProgram (fun i => Nat.eqb i 1) (fun _ => []).
Definition control_calculated_program := PipelineProgram (fun _ => true) (fun _ => []).
Definition control_dependent_program := PipelineProgram (fun _ => false) (fun _ => [0]).
Definition control_hit_timing := PipelineTiming
  (fun i => nth i [0;1] 0) (fun i => nth i [1;2] 0) (fun i => nth i [3;4] 0).
Definition control_actual_timing := PipelineTiming
  (fun i => nth i [0;1] 0) (fun i => nth i [1;3] 0) (fun i => nth i [3;5] 0).
Definition control_calculated_timing := PipelineTiming
  (fun i => nth i [0;1] 0) (fun i => nth i [2;3] 0) (fun i => nth i [4;5] 0).
Definition control_dependent_timing := PipelineTiming
  (fun i => nth i [0;1] 0) (fun i => nth i [1;4] 0) (fun i => nth i [3;6] 0).

Ltac control_fixture_wait :=
  first [solve [apply pipeline_wait_ready; vm_compute; reflexivity] |
    eapply pipeline_wait_blocked; [vm_compute; reflexivity|control_fixture_wait]].

(* Raw guard and unit-stage witnesses; not assumptions of the derived max/add
   equations. Count two also means the selected occurrence may be the final
   available word, without a fictitious younger instruction. *)
Theorem control_hits_operational : pipeline_round_trace control_hit_program control_hit_timing 2.
Proof.
  constructor; intros i Hi; destruct i as [|[|i]]; try lia.
  all: try control_fixture_wait.
  all: apply pipeline_tail_exists.
Qed.
Theorem control_actual_operational : pipeline_round_trace control_actual_program control_actual_timing 2.
Proof.
  constructor; intros i Hi; destruct i as [|[|i]]; try lia.
  all: try control_fixture_wait.
  all: apply pipeline_tail_exists.
Qed.
Theorem control_calculated_operational : pipeline_round_trace control_calculated_program control_calculated_timing 2.
Proof.
  constructor; intros i Hi; destruct i as [|[|i]]; try lia.
  all: try control_fixture_wait.
  all: apply pipeline_tail_exists.
Qed.
Theorem control_dependent_operational : pipeline_round_trace control_dependent_program control_dependent_timing 2.
Proof.
  constructor; intros i Hi; destruct i as [|[|i]]; try lia.
  all: try control_fixture_wait.
  all: apply pipeline_tail_exists.
Qed.

Example control_first_hit_starts_decode_drain :
  pipeline_control_stage control_hit_program control_hit_timing 0 = ControlDI /\
  pipeline_control_base control_hit_timing 0 = 1 /\
  pipeline_control_total control_hit_program control_hit_timing 0 = 4.
Proof. vm_compute; auto. Qed.
Example control_first_miss_starts_fetch_drain :
  pipeline_control_stage control_calculated_program control_calculated_timing 0 = ControlFI /\
  pipeline_control_base control_calculated_timing 0 = 1 /\
  pipeline_control_total control_calculated_program control_calculated_timing 0 = 5.
Proof. vm_compute; auto. Qed.
Example control_later_decode_phase :
  pipeline_control_stage control_dependent_program control_dependent_timing 1 = ControlDI /\
  pipeline_control_total control_dependent_program control_dependent_timing 1 = 7.
Proof. vm_compute; auto. Qed.
Example control_later_execute_phase :
  pipeline_control_stage control_actual_program control_actual_timing 1 = ControlEX /\
  pipeline_control_total control_actual_program control_actual_timing 1 = 6.
Proof. vm_compute; auto. Qed.
Example control_later_memory_phase :
  pipeline_control_stage control_hit_program control_hit_timing 1 = ControlMEM /\
  pipeline_control_total control_hit_program control_hit_timing 1 = 5.
Proof. vm_compute; auto. Qed.

Example control_selected_first_word_needs_no_younger_extension :
  pipeline_round_trace control_hit_program control_hit_timing 1 /\
  pipeline_control_total control_hit_program control_hit_timing 0 = S (pipeline_retire control_hit_timing 0).
Proof.
  assert (Hone : pipeline_round_trace control_hit_program control_hit_timing 1).
  { destruct control_hits_operational as [Hi Hd Ht]. constructor; intros i Hbound;
      [apply Hi|apply Hd|apply Ht]; lia. }
  split; [exact Hone|]. eapply pipeline_control_total_rounds; [exact Hone|lia].
Qed.
Example control_selected_last_word_needs_no_younger_extension :
  pipeline_control_total control_actual_program control_actual_timing 1 = S (pipeline_retire control_actual_timing 1).
Proof. eapply pipeline_control_total_rounds; [exact control_actual_operational|lia]. Qed.

Example control_selected_miss_is_fetch_ready_by_first_selected_round :
  pipeline_fetch_ready control_actual_program control_actual_timing 1 <= S (pipeline_retire control_actual_timing 0).
Proof. eapply pipeline_control_fetch_ready_at_selection; [exact control_actual_operational|lia]. Qed.
Example control_older_dependency_is_released_before_selection :
  pipeline_retire control_dependent_timing 0 < S (pipeline_retire control_dependent_timing 0).
Proof. eapply pipeline_control_older_released_at_selection; [exact control_dependent_operational|lia|lia]. Qed.
Example control_dependency_release_allows_decode_in_first_selected_round :
  pipeline_decode control_dependent_timing 1 = S (pipeline_retire control_dependent_timing 0).
Proof. exact (pipeline_control_later_phase _ _ 2 0 control_dependent_operational ltac:(lia)). Qed.

Example control_total_completion_monotone :
  pipeline_control_total control_actual_program control_actual_timing 1 <=
    pipeline_control_total control_calculated_program control_calculated_timing 1.
Proof.
  apply (pipeline_control_completion_monotone _ _ _ _ 2 1
    control_actual_operational control_calculated_operational ltac:(lia)).
  - intros; reflexivity.
  - intros i Hi. unfold pipeline_extra,control_actual_program,control_calculated_program.
    simpl. destruct (i =? 1); lia.
Qed.

(* A crucial counterexample: the more conservative prefix can enter control
   selection later and therefore need FEWER remaining rounds. Compare the
   complete clocks, not differences between separately delayed boundaries. *)
Example control_drain_length_is_not_monotone :
  control_stage_rank (pipeline_control_stage control_actual_program control_actual_timing 1) = 2 /\
  control_stage_rank (pipeline_control_stage control_calculated_program control_calculated_timing 1) = 1 /\
  pipeline_control_base control_actual_timing 1 = 4 /\
  pipeline_control_base control_calculated_timing 1 = 5 /\
  pipeline_control_total control_actual_program control_actual_timing 1 =
    pipeline_control_total control_calculated_program control_calculated_timing 1.
Proof. vm_compute; auto. Qed.
Example control_suffix_order_is_false :
  ~ control_stage_rank (pipeline_control_stage control_actual_program control_actual_timing 1) <=
    control_stage_rank (pipeline_control_stage control_calculated_program control_calculated_timing 1).
Proof. vm_compute; lia. Qed.

Definition control_changed_future_program := PipelineProgram
  (fun i => if i <=? 1 then Nat.eqb i 1 else true)
  (fun i => if i <=? 1 then [] else [0;1;2]).
Definition control_changed_future_timing := PipelineTiming
  (fun i => if i <=? 1 then pipeline_issue control_actual_timing i else 100)
  (fun i => if i <=? 1 then pipeline_decode control_actual_timing i else 200)
  (fun i => if i <=? 1 then pipeline_retire control_actual_timing i else 300).
Example control_younger_changes_leave_guards_equal :
  forall r, pipeline_issue_enabled control_actual_timing 1 r = pipeline_issue_enabled control_changed_future_timing 1 r /\
    pipeline_decode_enabled control_actual_program control_actual_timing 1 r =
      pipeline_decode_enabled control_changed_future_program control_changed_future_timing 1 r.
Proof.
  apply pipeline_control_guard_locality.
  - intros j Hj. destruct j as [|[|j]]; try lia; split; reflexivity.
  - intros j Hj. destruct j as [|[|j]]; try lia; repeat split; reflexivity.
Qed.

Definition control_timing_slots : list (control_task nat nat) :=
  [ControlDone 6 0 28 1;
   ControlPending (pipeline_control_stage control_actual_program control_actual_timing 1) 7 2 32 2;
   ControlPending ControlFI 8 3 36 3].
Definition control_timing_advance (_ : control_stage) target history := (S target,S history).
Example control_timing_unique_layout :
  control_unique_layout 7
    (ControlPending (pipeline_control_stage control_actual_program control_actual_timing 1) 7 2 32 2)
    control_timing_slots.
Proof.
  exists [ControlDone 6 0 28 1],[ControlPending ControlFI 8 3 36 3].
  repeat split; try reflexivity; repeat constructor; discriminate.
Qed.
Example control_metadata_driver_reaches_absolute_completion :
  exists rounds final,
    control_driver control_timing_advance 4 7 (control_flush 7 control_timing_slots) rounds final /\
    control_selected_done 7 final = true /\
    pipeline_control_base control_actual_timing 1 + rounds = S (pipeline_retire control_actual_timing 1).
Proof.
  eapply pipeline_control_projected_driver;
    [exact control_actual_operational|lia|exact control_timing_unique_layout].
Qed.

Print Assumptions control_actual_operational.
Print Assumptions control_calculated_operational.
Print Assumptions control_total_completion_monotone.
Print Assumptions control_drain_length_is_not_monotone.
Print Assumptions control_metadata_driver_reaches_absolute_completion.
