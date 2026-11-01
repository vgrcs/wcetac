(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule.
Import ListNotations.
Open Scope nat_scope.

Definition pipeline_hit_program := PipelineProgram (fun _ => false) (fun i => [i]).
Definition pipeline_miss_program := PipelineProgram (fun i => Nat.eqb i 2) (fun i => [i]).
Definition pipeline_dependent_program := PipelineProgram (fun _ => false) (fun _ => [0]).
Definition pipeline_hit_timing := PipelineTiming
  (fun i => nth i [0;1;2;4] 0)
  (fun i => nth i [1;2;3;5] 0)
  (fun i => nth i [3;4;5;7] 0).
Definition pipeline_miss_timing := PipelineTiming
  (fun i => nth i [0;1;2;4] 0)
  (fun i => nth i [1;2;4;5] 0)
  (fun i => nth i [3;4;6;7] 0).
Definition pipeline_dependent_timing := PipelineTiming
  (fun i => nth i [0;1;2;4] 0)
  (fun i => nth i [1;4;7;10] 0)
  (fun i => nth i [3;6;9;12] 0).

(* Each witness proves the raw operational guards at every occupied round.
   These proofs do not obtain a trace from the derived max/add equations. *)
Ltac pipeline_fixture_wait :=
  first [solve [apply pipeline_wait_ready; vm_compute; reflexivity] |
    eapply pipeline_wait_blocked; [vm_compute; reflexivity|pipeline_fixture_wait]].

Theorem pipeline_four_hits_operational :
  pipeline_round_trace pipeline_hit_program pipeline_hit_timing 4.
Proof.
  constructor; intros i Hi; destruct i as [|[|[|[|i]]]]; try lia.
  all: try pipeline_fixture_wait.
  all: apply pipeline_tail_exists.
Qed.
Theorem pipeline_four_with_miss_operational :
  pipeline_round_trace pipeline_miss_program pipeline_miss_timing 4.
Proof.
  constructor; intros i Hi; destruct i as [|[|[|[|i]]]]; try lia.
  all: try pipeline_fixture_wait.
  all: apply pipeline_tail_exists.
Qed.
Theorem pipeline_four_dependent_operational :
  pipeline_round_trace pipeline_dependent_program pipeline_dependent_timing 4.
Proof.
  constructor; intros i Hi; destruct i as [|[|[|[|i]]]]; try lia.
  all: try pipeline_fixture_wait.
  all: apply pipeline_tail_exists.
Qed.

Example three_live_slots_block_fourth_issue_before_writeback :
  pipeline_issue_enabled pipeline_hit_timing 3 3 = false /\
  pipeline_issue_enabled pipeline_hit_timing 3 4 = true.
Proof. vm_compute; auto. Qed.
Example decode_cannot_read_a_reservation_released_in_the_same_round :
  pipeline_decode_enabled pipeline_dependent_program pipeline_dependent_timing 1 3 = false /\
  pipeline_decode_enabled pipeline_dependent_program pipeline_dependent_timing 1 4 = true.
Proof. vm_compute; auto. Qed.
Example oldest_ready_decode_cannot_be_bypassed :
  pipeline_older_decode_clear pipeline_dependent_program pipeline_dependent_timing 2 3 = false.
Proof. vm_compute; reflexivity. Qed.
Example miss_adds_the_extra_fetch_completion_round :
  pipeline_fetch_ready pipeline_miss_program pipeline_miss_timing 2 = 4 /\
  pipeline_decode_enabled pipeline_miss_program pipeline_miss_timing 2 3 = false.
Proof. vm_compute; auto. Qed.
Example request_fetch_readiness_order_holds_with_a_miss_then_a_hit :
  pipeline_fetch_ready pipeline_miss_program pipeline_miss_timing 2 <=
    pipeline_fetch_ready pipeline_miss_program pipeline_miss_timing 3.
Proof. eapply pipeline_fetch_ready_order; [exact pipeline_four_with_miss_operational|lia|lia]. Qed.

Example conservative_fetch_witness_never_improves_completion :
  forall i, i < 4 ->
    pipeline_issue pipeline_hit_timing i <= pipeline_issue pipeline_miss_timing i /\
    pipeline_decode pipeline_hit_timing i <= pipeline_decode pipeline_miss_timing i /\
    pipeline_retire pipeline_hit_timing i <= pipeline_retire pipeline_miss_timing i.
Proof.
  apply (pipeline_same_resources_monotone pipeline_hit_program pipeline_miss_program
    pipeline_hit_timing pipeline_miss_timing 4
    pipeline_four_hits_operational pipeline_four_with_miss_operational).
  - intros; reflexivity.
  - intros i Hi. unfold pipeline_extra, pipeline_hit_program, pipeline_miss_program; simpl; lia.
Qed.
Example shorter_retirement_interval_is_compatible_with_later_complete_time :
  pipeline_retire pipeline_hit_timing 3 - pipeline_retire pipeline_hit_timing 2 = 2 /\
  pipeline_retire pipeline_miss_timing 3 - pipeline_retire pipeline_miss_timing 2 = 1 /\
  pipeline_retire pipeline_hit_timing 3 <= pipeline_retire pipeline_miss_timing 3.
Proof. vm_compute; auto. Qed.
Example issue_recurrence_is_a_consequence_of_the_operational_trace :
  pipeline_issue pipeline_dependent_timing 3 =
  Nat.max (S (pipeline_issue pipeline_dependent_timing 2))
    (S (pipeline_retire pipeline_dependent_timing 0)).
Proof. exact (pipeline_issue_recurrence _ _ _ pipeline_four_dependent_operational 3 ltac:(lia)). Qed.
Example decode_recurrence_is_a_consequence_of_the_operational_trace :
  pipeline_decode pipeline_dependent_timing 3 = 10.
Proof.
  rewrite (pipeline_decode_recurrence _ _ _ pipeline_four_dependent_operational 3 ltac:(lia)).
  vm_compute; reflexivity.
Qed.
Example no_duplicate_execute_or_writeback_round :
  forall i j, i < 4 -> j < 4 -> i <> j ->
    pipeline_decode pipeline_miss_timing i <> pipeline_decode pipeline_miss_timing j /\
    pipeline_decode pipeline_miss_timing i + 1 <> pipeline_decode pipeline_miss_timing j + 1 /\
    pipeline_retire pipeline_miss_timing i <> pipeline_retire pipeline_miss_timing j.
Proof. eapply pipeline_distinct_stage_times; exact pipeline_four_with_miss_operational. Qed.
Example delayed_ready_event_is_not_an_operational_wait :
  ~ pipeline_wait (fun _ => true) 0 1.
Proof.
  intro H. inversion H; subst; discriminate.
Qed.

Print Assumptions pipeline_issue_recurrence.
Print Assumptions pipeline_decode_recurrence.
Print Assumptions pipeline_retire_recurrence.
Print Assumptions pipeline_schedule_monotone.
Print Assumptions pipeline_schedule_unique.
Print Assumptions pipeline_four_hits_operational.
Print Assumptions pipeline_four_with_miss_operational.
Print Assumptions pipeline_four_dependent_operational.
