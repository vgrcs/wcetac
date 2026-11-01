(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia Sorting.Sorted Sorting.Permutation.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEventOrder
  PipelineScheduleTests.
Import ListNotations.
Open Scope nat_scope.

Example chronological_same_round_fetch_wins :
  pipeline_event_round pipeline_hit_timing (PipelineFetch 3) =
    pipeline_event_round pipeline_hit_timing (PipelineRetire 1) /\
  pipeline_event_le pipeline_hit_timing (PipelineFetch 3) (PipelineRetire 1) /\
  ~ pipeline_event_le pipeline_hit_timing (PipelineRetire 1) (PipelineFetch 3).
Proof. unfold pipeline_event_le; vm_compute; intuition discriminate. Qed.
Example chronological_reverse_tie_is_not_sorted :
  ~ StronglySorted (pipeline_event_le pipeline_hit_timing)
    [PipelineRetire 1;PipelineFetch 3].
Proof.
  intros H. apply StronglySorted_inv in H as [_ Hhead]. inversion Hhead.
  unfold pipeline_event_le in *. vm_compute in *. discriminate.
Qed.
Example chronological_sort_repairs_reverse_tie :
  pipeline_event_sort (pipeline_event_before pipeline_hit_timing)
    [PipelineRetire 1;PipelineFetch 3] = [PipelineFetch 3;PipelineRetire 1].
Proof. vm_compute; reflexivity. Qed.
Example chronological_sort_preserves_duplicate_inputs :
  pipeline_event_sort (pipeline_event_before pipeline_hit_timing)
    [PipelineRetire 1;PipelineFetch 3;PipelineFetch 3] =
    [PipelineFetch 3;PipelineFetch 3;PipelineRetire 1].
Proof. vm_compute; reflexivity. Qed.
Example chronological_real_trace_is_antisymmetric left right :
  pipeline_event_valid 4 left -> pipeline_event_valid 4 right ->
  pipeline_event_le pipeline_hit_timing left right ->
  pipeline_event_le pipeline_hit_timing right left -> left = right.
Proof.
  apply (pipeline_event_le_antisym pipeline_hit_program pipeline_hit_timing 4 left right
    pipeline_four_hits_operational).
Qed.
Definition chronological_collapsed_timing := PipelineTiming (fun _ => 0) (fun _ => 0) (fun _ => 0).
Example chronological_arbitrary_timestamps_are_only_a_preorder :
  pipeline_event_le chronological_collapsed_timing (PipelineFetch 0) (PipelineFetch 1) /\
  pipeline_event_le chronological_collapsed_timing (PipelineFetch 1) (PipelineFetch 0) /\
  PipelineFetch 0 <> PipelineFetch 1.
Proof. unfold pipeline_event_le; vm_compute; intuition discriminate. Qed.
Example chronological_completed_prefix_sorted :
  StronglySorted (pipeline_event_le pipeline_hit_timing)
    (pipeline_completed_word pipeline_hit_timing 4 1).
Proof. apply pipeline_completed_word_sorted. Qed.
Example chronological_completed_prefix_no_duplicate_occurrences :
  NoDup (pipeline_completed_word pipeline_hit_timing 4 1).
Proof. apply pipeline_completed_word_nodup. Qed.
Example chronological_next_issue_is_outside_the_observation :
  ~ In (PipelineFetch 3) (pipeline_completed_word pipeline_hit_timing 4 0).
Proof.
  rewrite pipeline_completed_word_member. unfold pipeline_event_valid,
    pipeline_event_index, pipeline_event_round. vm_compute; lia.
Qed.
Example chronological_second_retirement_contains_tied_fetch :
  In (PipelineFetch 3) (pipeline_completed_word pipeline_hit_timing 4 1).
Proof.
  apply pipeline_completed_word_member. unfold pipeline_event_valid,
    pipeline_event_index, pipeline_event_round. vm_compute; lia.
Qed.
Example chronological_no_source_sorting_order_premise word :
  StronglySorted (pipeline_event_le pipeline_hit_timing) word ->
  Permutation word (pipeline_completed_word pipeline_hit_timing 4 1) ->
  word = pipeline_completed_word pipeline_hit_timing 4 1.
Proof.
  intros Hsorted Hperm. eapply pipeline_sorted_permutation_unique.
  - exact pipeline_four_hits_operational.
  - apply Forall_forall. intros event Hin.
    apply (Permutation_in event Hperm) in Hin.
    apply pipeline_completed_word_member in Hin. exact (proj1 Hin).
  - apply pipeline_completed_word_valid.
  - exact Hsorted.
  - apply pipeline_completed_word_sorted.
  - exact Hperm.
Qed.
Print Assumptions chronological_real_trace_is_antisymmetric.
Print Assumptions chronological_no_source_sorting_order_premise.
