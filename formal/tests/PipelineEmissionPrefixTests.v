(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEmission
  PipelineEmissionPrefix LRPipelineTiming PipelinePrefixTests.
Import ListNotations.
Open Scope nat_scope.

Lemma prefix_five_operational :
  pipeline_round_trace prefix_warm_program prefix_warm_timing 5.
Proof. eapply lr_pipeline_trace_prefix; [exact prefix_warm_operational|lia]. Qed.

Example observed_count_five_at_first_retirement_is_three :
  pipeline_observed_count 5 0 = 3.
Proof. reflexivity. Qed.
Example observed_count_short_image_is_not_extended :
  pipeline_observed_count 2 0 = 2.
Proof. reflexivity. Qed.
Example observed_count_final_retirement_retains_whole_segment :
  pipeline_observed_count 5 4 = 5.
Proof. reflexivity. Qed.
Example observed_count_empty_image_has_no_phantom_instruction :
  pipeline_observed_count 0 0 = 0.
Proof. reflexivity. Qed.
Example observed_count_preserves_valid_selected_endpoint count endpoint :
  endpoint<count -> endpoint<pipeline_observed_count count endpoint.
Proof. intros H; exact (proj1 (pipeline_observed_count_bounds count endpoint H)). Qed.

Example observed_prefix_is_an_operational_trace :
  pipeline_round_trace prefix_warm_program prefix_warm_timing 3.
Proof. exact (pipeline_observed_trace prefix_warm_program prefix_warm_timing 5 0 prefix_five_operational). Qed.
Example original_five_instruction_rounds_emit_a_three_instruction_prefix :
  pipeline_emission prefix_warm_timing 3 0 (pipeline_emit prefix_warm_timing 5 0).
Proof.
  exact (pipeline_emission_restrict prefix_warm_program prefix_warm_timing 5 0 _
    prefix_five_operational ltac:(lia)
    (pipeline_emit_sound prefix_warm_program prefix_warm_timing 5 0 prefix_five_operational)).
Qed.
Example original_completed_observation_is_unchanged :
  pipeline_completed_word prefix_warm_timing 5 0 = pipeline_completed_word prefix_warm_timing 3 0.
Proof. exact (pipeline_completed_word_restrict prefix_warm_program prefix_warm_timing 5 0 prefix_five_operational ltac:(lia)). Qed.
Example original_emitted_observation_is_unchanged :
  pipeline_emitted_word (pipeline_emit prefix_warm_timing 5 0) =
  pipeline_emitted_word (pipeline_emit prefix_warm_timing 3 0).
Proof. exact (pipeline_emit_word_restrict prefix_warm_program prefix_warm_timing 5 0 prefix_five_operational ltac:(lia)). Qed.
Example truncation_retains_both_younger_issued_fetches :
  pipeline_emitted_word (pipeline_emit prefix_warm_timing 3 0) =
    [PipelineFetch 0;PipelineFetch 1;PipelineFetch 2;PipelineRetire 0].
Proof. vm_compute; reflexivity. Qed.
Example truncation_does_not_label_the_next_unobserved_fetch :
  ~ In (PipelineFetch 3) (pipeline_emitted_word (pipeline_emit prefix_warm_timing 3 0)).
Proof. vm_compute; intuition discriminate. Qed.
Example truncation_preserves_same_round_fetch_before_retire :
  pipeline_emitted_word (pipeline_emit prefix_warm_timing (pipeline_observed_count 5 1) 1) =
    [PipelineFetch 0;PipelineFetch 1;PipelineFetch 2;PipelineRetire 0;
     PipelineFetch 3;PipelineRetire 1].
Proof. vm_compute; reflexivity. Qed.

Print Assumptions observed_prefix_is_an_operational_trace.
Print Assumptions original_five_instruction_rounds_emit_a_three_instruction_prefix.
Print Assumptions original_completed_observation_is_unchanged.
