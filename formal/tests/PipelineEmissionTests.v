(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith Lia Sorting.Sorted.
From WcetProof Require Import PipelineSchedule PipelinePrefix PipelineEventOrder
  LRPipelineTiming PipelineEmission LRFetchSnapshots.
Import ListNotations.

Definition emission_program := PipelineProgram (fun _ => false) (fun _ => []).
Definition emission_cold_program := PipelineProgram (fun _ => true) (fun _ => []).
Definition emission_timing := PipelineTiming
  (fun i => nth i [0;1;2;4] 0) (fun i => nth i [1;2;3;5] 0) (fun i => nth i [3;4;5;7] 0).
Definition emission_cold_timing := PipelineTiming
  (fun i => nth i [0;1;2;5] 0) (fun i => nth i [2;3;4;7] 0) (fun i => nth i [4;5;6;9] 0).
Definition emission_round issue retirees :=
  {|lr_pipeline_issue_id:=issue;lr_pipeline_retired_ids:=retirees|}.
Ltac emission_wait := first [apply pipeline_wait_ready; vm_compute; reflexivity
  |apply pipeline_wait_blocked; [vm_compute;reflexivity|emission_wait]].
Ltac emission_cases i :=
  assert (i=0 \/ i=1 \/ i=2 \/ i=3) as Hcases by lia;
  destruct Hcases as [Hcase|[Hcase|[Hcase|Hcase]]]; subst i.
Example emission_warm_trace : pipeline_round_trace emission_program emission_timing 4.
Proof. constructor; intros i Hi; emission_cases i; try emission_wait; apply pipeline_tail_exists. Qed.
Example emission_cold_trace : pipeline_round_trace emission_cold_program emission_cold_timing 4.
Proof. constructor; intros i Hi; emission_cases i; try emission_wait; apply pipeline_tail_exists. Qed.

Example emission_warm_constructed_rounds : pipeline_emit emission_timing 4 1 =
  [emission_round (Some 0) [];emission_round (Some 1) [];emission_round (Some 2) [];
   emission_round None [0];emission_round (Some 3) [1]].
Proof. vm_compute; reflexivity. Qed.
Example emission_cold_constructed_rounds : pipeline_emit emission_cold_timing 4 1 =
  [emission_round (Some 0) [];emission_round (Some 1) [];emission_round (Some 2) [];
   emission_round None [];emission_round None [0];emission_round (Some 3) [1]].
Proof. vm_compute; reflexivity. Qed.
Example emission_warm_locally_valid :
  pipeline_emission emission_timing 4 1 (pipeline_emit emission_timing 4 1).
Proof. apply pipeline_emit_sound with (p:=emission_program), emission_warm_trace. Qed.
Example emission_cold_locally_valid :
  pipeline_emission emission_cold_timing 4 1 (pipeline_emit emission_cold_timing 4 1).
Proof. apply pipeline_emit_sound with (p:=emission_cold_program), emission_cold_trace. Qed.
Example emission_global_word_is_derived :
  pipeline_emitted_word (pipeline_emit emission_timing 4 1) =
  pipeline_completed_word emission_timing 4 1.
Proof. apply pipeline_emitted_word_is_completed with (p:=emission_program);
  [apply emission_warm_trace|apply emission_warm_locally_valid]. Qed.
Example emission_same_round_fetch_precedes_join :
  pipeline_round_observations (pipeline_emit_round emission_timing 4 4) =
  [PipelineFetch 3;PipelineRetire 1].
Proof. vm_compute; reflexivity. Qed.
Example emission_two_schedules_common_word :
  lr_snapshot_resource_word (lr_pipeline_round_word_list (fun i=>i)
    (pipeline_emit emission_timing 4 1)) =
  lr_snapshot_resource_word (lr_pipeline_round_word_list (fun i=>i)
    (pipeline_emit emission_cold_timing 4 1)).
Proof.
  eapply pipeline_emitted_common_snapshot_word with (p:=emission_program) (t:=emission_timing)
    (q:=emission_cold_program) (u:=emission_cold_timing) (count:=4) (endpoint:=1);
    [exact emission_warm_trace|exact emission_cold_trace|lia|
      exact emission_warm_locally_valid|exact emission_cold_locally_valid].
Qed.
Example emission_coherence_without_global_word_premise :
  lr_pipeline_coherent (fun i=>i) emission_timing 4 1 (pipeline_emit emission_timing 4 1).
Proof. apply pipeline_emit_coherent with (p:=emission_program); [apply emission_warm_trace|lia]. Qed.
Example emission_fetch_ids_exact :
  pipeline_emitted_fetch_ids (pipeline_emit emission_timing 4 1) = [0;1;2;3].
Proof. exact (pipeline_emitted_fetch_ids_exact emission_program emission_timing 4 1
  _ emission_warm_trace ltac:(lia) emission_warm_locally_valid). Qed.
Example emission_truncated_image_prefix :
  pipeline_emitted_word (pipeline_emit emission_timing 2 0) =
  [PipelineFetch 0;PipelineFetch 1;PipelineRetire 0].
Proof. vm_compute; reflexivity. Qed.
Example emission_truncated_image_still_coherent :
  lr_pipeline_coherent (fun i=>i) emission_timing 2 0 (pipeline_emit emission_timing 2 0).
Proof.
  apply pipeline_emit_coherent with (p:=emission_program); [|lia].
  eapply lr_pipeline_trace_prefix; [apply emission_warm_trace|lia].
Qed.
Example emission_repeated_addresses_preserve_ids :
  lr_snapshot_resource_word (lr_pipeline_round_word_list (fun _=>0)
    (pipeline_emit emission_timing 4 0)) =
  [LRSnapshotIssue 0 0;LRSnapshotIssue 1 0;LRSnapshotIssue 2 0;LRSnapshotRetire 0].
Proof. vm_compute; reflexivity. Qed.
Example emission_no_duplicate_observations :
  NoDup (pipeline_emitted_word (pipeline_emit emission_timing 4 1)).
Proof.
  eapply pipeline_emission_nodup;
    [exact emission_warm_trace|exact emission_warm_locally_valid|apply pipeline_round_sequence_sorted].
Qed.

Example emission_missing_issue_invalid :
  ~ pipeline_local_emission emission_timing 4 0 (emission_round None []).
Proof.
  intros H. pose proof (proj2 (pipeline_local_issue _ _ _ _ H 0) ltac:(split; vm_compute; reflexivity || lia)).
  discriminate.
Qed.
Example emission_wrong_round_issue_invalid :
  ~ pipeline_local_emission emission_timing 4 0 (emission_round (Some 1) []).
Proof.
  intros H. pose proof (proj1 (pipeline_local_issue _ _ _ _ H 1) eq_refl) as [_ Htime].
  vm_compute in Htime. discriminate.
Qed.
Example emission_out_of_range_issue_invalid :
  ~ pipeline_local_emission emission_timing 4 0 (emission_round (Some 4) []).
Proof.
  intros H. pose proof (proj1 (pipeline_local_issue _ _ _ _ H 4) eq_refl) as [Hrange _]. lia.
Qed.
Example emission_missing_retirement_invalid :
  ~ pipeline_local_emission emission_timing 4 3 (emission_round None []).
Proof.
  intros H. pose proof (proj2 (pipeline_local_retire _ _ _ _ H 0) ltac:(split; vm_compute; reflexivity || lia)).
  contradiction.
Qed.
Example emission_premature_retirement_invalid :
  ~ pipeline_local_emission emission_timing 4 2 (emission_round (Some 2) [0]).
Proof.
  intros H. pose proof (proj1 (pipeline_local_retire _ _ _ _ H 0) (or_introl eq_refl)) as [_ Htime].
  vm_compute in Htime. discriminate.
Qed.
Example emission_duplicate_retirement_invalid :
  ~ pipeline_local_emission emission_timing 4 3 (emission_round None [0;0]).
Proof.
  intros H. pose proof (pipeline_local_retire_unique _ _ _ _ H) as Hunique.
  inversion Hunique as [|head rest Hnot Hrest]. apply Hnot. simpl; auto.
Qed.
Example emission_reversed_same_round_order_impossible :
  pipeline_round_observations (pipeline_emit_round emission_timing 4 4) <>
  [PipelineRetire 1;PipelineFetch 3].
Proof. vm_compute; discriminate. Qed.
Example emission_empty_segment_no_occurrences :
  pipeline_emit_round emission_timing 0 0 = emission_round None [].
Proof. reflexivity. Qed.
