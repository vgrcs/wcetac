(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import PipelineSchedule PipelineEmission LRFetchClassification LRObservedCoverage
  LRFetchAlignment LRPipelineTimingTests LRFetchClassificationTests.
Import ListNotations.

Lemma coverage_actual_local_emission : pipeline_emission lp_timing 3 0 lp_actual_rounds.
Proof.
  change (pipeline_emission lp_timing 3 0 (pipeline_emit lp_timing 3 0)).
  apply pipeline_emit_sound with (p:=lp_program). exact lp_actual_scheduler.
Qed.
Lemma coverage_must_local_emission : pipeline_emission lp_calculated_timing 3 0 lp_calculated_rounds.
Proof.
  change (pipeline_emission lp_calculated_timing 3 0 (pipeline_emit lp_calculated_timing 3 0)).
  apply pipeline_emit_sound with (p:=lp_calculated_program). exact lp_calculated_scheduler.
Qed.
Example coverage_actual_endpoint_is_observed :
  0 < length (lr_fetch_actual_hits CacheLRU.cache_hit lp_actual_access lp_warm lp_actual_events).
Proof.
  eapply lr_observed_actual_endpoint_covered with
    (address:=lp_address) (must_access:=lp_access) (must_join:=lp_join)
    (p:=lp_program) (t:=lp_timing) (count:=3) (rounds:=lp_actual_rounds)
    (initial:=lp_snapshot_start) (last:=lp_snapshot_last).
  - exact lp_actual_scheduler.
  - lia.
  - exact coverage_actual_local_emission.
  - exact lp_actual_snapshots.
Qed.
Example coverage_must_endpoint_is_observed :
  0 < length (lr_fetch_must_hits CacheLRU.cache_hit lp_access lp_join lp_must lp_calculated_events).
Proof.
  eapply lr_observed_must_endpoint_covered with
    (address:=lp_address) (p:=lp_calculated_program) (t:=lp_calculated_timing) (count:=3)
    (rounds:=lp_calculated_rounds) (initial:=lp_snapshot_start) (last:=lp_snapshot_last).
  - exact lp_calculated_scheduler.
  - lia.
  - exact coverage_must_local_emission.
  - exact lp_calculated_snapshots.
Qed.
Example coverage_actual_label_ids_match_emitter :
  lr_classified_ids classification_actual_labels = pipeline_emitted_fetch_ids lp_actual_rounds.
Proof.
  eapply lr_observed_actual_ids_match with
    (address:=lp_address) (must_access:=lp_access) (must_join:=lp_join)
    (p:=lp_program) (t:=lp_timing) (count:=3) (endpoint:=0)
    (initial:=lp_snapshot_start) (last:=lp_snapshot_last).
  - exact lp_actual_scheduler.
  - lia.
  - exact coverage_actual_local_emission.
  - exact lp_actual_snapshots.
  - exact classification_actual_from_local_steps.
Qed.
Example coverage_must_label_ids_match_emitter :
  lr_classified_ids classification_must_labels = pipeline_emitted_fetch_ids lp_calculated_rounds.
Proof.
  eapply lr_observed_must_ids_match with
    (address:=lp_address) (must_access:=lp_access) (must_join:=lp_join)
    (p:=lp_calculated_program) (t:=lp_calculated_timing) (count:=3) (endpoint:=0)
    (initial:=lp_snapshot_start) (last:=lp_snapshot_last).
  - exact lp_calculated_scheduler.
  - lia.
  - exact coverage_must_local_emission.
  - exact lp_calculated_snapshots.
  - exact classification_must_from_local_steps.
Qed.
Print Assumptions coverage_actual_endpoint_is_observed.
Print Assumptions coverage_actual_label_ids_match_emitter.
Print Assumptions coverage_must_label_ids_match_emitter.
