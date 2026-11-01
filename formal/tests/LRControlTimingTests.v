(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Concrete LRU control completion with distinct actual/calculated schedules.
   The actual warm cache hits where the must abstraction charges a miss. A
   nonempty LR history is retained through the complete control segment. *)
From Stdlib Require Import List Arith Lia QArith.
From WcetProof Require Import PipelineSchedule PipelineControlTasks PipelineControlTiming
  LRService LRSemantics LRFetchSemantics LRFetchAlignment LRFetchSnapshots LRControlSnapshots
  LRControlWords LRControlTiming CacheLRU LRFetchLRU LRPipelineTiming
  LRPipelineTimingTests LRControlBoundaryTests.
Import ListNotations.

Definition ct_selected_saved := lp_access lp_saved tt.
Definition ct_actual_events : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt; LRFetch tt; LRFetch tt; LRFetchIdle; LRFetchRetire lp_saved;
   LRFetchIdle; LRFetchControl ct_selected_saved].
Definition ct_calculated_events : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt; LRFetch tt; LRFetch tt; LRFetchIdle; LRFetchIdle; LRFetchRetire lp_saved;
   LRFetchIdle; LRFetchControl ct_selected_saved].
Definition ct_final := match lr_control_expand lp_access lp_join lp_address lp_timing 1 lp_actual_rounds
  lp_snapshot_start with Some (_,final) => final | None => lp_snapshot_start end.
Definition ct_before : @lr_fetch_concrete_state (@age_cache unit unit) :=
  {| lr_fetch_concrete_cache := lp_warm; lr_fetch_service := boundary_service |}.
Definition ct_shadow : @lr_fetch_shadow_state (@age_cache unit unit) :=
  {| lr_fetch_shadow_cache := lp_must; lr_fetch_upper_clock := 4 |}.
Definition ct_after : @lr_fetch_concrete_state (@age_cache unit unit) :=
  {| lr_fetch_concrete_cache := lp_actual_access (lp_actual_access (lp_actual_access lp_warm tt) tt) tt;
     lr_fetch_service := {| lr_service_clock := 7;
       lr_service_block := lr_service_block boundary_service |} |}.

Example ct_actual_expansion : lr_control_expand lp_access lp_join lp_address lp_timing 1
  lp_actual_rounds lp_snapshot_start = Some (ct_actual_events,ct_final).
Proof. reflexivity. Qed.
Example ct_calculated_expansion : lr_control_expand lp_access lp_join lp_address lp_calculated_timing 1
  lp_calculated_rounds lp_snapshot_start = Some (ct_calculated_events,ct_final).
Proof. reflexivity. Qed.
Example ct_actual_prefix : lr_control_prefix_coherent lp_address lp_timing 3 1 lp_actual_rounds.
Proof. split; [lia|exact lp_actual_coherent]. Qed.
Example ct_calculated_prefix : lr_control_prefix_coherent lp_address lp_calculated_timing 3 1 lp_calculated_rounds.
Proof. split; [lia|exact lp_calculated_coherent]. Qed.
Example ct_actual_classification : lr_pipeline_classification lp_program 1
  (lr_fetch_actual_hits cache_hit lp_actual_access lp_warm ct_actual_events).
Proof. split; [vm_compute;lia|]. intros j Hj. assert (j=0 \/ j=1) as H by lia. destruct H; subst; reflexivity. Qed.
Example ct_calculated_classification : lr_pipeline_classification lp_calculated_program 1
  (lr_fetch_must_hits cache_hit lp_access lp_join lp_must ct_calculated_events).
Proof. split; [vm_compute;lia|]. intros j Hj. assert (j=0 \/ j=1) as H by lia. destruct H; subst; reflexivity. Qed.
Example ct_actual_run : lr_lru_run lp_unit_dec 1 lp_instruction 1 1 1 ct_actual_events ct_before ct_after.
Proof.
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_idle_step|].
  econstructor; [apply lr_fetch_retire_step|].
  econstructor; [apply lr_fetch_idle_step|].
  econstructor; [apply lr_fetch_control_step|]. constructor.
Qed.
Example ct_initial_coverage : lr_lru_covers 1 1 ct_shadow ct_before.
Proof. split; [apply cache_empty_contains|]. split; apply Qle_bool_iff; reflexivity. Qed.
Example ct_complete_control_timing : lr_lru_covers 1 1
  (lr_lru_shadow_run lp_unit_dec lp_unit_dec 1 lp_instruction 2 ct_calculated_events ct_shadow) ct_after.
Proof.
  eapply lr_lru_control_rounded_timing_sound with
    (address:=lp_address) (requestSize:=1%Q) (upperSize:=1%Q)
    (p:=lp_program) (t:=lp_timing) (q:=lp_calculated_program) (u:=lp_calculated_timing)
    (count:=3) (endpoint:=1) (actual:=lp_actual_rounds) (calculated:=lp_calculated_rounds)
    (actualEvents:=ct_actual_events) (actualLast:=ct_final)
    (calculatedLast:=ct_final) (before:=ct_before).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_refl.
  - exact lp_actual_scheduler.
  - exact lp_calculated_scheduler.
  - intros; reflexivity.
  - exact ct_actual_prefix.
  - exact ct_calculated_prefix.
  - exact ct_actual_expansion.
  - exact ct_calculated_expansion.
  - exact ct_actual_classification.
  - exact ct_calculated_classification.
  - exact ct_actual_run.
  - exact ct_initial_coverage.
Qed.
Example ct_differing_totals : lr_fetch_round_count ct_actual_events = 5 /\
  lr_fetch_round_count ct_calculated_events = 6.
Proof. split; reflexivity. Qed.
Example ct_exact_clocks_and_preserved_history :
  lr_service_clock (lr_fetch_service ct_after) == 7 /\
  lr_fetch_upper_clock (lr_lru_shadow_run lp_unit_dec lp_unit_dec 1 lp_instruction
    2 ct_calculated_events ct_shadow) == 11 /\
  lr_busy_work (lr_service_block (lr_fetch_service ct_after)) == 2.
Proof. repeat split; reflexivity. Qed.
Example ct_flushed_younger_ownership_absent : lr_snapshot_table_empty ct_final.
Proof.
  destruct (lr_control_expand_result lp_access lp_join lp_address lp_timing 1 lp_actual_rounds
    lp_snapshot_start ct_actual_events ct_final ct_actual_expansion)
    as [prefix [last [saved [_ [_ [_ [_ Hempty]]]]]]]. exact Hempty.
Qed.
Example ct_duration_is_derived_stage_rank : lr_control_suffix_rounds lp_timing 1 =
  control_stage_rank (pipeline_control_stage lp_program lp_timing 1).
Proof. eapply lr_control_suffix_from_stage; [exact lp_actual_scheduler|lia]. Qed.

Definition ct_first_actual : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt; LRFetchIdle; LRFetchIdle; LRFetchIdle; LRFetchControl lp_saved].
Definition ct_first_calculated : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt; LRFetchIdle; LRFetchIdle; LRFetchIdle; LRFetchIdle; LRFetchControl lp_saved].
Definition ct_first_final := match lr_control_expand lp_access lp_join lp_address lp_timing 0 []
  lp_snapshot_start with Some (_,final) => final | None => lp_snapshot_start end.
Definition ct_first_after : @lr_fetch_concrete_state (@age_cache unit unit) :=
  {| lr_fetch_concrete_cache := lp_actual_access lp_warm tt;
     lr_fetch_service := {| lr_service_clock := 6;
       lr_service_block := lr_service_block boundary_service |} |}.
Example ct_first_complete_control_timing : lr_lru_covers 1 1
  (lr_lru_shadow_run lp_unit_dec lp_unit_dec 1 lp_instruction 2 ct_first_calculated ct_shadow) ct_first_after.
Proof.
  eapply lr_lru_control_rounded_timing_sound with
    (address:=lp_address) (requestSize:=1%Q) (upperSize:=1%Q)
    (p:=lp_program) (t:=lp_timing) (q:=lp_calculated_program) (u:=lp_calculated_timing)
    (count:=3) (endpoint:=0) (actual:=[]) (calculated:=[])
    (actualEvents:=ct_first_actual) (actualLast:=ct_first_final)
    (calculatedLast:=ct_first_final) (before:=ct_before).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_refl.
  - exact lp_actual_scheduler.
  - exact lp_calculated_scheduler.
  - intros; reflexivity.
  - split; [lia|reflexivity].
  - split; [lia|reflexivity].
  - reflexivity.
  - reflexivity.
  - split; [vm_compute;lia|]. intros j Hj. assert (j=0) by lia. subst; reflexivity.
  - split; [vm_compute;lia|]. intros j Hj. assert (j=0) by lia. subst; reflexivity.
  - econstructor; [apply lr_fetch_hit_step; reflexivity|].
    econstructor; [apply lr_fetch_idle_step|].
    econstructor; [apply lr_fetch_idle_step|].
    econstructor; [apply lr_fetch_idle_step|].
    econstructor; [apply lr_fetch_control_step|]. constructor.
  - exact ct_initial_coverage.
Qed.
Print Assumptions ct_complete_control_timing.
Print Assumptions ct_first_complete_control_timing.
