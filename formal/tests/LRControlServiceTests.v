(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Composed control timing with a genuine LR request. Actual fetches are hit,
   miss; must fetches are miss, miss. The calculated remaining drain is shorter
   (one rather than two rounds), while whole-segment timing still dominates. *)
From Stdlib Require Import List Bool Arith Lia QArith Qminmax Lqa.
From WcetProof Require Import PipelineSchedule PipelineEmission LRPipelineTiming
  LRService LRSemantics LRFetchSemantics LRFetchAlignment LRFetchSnapshots
  LRControlSnapshots LRControlWords LRControlTiming CacheLRU LRFetchLRU LRControlWordsTests.
Import ListNotations.
Local Open Scope Q_scope.

Definition cs_instruction (a:nat) := a.
Definition cs_access := cache_must_access Nat.eq_dec 2 cs_instruction.
Definition cs_concrete_access := cache_concrete_access Nat.eq_dec 2 cs_instruction.
Definition cs_join : @age_cache nat nat -> @age_cache nat nat -> @age_cache nat nat := cache_must_join Nat.eq_dec.
Definition cs_warm := cs_concrete_access cache_empty 0%nat.
Definition cs_saved0 := cs_access cache_empty 0%nat.
Definition cs_saved1 := cs_access cs_saved0 1%nat.
Definition cs_snapshot_start : @lr_snapshot_state nat (@age_cache nat nat) := lr_snapshot_empty cache_empty.
Definition cs_actual_prefix :=
  [cw_round (Some 0%nat) [];cw_round (Some 1%nat) [];cw_round None [];cw_round None [0%nat]].
Definition cs_calculated_prefix :=
  [cw_round (Some 0%nat) [];cw_round (Some 1%nat) [];cw_round None [];cw_round None [];cw_round None [0%nat]].
Definition cs_actual_events : list (@lr_fetch_event nat (@age_cache nat nat)) :=
  [LRFetch 0%nat;LRFetch 1%nat;LRFetchIdle;LRFetchIdle;LRFetchRetire cs_saved0;
   LRFetchIdle;LRFetchIdle;LRFetchControl cs_saved1].
Definition cs_calculated_events : list (@lr_fetch_event nat (@age_cache nat nat)) :=
  [LRFetch 0%nat;LRFetch 1%nat;LRFetchIdle;LRFetchIdle;LRFetchIdle;LRFetchRetire cs_saved0;
   LRFetchIdle;LRFetchControl cs_saved1].
Definition cs_final := match lr_control_expand cs_access cs_join cw_address cw_actual_timing 1
  cs_actual_prefix cs_snapshot_start with Some (_,last) => last | None => cs_snapshot_start end.
Definition cs_before := @lr_fetch_initial (@age_cache nat nat) 1 cs_warm.
Definition cs_shadow : @lr_fetch_shadow_state (@age_cache nat nat) := lr_fetch_initial_shadow cache_empty.
Definition cs_packet_service (time:Q) := if Qle_bool 2 time then 1 else 0.
Definition cs_after : @lr_fetch_concrete_state (@age_cache nat nat) :=
  {|lr_fetch_concrete_cache:=cs_concrete_access (cs_concrete_access cs_warm 0%nat) 1%nat;
    lr_fetch_service:={|lr_service_clock:=6;
      lr_service_block:={|lr_busy_base:=1;lr_busy_work:=1|}|}|}.

Example cs_actual_trace : pipeline_round_trace cw_actual_program cw_actual_timing 2.
Proof. eapply lr_pipeline_trace_prefix; [exact cw_actual_trace|lia]. Qed.
Example cs_calculated_trace : pipeline_round_trace cw_calculated_program cw_calculated_timing 2.
Proof. eapply lr_pipeline_trace_prefix; [exact cw_calculated_trace|lia]. Qed.
Example cs_actual_emission : pipeline_emission cw_actual_timing 2 0 cs_actual_prefix.
Proof.
  change (pipeline_emission cw_actual_timing 2 0 (pipeline_emit cw_actual_timing 2 0)).
  eapply pipeline_emit_sound; exact cs_actual_trace.
Qed.
Example cs_calculated_emission : pipeline_emission cw_calculated_timing 2 0 cs_calculated_prefix.
Proof.
  change (pipeline_emission cw_calculated_timing 2 0 (pipeline_emit cw_calculated_timing 2 0)).
  eapply pipeline_emit_sound; exact cs_calculated_trace.
Qed.
Example cs_actual_prefix_coherent : lr_control_prefix_coherent cw_address cw_actual_timing 2 1 cs_actual_prefix.
Proof. split; [lia|]. eapply pipeline_emission_coherent; eauto using cs_actual_trace,cs_actual_emission. Qed.
Example cs_calculated_prefix_coherent : lr_control_prefix_coherent cw_address cw_calculated_timing 2 1 cs_calculated_prefix.
Proof. split; [lia|]. eapply pipeline_emission_coherent; eauto using cs_calculated_trace,cs_calculated_emission. Qed.
Example cs_actual_expansion : lr_control_expand cs_access cs_join cw_address cw_actual_timing 1
  cs_actual_prefix cs_snapshot_start = Some (cs_actual_events,cs_final).
Proof. reflexivity. Qed.
Example cs_calculated_expansion : lr_control_expand cs_access cs_join cw_address cw_calculated_timing 1
  cs_calculated_prefix cs_snapshot_start = Some (cs_calculated_events,cs_final).
Proof. reflexivity. Qed.
Example cs_actual_classifications :
  lr_fetch_actual_hits cache_hit cs_concrete_access cs_warm cs_actual_events = [true;false].
Proof. reflexivity. Qed.
Example cs_calculated_classifications :
  lr_fetch_must_hits cache_hit cs_access cs_join cache_empty cs_calculated_events = [false;false].
Proof. reflexivity. Qed.
Lemma cs_packet_service_guarantee : lr_server_service 1 1 1 2 cs_packet_service.
Proof.
  intros time Hstart Hend. unfold cs_packet_service.
  apply Q.max_lub; destruct (Qle_bool 2 time); lra.
Qed.
Lemma cs_packet_completion : lr_completion_semantics 1 cs_packet_service 2.
Proof.
  intros time Hwork. unfold cs_packet_service in Hwork.
  destruct (Qle_bool 2 time) eqn:Hfinish; [apply Qle_bool_iff,Hfinish|lra].
Qed.
Example cs_actual_service_run : lr_lru_run Nat.eq_dec 2 cs_instruction 1 1 1
  cs_actual_events cs_before cs_after.
Proof.
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  eapply lr_fetch_run_cons with (middle:=
    {|lr_fetch_concrete_cache:=cs_concrete_access (cs_concrete_access cs_warm 0%nat) 1%nat;
      lr_fetch_service:={|lr_service_clock:=2;
        lr_service_block:={|lr_busy_base:=1;lr_busy_work:=1|}|}|}).
  - apply lr_fetch_miss_step; [reflexivity|].
    apply lr_service_request_step with (finish:=2) (lastFinish:=2) (served:=cs_packet_service).
    + apply Qle_bool_iff; reflexivity.
    + apply Qle_bool_iff; reflexivity.
    + apply Qle_refl.
    + exact cs_packet_service_guarantee.
    + exact cs_packet_completion.
  - econstructor; [apply lr_fetch_idle_step|].
    econstructor; [apply lr_fetch_idle_step|].
    econstructor; [apply lr_fetch_retire_step|].
    econstructor; [apply lr_fetch_idle_step|].
    econstructor; [apply lr_fetch_idle_step|].
    econstructor; [apply lr_fetch_control_step|]. constructor.
Qed.
Example cs_initial_coverage : lr_lru_covers 1 1 cs_shadow cs_before.
Proof. apply lr_fetch_initial_covers,cache_empty_contains. Qed.
Example cs_complete_control_timing : lr_lru_covers 1 1
  (lr_lru_shadow_run Nat.eq_dec Nat.eq_dec 2 cs_instruction 2 cs_calculated_events cs_shadow) cs_after.
Proof.
  eapply lr_lru_control_rounded_timing_sound with
    (address:=cw_address) (requestSize:=1) (upperSize:=1)
    (p:=cw_actual_program) (t:=cw_actual_timing)
    (q:=cw_calculated_program) (u:=cw_calculated_timing)
    (count:=2%nat) (endpoint:=1%nat)
    (actual:=cs_actual_prefix) (calculated:=cs_calculated_prefix)
    (actualEvents:=cs_actual_events) (actualLast:=cs_final)
    (calculatedLast:=cs_final) (before:=cs_before).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_refl.
  - exact cs_actual_trace.
  - exact cs_calculated_trace.
  - intros; reflexivity.
  - exact cs_actual_prefix_coherent.
  - exact cs_calculated_prefix_coherent.
  - exact cs_actual_expansion.
  - exact cs_calculated_expansion.
  - split; [vm_compute;lia|]. intros j Hj.
    assert (j=0%nat \/ j=1%nat) as H by lia. destruct H; subst; reflexivity.
  - split; [vm_compute;lia|]. intros j Hj.
    assert (j=0%nat \/ j=1%nat) as H by lia. destruct H; subst; reflexivity.
  - exact cs_actual_service_run.
  - exact cs_initial_coverage.
Qed.
Example cs_residuals_reverse :
  lr_control_suffix_rounds cw_actual_timing 1 = 2%nat /\
  lr_control_suffix_rounds cw_calculated_timing 1 = 1%nat.
Proof. exact cw_residual_order_reverses. Qed.
Example cs_exact_clocks_and_retained_work :
  lr_service_clock (lr_fetch_service cs_after) == 6 /\
  lr_fetch_upper_clock (lr_lru_shadow_run Nat.eq_dec Nat.eq_dec 2 cs_instruction
    2 cs_calculated_events cs_shadow) == 8 /\
  lr_busy_work (lr_service_block (lr_fetch_service cs_after)) == 1.
Proof. repeat split; reflexivity. Qed.
Example cs_rounds_and_request_counts :
  lr_fetch_round_count cs_actual_events = 6%nat /\
  lr_fetch_round_count cs_calculated_events = 6%nat /\
  lr_fetch_actual_misses cache_hit cs_concrete_access cs_warm cs_actual_events = 1%nat /\
  lr_fetch_shadow_misses cache_hit cs_access cs_join cache_empty cs_calculated_events = 2%nat.
Proof. repeat split; reflexivity. Qed.
Example cs_control_ownership_empty : lr_snapshot_table_empty cs_final.
Proof.
  destruct (lr_control_expand_result cs_access cs_join cw_address cw_actual_timing 1 cs_actual_prefix
    cs_snapshot_start cs_actual_events cs_final cs_actual_expansion)
    as [prefix [last [saved [_ [_ [_ [_ Hempty]]]]]]]. exact Hempty.
Qed.
Print Assumptions cs_complete_control_timing.
