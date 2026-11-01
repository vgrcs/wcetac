(* SPDX-License-Identifier: BSD-3-Clause
   Nontrivial coherent ordinary prefix: the first actual fetch hits a warm
   one-entry cache while its empty must-cache abstraction charges a miss.
   Actual retirement is round 3, calculated retirement round 4. Retirement
   operands are reconstructed from saved post-access snapshots. *)
From Stdlib Require Import List Bool Arith Lia QArith Lqa.
From WcetProof Require Import PipelineSchedule PipelinePrefix CacheLRU LRSemantics
  LRFetchSemantics LRFetchAlignment LRFetchSnapshots LRFetchLRU LRPipelineTiming.
Import ListNotations.

Definition lp_unit_dec (x y : unit) : {x=y}+{x<>y}.
Proof. decide equality. Defined.
Definition lp_address (_ : nat) := tt.
Definition lp_instruction (_ : unit) := tt.
Definition lp_access := cache_must_access lp_unit_dec 1 lp_instruction.
Definition lp_actual_access := cache_concrete_access lp_unit_dec 1 lp_instruction.
Definition lp_join : @age_cache unit unit -> @age_cache unit unit -> @age_cache unit unit := cache_must_join lp_unit_dec.
Definition lp_warm : @age_cache unit unit := fun _ => Some (0,tt).
Definition lp_must : @age_cache unit unit := cache_empty.
Definition lp_program := PipelineProgram (fun _ => false) (fun _ => []).
Definition lp_calculated_program := PipelineProgram (fun i => Nat.eqb i 0) (fun _ => []).
Definition lp_timing := PipelineTiming
  (fun i => nth i [0;1;2] 0) (fun i => nth i [1;2;3] 0) (fun i => nth i [3;4;5] 0).
Definition lp_calculated_timing := PipelineTiming
  (fun i => nth i [0;1;2] 0) (fun i => nth i [2;3;4] 0) (fun i => nth i [4;5;6] 0).
Definition lp_round issue retired :=
  {|lr_pipeline_issue_id:=issue;lr_pipeline_retired_ids:=retired|}.
Definition lp_actual_rounds :=
  [lp_round (Some 0) [];lp_round (Some 1) [];lp_round (Some 2) [];lp_round None [0]].
Definition lp_calculated_rounds :=
  [lp_round (Some 0) [];lp_round (Some 1) [];lp_round (Some 2) [];
   lp_round None [];lp_round None [0]].
Definition lp_saved := lp_access lp_must tt.
Definition lp_actual_events : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt;LRFetch tt;LRFetch tt;LRFetchIdle;LRFetchRetire lp_saved].
Definition lp_calculated_events : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt;LRFetch tt;LRFetch tt;LRFetchIdle;LRFetchIdle;LRFetchRetire lp_saved].
Definition lp_snapshot_start : @lr_snapshot_state nat (@age_cache unit unit) := lr_snapshot_empty lp_must.
Definition lp_snapshot_last :=
  match lr_snapshot_expand Nat.eq_dec lp_access lp_join
    (lr_pipeline_round_word_list lp_address lp_actual_rounds) lp_snapshot_start with
  | Some (_,last) => last | None => lp_snapshot_start end.
Definition lp_before := @lr_fetch_initial (@age_cache unit unit) 1 lp_warm.
Definition lp_shadow := lr_fetch_initial_shadow lp_must.
Definition lp_after : @lr_fetch_concrete_state (@age_cache unit unit) :=
  {|lr_fetch_concrete_cache := lp_actual_access (lp_actual_access (lp_actual_access lp_warm tt) tt) tt;
    lr_fetch_service := {|lr_service_clock := 4;
      lr_service_block := lr_service_block (lr_service_initial 1)|}|}.

Ltac lp_wait := first [apply pipeline_wait_ready; vm_compute; reflexivity
  |apply pipeline_wait_blocked;[vm_compute;reflexivity|lp_wait]].
Ltac lp_cases i :=
  assert (i=0 \/ i=1 \/ i=2) as Hcases by lia;
  destruct Hcases as [Hcase|[Hcase|Hcase]]; subst i.
Example lp_actual_scheduler : pipeline_round_trace lp_program lp_timing 3.
Proof. constructor; intros i Hi; lp_cases i; try lp_wait; apply pipeline_tail_exists. Qed.
Example lp_calculated_scheduler : pipeline_round_trace lp_calculated_program lp_calculated_timing 3.
Proof. constructor; intros i Hi; lp_cases i; try lp_wait; apply pipeline_tail_exists. Qed.
Example lp_actual_coherent : lr_pipeline_coherent lp_address lp_timing 3 0 lp_actual_rounds.
Proof. constructor; vm_compute; reflexivity || lia. Qed.
Example lp_calculated_coherent :
  lr_pipeline_coherent lp_address lp_calculated_timing 3 0 lp_calculated_rounds.
Proof. constructor; vm_compute; reflexivity || lia. Qed.
Example lp_actual_snapshots :
  lr_snapshot_expand Nat.eq_dec lp_access lp_join
    (lr_pipeline_round_word_list lp_address lp_actual_rounds) lp_snapshot_start =
    Some (lp_actual_events,lp_snapshot_last).
Proof. reflexivity. Qed.
Example lp_calculated_snapshots :
  lr_snapshot_expand Nat.eq_dec lp_access lp_join
    (lr_pipeline_round_word_list lp_address lp_calculated_rounds) lp_snapshot_start =
    Some (lp_calculated_events,lp_snapshot_last).
Proof. reflexivity. Qed.
Example lp_actual_classification : lr_pipeline_classification lp_program 0
  (lr_fetch_actual_hits cache_hit lp_actual_access lp_warm lp_actual_events).
Proof. split; [vm_compute;lia|]. intros j Hj. assert (j=0) by lia. subst; reflexivity. Qed.
Example lp_calculated_classification : lr_pipeline_classification lp_calculated_program 0
  (lr_fetch_must_hits cache_hit lp_access lp_join lp_must lp_calculated_events).
Proof. split; [vm_compute;lia|]. intros j Hj. assert (j=0) by lia. subst; reflexivity. Qed.
Example lp_actual_misses_differ :
  lr_fetch_actual_misses cache_hit lp_actual_access lp_warm lp_actual_events = 0 /\
  lr_fetch_shadow_misses cache_hit lp_access lp_join lp_must lp_calculated_events = 1.
Proof. split; reflexivity. Qed.
Example lp_operational_actual_run :
  lr_lru_run lp_unit_dec 1 lp_instruction 1 1 1 lp_actual_events lp_before lp_after.
Proof.
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_idle_step|].
  econstructor; [apply lr_fetch_retire_step|]. constructor.
Qed.
Example lp_service_domination_from_scheduler_and_cache :
  lr_lru_covers 1 1
    (lr_lru_shadow_run lp_unit_dec lp_unit_dec 1 lp_instruction 2 lp_calculated_events lp_shadow) lp_after.
Proof.
  eapply lr_lru_pipeline_rounded_timing_sound with
    (address:=lp_address) (requestSize:=1%Q) (upperSize:=1%Q)
    (p:=lp_program) (t:=lp_timing) (q:=lp_calculated_program) (u:=lp_calculated_timing)
    (count:=3) (endpoint:=0) (actual:=lp_actual_rounds) (calculated:=lp_calculated_rounds)
    (actualEvents:=lp_actual_events) (actualLast:=lp_snapshot_last)
    (calculatedLast:=lp_snapshot_last) (before:=lp_before).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_refl.
  - exact lp_actual_scheduler.
  - exact lp_calculated_scheduler.
  - intros; reflexivity.
  - exact lp_actual_coherent.
  - exact lp_calculated_coherent.
  - exact lp_actual_snapshots.
  - exact lp_calculated_snapshots.
  - exact lp_actual_classification.
  - exact lp_calculated_classification.
  - exact lp_operational_actual_run.
  - apply lr_fetch_initial_covers. apply cache_empty_contains.
Qed.
Example lp_distinct_logical_round_counts :
  lr_fetch_round_count lp_actual_events = 4 /\ lr_fetch_round_count lp_calculated_events = 5.
Proof. split; reflexivity. Qed.
Example lp_exact_calculated_clock_and_actual_clock :
  lr_fetch_upper_clock
    (lr_lru_shadow_run lp_unit_dec lp_unit_dec 1 lp_instruction 2 lp_calculated_events lp_shadow) == 6 /\
  lr_service_clock (lr_fetch_service lp_after) == 4.
Proof. split; reflexivity. Qed.
