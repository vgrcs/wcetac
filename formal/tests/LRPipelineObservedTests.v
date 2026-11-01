(* SPDX-License-Identifier: BSD-3-Clause
   Local observed products compute labels from caches. These fixtures concern
   classified occurrence allocation; raw occurrence admission is separately
   established by local scheduler emission and its ID-coverage theorem. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import LRSemantics LRFetchSemantics LRFetchAlignment
  LRFetchSnapshots LRFetchClassification LRPipelineObserved PipelineSchedule
  PipelineEmission LRPipelineTiming CacheLRU LRFetchLRU.
Import ListNotations.
Open Scope nat_scope.

Definition observed_hit (cache : bool) (_ : unit) := cache.
Definition observed_access (_ : bool) (_ : unit) := true.
Definition observed_snapshots : @lr_snapshot_state nat bool := lr_snapshot_empty false.
Definition observed_raw : list (@lr_snapshot_event nat unit) :=
  [LRSnapshotIssue 0 tt;LRSnapshotIdle;LRSnapshotIssue 1 tt;LRSnapshotRetire 0;LRSnapshotRetire 1].
Definition observed_events : list (@lr_fetch_event unit bool) :=
  [LRFetch tt;LRFetchIdle;LRFetch tt;LRFetchRetire true;LRFetchRetire true].
Definition observed_final :=
  match lr_snapshot_expand Nat.eq_dec observed_access andb observed_raw observed_snapshots with
  | Some (_,final) => final | None => observed_snapshots end.
Definition observed_actual_labels : list (@lr_classified_event unit bool) :=
  [LRClassifiedFetch 0 tt false;LRClassifiedIdle;LRClassifiedFetch 1 tt false;
   LRClassifiedRetire true;LRClassifiedRetire true].
Definition observed_must_labels : list (@lr_classified_event unit bool) :=
  [LRClassifiedFetch 0 tt true;LRClassifiedIdle;LRClassifiedFetch 1 tt false;
   LRClassifiedRetire true;LRClassifiedRetire true].
Definition observed_before := @lr_fetch_initial bool 1 true.
Definition observed_after : @lr_fetch_concrete_state bool :=
  {|lr_fetch_concrete_cache:=true;
    lr_fetch_service:={|lr_service_clock:=3;
      lr_service_block:=lr_service_block (lr_service_initial 1)|}|}.
Definition observed_shadow := lr_fetch_initial_shadow false.
Definition observed_shadow_after :=
  lr_fetch_shadow_run observed_hit observed_access andb 3 observed_events observed_shadow.

Example observed_snapshot_computation :
  lr_snapshot_expand Nat.eq_dec observed_access andb observed_raw observed_snapshots =
  Some (observed_events,observed_final).
Proof. reflexivity. Qed.
Example observed_warm_actual_product :
  lr_observed_actual_run observed_hit observed_access observed_access andb 1 1 1 0
    observed_raw observed_snapshots observed_before observed_final observed_after observed_actual_labels.
Proof.
  eapply lr_observed_actual_cons with (event:=LRFetch tt); [reflexivity|apply lr_fetch_hit_step; reflexivity|].
  eapply lr_observed_actual_cons with (event:=LRFetchIdle); [reflexivity|apply lr_fetch_idle_step|].
  eapply lr_observed_actual_cons with (event:=LRFetch tt); [reflexivity|apply lr_fetch_hit_step; reflexivity|].
  eapply lr_observed_actual_cons with (event:=LRFetchRetire true); [reflexivity|apply lr_fetch_retire_step|].
  eapply lr_observed_actual_cons with (event:=LRFetchRetire true); [reflexivity|apply lr_fetch_retire_step|].
  constructor.
Qed.
Example observed_cold_must_product :
  lr_observed_must_run observed_hit observed_access andb 3 0 observed_raw observed_snapshots
    observed_shadow observed_final observed_shadow_after observed_must_labels.
Proof.
  eapply lr_observed_must_cons with (event:=LRFetch tt); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetchIdle); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetch tt); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetchRetire true); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetchRetire true); [reflexivity|].
  constructor.
Qed.
Example observed_cache_labels_differ :
  lr_classified_misses observed_actual_labels = [false;false] /\
  lr_classified_misses observed_must_labels = [true;false].
Proof. split; reflexivity. Qed.
Example observed_cache_clocks_differ :
  lr_service_clock (lr_fetch_service observed_after) == 3 /\
  lr_fetch_upper_clock observed_shadow_after == 5.
Proof. split; reflexivity. Qed.
Example observed_actual_projection_preserves_effects :
  lr_snapshot_expand Nat.eq_dec observed_access andb observed_raw observed_snapshots =
    Some (lr_classified_erase_list observed_actual_labels,observed_final) /\
  lr_classified_actual_run observed_hit observed_access 1 1 1 0 observed_actual_labels
    observed_before observed_after.
Proof. eapply lr_observed_actual_projection, observed_warm_actual_product. Qed.
Example observed_must_projection_preserves_effects :
  lr_snapshot_expand Nat.eq_dec observed_access andb observed_raw observed_snapshots =
    Some (lr_classified_erase_list observed_must_labels,observed_final) /\
  lr_classified_must_run observed_hit observed_access andb 3 0 observed_must_labels
    observed_shadow observed_shadow_after.
Proof. eapply lr_observed_must_projection, observed_cold_must_product. Qed.
Example observed_same_erasure_different_labels :
  lr_classified_erase_list observed_actual_labels = lr_classified_erase_list observed_must_labels /\
  observed_actual_labels <> observed_must_labels.
Proof. split; [reflexivity|discriminate]. Qed.
Example observed_actual_instrumentation_exists :
  exists labels, lr_observed_actual_run observed_hit observed_access observed_access andb 1 1 1 0
    observed_raw observed_snapshots observed_before observed_final observed_after labels /\
    lr_classified_erase_list labels = observed_events.
Proof.
  eapply lr_observed_actual_exists; [apply observed_snapshot_computation|].
  change (lr_fetch_run observed_hit observed_access 1 1 1
    (lr_classified_erase_list observed_actual_labels) observed_before observed_after).
  eapply lr_classified_actual_erasure. exact (proj2 observed_actual_projection_preserves_effects).
Qed.
Example observed_must_instrumentation_exists :
  exists labels, lr_observed_must_run observed_hit observed_access andb 3 0
    observed_raw observed_snapshots observed_shadow observed_final observed_shadow_after labels /\
    lr_classified_erase_list labels = observed_events.
Proof. eapply lr_observed_must_exists, observed_snapshot_computation. Qed.
Example observed_empty_actual :
  lr_observed_actual_run observed_hit observed_access observed_access andb 1 1 1 7
    [] observed_snapshots observed_before observed_snapshots observed_before [].
Proof. constructor. Qed.
Example observed_empty_must :
  lr_observed_must_run observed_hit observed_access andb 3 7
    [] observed_snapshots observed_shadow observed_snapshots observed_shadow [].
Proof. constructor. Qed.
Example observed_single_fetch_prefix : exists snapshots state,
  lr_observed_actual_run observed_hit observed_access observed_access andb 1 1 1 0
    [LRSnapshotIssue 0 tt] observed_snapshots observed_before snapshots state [LRClassifiedFetch 0 tt false] /\
  lr_snapshot_saved snapshots 0 = Some true /\ lr_fetch_concrete_cache state = true.
Proof.
  eexists; eexists. split.
  - eapply lr_observed_actual_cons with (event:=LRFetch tt); [reflexivity|apply lr_fetch_hit_step;reflexivity|constructor].
  - split; reflexivity.
Qed.
Example observed_retirement_clears_snapshots :
  lr_snapshot_saved observed_final 0 = None /\ lr_snapshot_saved observed_final 1 = None.
Proof. split; reflexivity. Qed.

Example observed_actual_miss_label_cannot_be_forged final after :
  ~ lr_observed_actual_run observed_hit observed_access observed_access andb 1 1 1 0
    [LRSnapshotIssue 0 tt] observed_snapshots observed_before final after [LRClassifiedFetch 0 tt true].
Proof.
  intros Hrun. destruct (lr_observed_actual_projection _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hrun) as [_ Hlabels].
  pose proof (lr_classified_actual_hits _ _ _ _ _ _ _ _ _ Hlabels) as Hbits.
  vm_compute in Hbits. discriminate.
Qed.
Example observed_must_hit_label_cannot_be_forged final after :
  ~ lr_observed_must_run observed_hit observed_access andb 3 0
    [LRSnapshotIssue 0 tt] observed_snapshots observed_shadow final after [LRClassifiedFetch 0 tt false].
Proof.
  intros Hrun. destruct (lr_observed_must_projection _ _ _ _ _ _ _ _ _ _ _ Hrun) as [_ Hlabels].
  pose proof (lr_classified_must_hits _ _ _ _ _ _ _ _ Hlabels) as Hbits.
  vm_compute in Hbits. discriminate.
Qed.
Example observed_classified_first_id_cannot_be_forged final after :
  ~ lr_observed_actual_run observed_hit observed_access observed_access andb 1 1 1 0
    [LRSnapshotIssue 0 tt] observed_snapshots observed_before final after [LRClassifiedFetch 9 tt false].
Proof.
  intros Hrun. destruct (lr_observed_actual_projection _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hrun) as [_ Hlabels].
  pose proof (lr_classified_actual_ids _ _ _ _ _ _ _ _ _ Hlabels) as Hids.
  vm_compute in Hids. discriminate.
Qed.
Example observed_classified_ids_cannot_be_reordered final after :
  ~ lr_observed_must_run observed_hit observed_access andb 3 0
    [LRSnapshotIssue 0 tt;LRSnapshotIssue 1 tt] observed_snapshots observed_shadow final after
    [LRClassifiedFetch 1 tt true;LRClassifiedFetch 0 tt false].
Proof.
  intros Hrun. destruct (lr_observed_must_projection _ _ _ _ _ _ _ _ _ _ _ Hrun) as [_ Hlabels].
  pose proof (lr_classified_must_ids _ _ _ _ _ _ _ _ Hlabels) as Hids.
  vm_compute in Hids. discriminate.
Qed.
Example observed_classified_ids_cannot_be_duplicated final after :
  ~ lr_observed_must_run observed_hit observed_access andb 3 0
    [LRSnapshotIssue 0 tt;LRSnapshotIssue 1 tt] observed_snapshots observed_shadow final after
    [LRClassifiedFetch 0 tt true;LRClassifiedFetch 0 tt false].
Proof.
  intros Hrun. destruct (lr_observed_must_projection _ _ _ _ _ _ _ _ _ _ _ Hrun) as [_ Hlabels].
  pose proof (lr_classified_must_ids _ _ _ _ _ _ _ _ Hlabels) as Hids.
  vm_compute in Hids. discriminate.
Qed.
Example observed_duplicate_live_raw_id_fails final after labels :
  ~ lr_observed_actual_run observed_hit observed_access observed_access andb 1 1 1 0
    [LRSnapshotIssue 0 tt;LRSnapshotIssue 0 tt] observed_snapshots observed_before final after labels.
Proof.
  intros Hrun. destruct (lr_observed_actual_projection _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hrun) as [Hexpand _].
  vm_compute in Hexpand. discriminate.
Qed.
Example observed_unissued_retirement_fails final after labels :
  ~ lr_observed_must_run observed_hit observed_access andb 3 0
    [LRSnapshotRetire 0] observed_snapshots observed_shadow final after labels.
Proof.
  intros Hrun. destruct (lr_observed_must_projection _ _ _ _ _ _ _ _ _ _ _ Hrun) as [Hexpand _].
  vm_compute in Hexpand. discriminate.
Qed.

(* End-to-end finite ordinary timing witness. Cache decisions are local;
   the scheduler and per-round emitter consume their derived labels. *)
Definition observed_lru_unit_dec (x y : unit) : {x=y}+{x<>y}.
Proof. decide equality. Defined.
Definition observed_lru_address (_ : nat) := tt.
Definition observed_lru_instruction (_ : unit) := tt.
Definition observed_lru_access := cache_must_access observed_lru_unit_dec 1 observed_lru_instruction.
Definition observed_lru_actual_access := cache_concrete_access observed_lru_unit_dec 1 observed_lru_instruction.
Definition observed_lru_join : @age_cache unit unit -> @age_cache unit unit -> @age_cache unit unit := cache_must_join observed_lru_unit_dec.
Definition observed_lru_warm : @age_cache unit unit := fun _ => Some (0,tt).
Definition observed_lru_must : @age_cache unit unit := cache_empty.
Definition observed_lru_program := PipelineProgram (fun _ => false) (fun _ => []).
Definition observed_lru_calculated_program := PipelineProgram (fun i => Nat.eqb i 0) (fun _ => []).
Definition observed_lru_timing := PipelineTiming
  (fun i => nth i [0;1;2] 0) (fun i => nth i [1;2;3] 0) (fun i => nth i [3;4;5] 0).
Definition observed_lru_calculated_timing := PipelineTiming
  (fun i => nth i [0;1;2] 0) (fun i => nth i [2;3;4] 0) (fun i => nth i [4;5;6] 0).
Definition observed_lru_round issue retired :=
  {|lr_pipeline_issue_id:=issue;lr_pipeline_retired_ids:=retired|}.
Definition observed_lru_actual_rounds :=
  [observed_lru_round (Some 0) [];observed_lru_round (Some 1) [];observed_lru_round (Some 2) [];observed_lru_round None [0]].
Definition observed_lru_calculated_rounds :=
  [observed_lru_round (Some 0) [];observed_lru_round (Some 1) [];observed_lru_round (Some 2) [];
   observed_lru_round None [];observed_lru_round None [0]].
Definition observed_lru_saved := observed_lru_access observed_lru_must tt.
Definition observed_lru_actual_events : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt;LRFetch tt;LRFetch tt;LRFetchIdle;LRFetchRetire observed_lru_saved].
Definition observed_lru_calculated_events : list (@lr_fetch_event unit (@age_cache unit unit)) :=
  [LRFetch tt;LRFetch tt;LRFetch tt;LRFetchIdle;LRFetchIdle;LRFetchRetire observed_lru_saved].
Definition observed_lru_snapshot_start : @lr_snapshot_state nat (@age_cache unit unit) := lr_snapshot_empty observed_lru_must.
Definition observed_lru_snapshot_last :=
  match lr_snapshot_expand Nat.eq_dec observed_lru_access observed_lru_join
    (lr_pipeline_round_word_list observed_lru_address observed_lru_actual_rounds) observed_lru_snapshot_start with
  | Some (_,last) => last | None => observed_lru_snapshot_start end.
Definition observed_lru_before := @lr_fetch_initial (@age_cache unit unit) 1 observed_lru_warm.
Definition observed_lru_shadow := lr_fetch_initial_shadow observed_lru_must.
Definition observed_lru_after : @lr_fetch_concrete_state (@age_cache unit unit) :=
  {|lr_fetch_concrete_cache := observed_lru_actual_access (observed_lru_actual_access (observed_lru_actual_access observed_lru_warm tt) tt) tt;
    lr_fetch_service := {|lr_service_clock := 4;
      lr_service_block := lr_service_block (lr_service_initial 1)|}|}.

Definition observed_lru_actual_labels : list (@lr_classified_event unit (@age_cache unit unit)) :=
  [LRClassifiedFetch 0 tt false;LRClassifiedFetch 1 tt false;LRClassifiedFetch 2 tt false;
   LRClassifiedIdle;LRClassifiedRetire observed_lru_saved].
Definition observed_lru_must_labels : list (@lr_classified_event unit (@age_cache unit unit)) :=
  [LRClassifiedFetch 0 tt true;LRClassifiedFetch 1 tt false;LRClassifiedFetch 2 tt false;
   LRClassifiedIdle;LRClassifiedIdle;LRClassifiedRetire observed_lru_saved].
Definition observed_lru_shadow_after := lr_lru_shadow_run observed_lru_unit_dec observed_lru_unit_dec
  1 observed_lru_instruction 2 observed_lru_calculated_events observed_lru_shadow.
Definition observed_lru_resources (_ : nat) : list nat := [].
Ltac observed_lru_wait := first [apply pipeline_wait_ready; vm_compute; reflexivity
  |apply pipeline_wait_blocked; [vm_compute;reflexivity|observed_lru_wait]].
Ltac observed_lru_cases i :=
  assert (i=0 \/ i=1 \/ i=2) as Hcases by lia;
  destruct Hcases as [Hcase|[Hcase|Hcase]]; subst i.
Example observed_lru_actual_cache_product :
  lr_observed_actual_run cache_hit observed_lru_actual_access observed_lru_access observed_lru_join 1 1 1 0
    (lr_pipeline_round_word_list observed_lru_address observed_lru_actual_rounds)
    observed_lru_snapshot_start observed_lru_before observed_lru_snapshot_last observed_lru_after
    observed_lru_actual_labels.
Proof.
  eapply lr_observed_actual_cons with (event:=LRFetch tt); [reflexivity|apply lr_fetch_hit_step;reflexivity|].
  eapply lr_observed_actual_cons with (event:=LRFetch tt); [reflexivity|apply lr_fetch_hit_step;reflexivity|].
  eapply lr_observed_actual_cons with (event:=LRFetch tt); [reflexivity|apply lr_fetch_hit_step;reflexivity|].
  eapply lr_observed_actual_cons with (event:=LRFetchIdle); [reflexivity|apply lr_fetch_idle_step|].
  eapply lr_observed_actual_cons with (event:=LRFetchRetire observed_lru_saved); [reflexivity|apply lr_fetch_retire_step|].
  constructor.
Qed.
Example observed_lru_must_cache_product :
  lr_observed_must_run cache_hit observed_lru_access observed_lru_join 2 0
    (lr_pipeline_round_word_list observed_lru_address observed_lru_calculated_rounds)
    observed_lru_snapshot_start observed_lru_shadow observed_lru_snapshot_last observed_lru_shadow_after
    observed_lru_must_labels.
Proof.
  eapply lr_observed_must_cons with (event:=LRFetch tt); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetch tt); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetch tt); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetchIdle); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetchIdle); [reflexivity|].
  eapply lr_observed_must_cons with (event:=LRFetchRetire observed_lru_saved); [reflexivity|].
  constructor.
Qed.
Example observed_lru_actual_label_scheduler :
  pipeline_round_trace (lr_classified_program observed_lru_resources observed_lru_actual_labels)
    observed_lru_timing 3.
Proof. constructor; intros i Hi; observed_lru_cases i; try observed_lru_wait; apply pipeline_tail_exists. Qed.
Example observed_lru_must_label_scheduler :
  pipeline_round_trace (lr_classified_program observed_lru_resources observed_lru_must_labels)
    observed_lru_calculated_timing 3.
Proof. constructor; intros i Hi; observed_lru_cases i; try observed_lru_wait; apply pipeline_tail_exists. Qed.
Example observed_lru_actual_local_emission :
  pipeline_emission observed_lru_timing 3 0 observed_lru_actual_rounds.
Proof.
  change (pipeline_emission observed_lru_timing 3 0 (pipeline_emit observed_lru_timing 3 0)).
  eapply pipeline_emit_sound, observed_lru_actual_label_scheduler.
Qed.
Example observed_lru_must_local_emission :
  pipeline_emission observed_lru_calculated_timing 3 0 observed_lru_calculated_rounds.
Proof.
  change (pipeline_emission observed_lru_calculated_timing 3 0 (pipeline_emit observed_lru_calculated_timing 3 0)).
  eapply pipeline_emit_sound, observed_lru_must_label_scheduler.
Qed.
Example observed_lru_final_timing_without_global_premises :
  lr_lru_covers 1 1 observed_lru_shadow_after observed_lru_after.
Proof.
  eapply lr_lru_observed_pipeline_timing_sound with
    (address_eq_dec:=observed_lru_unit_dec) (value_eq_dec:=observed_lru_unit_dec)
    (capacity:=1) (instruction:=observed_lru_instruction) (address:=observed_lru_address)
    (requestSize:=1%Q) (upperSize:=1%Q) (resources:=observed_lru_resources)
    (t:=observed_lru_timing) (u:=observed_lru_calculated_timing) (count:=3) (endpoint:=0)
    (actual:=observed_lru_actual_rounds) (calculated:=observed_lru_calculated_rounds)
    (actualLabels:=observed_lru_actual_labels) (calculatedLabels:=observed_lru_must_labels)
    (actualLast:=observed_lru_snapshot_last) (calculatedLast:=observed_lru_snapshot_last)
    (before:=observed_lru_before) (shadow:=observed_lru_shadow).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_refl.
  - exact observed_lru_actual_label_scheduler.
  - exact observed_lru_must_label_scheduler.
  - lia.
  - exact observed_lru_actual_local_emission.
  - exact observed_lru_must_local_emission.
  - exact observed_lru_actual_cache_product.
  - exact observed_lru_must_cache_product.
  - apply lr_fetch_initial_covers, cache_empty_contains.
Qed.
Example observed_lru_distinct_clocks_and_bits :
  lr_service_clock (lr_fetch_service observed_lru_after) == 4 /\
  lr_fetch_upper_clock observed_lru_shadow_after == 6 /\
  lr_classified_misses observed_lru_actual_labels = [false;false;false] /\
  lr_classified_misses observed_lru_must_labels = [true;false;false].
Proof. repeat split; reflexivity. Qed.
Print Assumptions observed_lru_final_timing_without_global_premises.

(* Only three occurrences have issued at endpoint zero. A longer available
   segment creates no requirement for ninety-seven unobserved cache labels. *)
Example observed_lru_unobserved_suffix_needs_no_classifications :
  lr_lru_covers 1 1 observed_lru_shadow_after observed_lru_after.
Proof.
  eapply lr_lru_observed_pipeline_timing_sound with
    (address_eq_dec:=observed_lru_unit_dec) (value_eq_dec:=observed_lru_unit_dec)
    (capacity:=1) (instruction:=observed_lru_instruction) (address:=observed_lru_address)
    (requestSize:=1%Q) (upperSize:=1%Q) (resources:=observed_lru_resources)
    (t:=observed_lru_timing) (u:=observed_lru_calculated_timing) (count:=100) (endpoint:=0)
    (actual:=observed_lru_actual_rounds) (calculated:=observed_lru_calculated_rounds)
    (actualLabels:=observed_lru_actual_labels) (calculatedLabels:=observed_lru_must_labels)
    (actualLast:=observed_lru_snapshot_last) (calculatedLast:=observed_lru_snapshot_last)
    (before:=observed_lru_before) (shadow:=observed_lru_shadow).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_refl.
  - exact observed_lru_actual_label_scheduler.
  - exact observed_lru_must_label_scheduler.
  - lia.
  - exact observed_lru_actual_local_emission.
  - exact observed_lru_must_local_emission.
  - exact observed_lru_actual_cache_product.
  - exact observed_lru_must_cache_product.
  - apply lr_fetch_initial_covers, cache_empty_contains.
Qed.
