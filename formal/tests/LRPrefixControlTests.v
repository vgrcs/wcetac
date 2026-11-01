(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import PipelineObserved PipelineControlTasks PipelineSelectedPrefix
  LRService LRSemantics LRFetchSemantics LRFetchSnapshots LRControlSnapshots LRPrefixProduct LRPrefixControl.
Import ListNotations.

Definition control_test_hit (cache : option nat) address :=
  match cache with Some saved => Nat.eqb saved address | None => false end.
Definition control_test_access (_ : option nat) (address : nat) := Some address.
Definition control_test_join (cache saved : option nat) :=
  match cache,saved with Some a,Some b => if Nat.eqb a b then Some a else None | _,_ => None end.
Definition control_test_resources (_ : nat) : list nat := [].
Definition control_test_prefix addresses cache permits :=
  lr_prefix_product_run addresses control_test_hit control_test_access control_test_join
    control_test_resources permits observed_empty (lr_snapshot_empty cache).
Definition control_test_drain addresses cache permits :=
  match control_test_prefix addresses cache permits with
  | None => None
  | Some (prefix,_,state) => lr_selected_run control_test_access control_test_join
      control_test_resources (observed_retired prefix)
      (selected_rank (selected_status_at prefix (observed_retired prefix))) prefix state
  end.
Definition control_test_summary addresses cache permits :=
  match control_test_drain addresses cache permits with
  | None => None
  | Some (prefix,events,state) => Some
      (observed_round prefix,observed_issued prefix,observed_retired prefix,
        events,lr_snapshot_cache state)
  end.
Definition control_test_saved addresses cache permits i :=
  match control_test_drain addresses cache permits with
  | None => None | Some (_,_,state) => Some (lr_snapshot_saved state i) end.

Example control_cold_first_issue_publishes_before_drain :
  control_test_summary (fun i => i) None [true] =
    Some (5,1,1,[LRFetchIdle;LRFetchIdle;LRFetchIdle;LRFetchIdle;LRFetchControl (Some 0)],Some 0).
Proof. reflexivity. Qed.
Example control_warm_first_issue_requires_three_remaining_rounds :
  control_test_summary (fun i => i) (Some 0) [true] =
    Some (4,1,1,[LRFetchIdle;LRFetchIdle;LRFetchIdle;LRFetchControl (Some 0)],Some 0).
Proof. reflexivity. Qed.
Example control_pending_ex_does_not_complete_younger_work :
  control_test_summary (fun i => i) None [true;true;true] =
    Some (5,3,1,[LRFetchIdle;LRFetchIdle;LRFetchControl (Some 0)],None).
Proof. reflexivity. Qed.
Example control_pending_mem_takes_one_observed_round :
  control_test_summary (fun i => i) None [true;true;true;true] =
    Some (5,3,1,[LRFetchIdle;LRFetchControl (Some 0)],None).
Proof. reflexivity. Qed.
Example control_already_retired_predecessor_is_not_selected_again :
  control_test_summary (fun i => i) None [true;true;true;true;true] =
    Some (6,3,2,[LRFetchIdle;LRFetchControl (Some 1)],None).
Proof. reflexivity. Qed.
Example control_own_snapshot_removed_once :
  control_test_saved (fun i => i) None [true;true;true] 0 = Some None.
Proof. reflexivity. Qed.
Example control_younger_saved_snapshot_discarded :
  control_test_saved (fun i => i) None [true;true;true] 2 = Some None.
Proof. reflexivity. Qed.
Example control_unissued_snapshot_stays_absent :
  control_test_saved (fun i => i) None [true;true;true] 3 = Some None.
Proof. reflexivity. Qed.
Example control_repeated_address_keeps_occurrence_identity :
  control_test_summary (fun _ => 7) None [true;true;true] =
    Some (5,3,1,[LRFetchIdle;LRFetchIdle;LRFetchControl (Some 7)],Some 7).
Proof. reflexivity. Qed.
Example control_empty_prefix_has_no_selected_execution :
  control_test_drain (fun i => i) None [] = None.
Proof. reflexivity. Qed.

Definition control_test_mem := ObservedPrefix 4
  [ObservedIssue 0 true;ObservedIssue 1 true;ObservedIssue 2 true] [2;3] [].
Definition control_test_snapshots : @lr_snapshot_state nat (option nat) :=
  {| lr_snapshot_cache := Some 2;
     lr_snapshot_saved := fun i => if i <? 3 then Some (Some i) else None |}.
Example control_young_cache_effect_not_rolled_back :
  match lr_selected_round control_test_access control_test_join control_test_resources
    control_test_mem control_test_snapshots with
  | Some (_,_,after) => lr_snapshot_cache after | None => Some 99 end = None.
Proof. reflexivity. Qed.
Example control_snapshot_selection_not_current_cache :
  match lr_selected_round control_test_access control_test_join control_test_resources
    control_test_mem control_test_snapshots with
  | Some (_,events,_) => events | None => [] end = [LRFetchIdle;LRFetchControl (Some 0)].
Proof. reflexivity. Qed.
Example control_missing_selected_snapshot_fails :
  lr_selected_round control_test_access control_test_join control_test_resources
    control_test_mem (lr_snapshot_empty (Some 2)) = None.
Proof. reflexivity. Qed.
Example control_insufficient_drain_fuel_fails :
  lr_selected_run control_test_access control_test_join control_test_resources 0 0
    control_test_mem control_test_snapshots = None.
Proof. reflexivity. Qed.
Example control_cannot_select_younger_before_oldest :
  lr_selected_run control_test_access control_test_join control_test_resources 1 4
    control_test_mem control_test_snapshots = None.
Proof. reflexivity. Qed.
Example control_completed_driver_does_not_run_again :
  match control_test_drain (fun i => i) None [true;true;true] with
  | Some (prefix,_,state) =>
      match lr_selected_run control_test_access control_test_join control_test_resources 0 4 prefix state with
      | Some (final,events,_) => Some (observed_round final,events)
      | None => None end
  | None => None end = Some (5,[]).
Proof. reflexivity. Qed.
Example control_cannot_reuse_retired_snapshot :
  match control_test_drain (fun i => i) None [true;true;true] with
  | Some (_,_,state) => lr_snapshot_step Nat.eq_dec control_test_access control_test_join
      (LRSnapshotControl 0) state
  | None => None end = None.
Proof. reflexivity. Qed.

Example control_general_admitted_prefix_needs_no_future_schedule resources prefix state :
  observed_wf prefix -> observed_tail_pending prefix ->
  observed_retired prefix < observed_issued prefix -> lr_observed_support prefix state ->
  exists stage final saved after,
    selected_status_at prefix (observed_retired prefix) = SelectedPending stage /\
    lr_selected_run control_test_access control_test_join resources
      (observed_retired prefix) (control_stage_rank stage) prefix state =
      Some (final,repeat LRFetchIdle (control_stage_rank stage) ++ [LRFetchControl saved],after) /\
    selected_status_at final (observed_retired prefix) = SelectedDone /\
    observed_round final = observed_round prefix + control_stage_rank stage /\
    lr_snapshot_saved state (observed_retired prefix) = Some saved /\
    lr_snapshot_cache after = control_test_join (lr_snapshot_cache state) saved /\
    lr_snapshot_table_empty after /\ control_stage_rank stage <= 4.
Proof. apply lr_selected_prefix_completion. Qed.

Definition control_test_nonempty_service : @lr_fetch_concrete_state nat :=
  {| lr_fetch_concrete_cache := 2;
     lr_fetch_service := {| lr_service_clock := (7#2)%Q;
       lr_service_block := {| lr_busy_base := (1#2)%Q; lr_busy_work := 9%Q |} |} |}.
Definition control_test_idle (state : @lr_fetch_concrete_state nat) :=
  {| lr_fetch_concrete_cache := lr_fetch_concrete_cache state;
     lr_fetch_service := lr_fetch_ordinary_service (lr_fetch_service state) |}.
Example control_two_rounds_with_nonempty_lr_history :
  lr_fetch_run (fun (_ _ : nat) => true) (fun (_ address : nat) => address) 1%Q 1%Q 1%Q
    [LRFetchIdle;LRFetchIdle;LRFetchControl (Some 0)] control_test_nonempty_service
    (control_test_idle (control_test_idle control_test_nonempty_service)).
Proof. econstructor; [constructor|]. econstructor; [constructor|].
  econstructor; [constructor|constructor]. Qed.
Example control_fractional_clock_retained_through_flush :
  (lr_service_clock (lr_fetch_service (control_test_idle (control_test_idle control_test_nonempty_service))) == 11#2)%Q.
Proof. reflexivity. Qed.
Example control_nonempty_period_not_reset :
  lr_service_block (lr_fetch_service (control_test_idle (control_test_idle control_test_nonempty_service))) =
    {| lr_busy_base := (1#2)%Q; lr_busy_work := 9%Q |}.
Proof. reflexivity. Qed.
