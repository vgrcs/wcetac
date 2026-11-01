(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Instantiated LRU boundary checks with two completed requests already in the
   LR history. The supplied cover is at the end of the control driver, not an
   inference from its logical-stage rank to elapsed service time. *)
From Stdlib Require Import List Arith Lia QArith Qminmax Lqa.
From WcetProof Require Import LRService LRSemantics LRHistory LRHistoryEmbedding
  LRFetchSemantics LRFetchSnapshots LRControlSnapshots PipelineControlTasks
  LRControlBoundary CacheLRU LRFetchLRU CacheLRUTests LRHistoryEmbeddingTests.
Import ListNotations.
Local Open Scope Q_scope.

Definition boundary_cache0 := test_must_access cache_empty 0%nat.
Definition boundary_cache01 := test_must_access boundary_cache0 1%nat.
Definition boundary_service := lr_history_request_after 1 1 [embedding_r0] embedding_r1.
Definition boundary_actual : @lr_fetch_concrete_state (@age_cache nat nat) :=
  {| lr_fetch_concrete_cache := test_concrete_access
       (test_concrete_access cache_empty 0%nat) 1%nat;
     lr_fetch_service := boundary_service |}.
Definition boundary_shadow : @lr_fetch_shadow_state (@age_cache nat nat) :=
  {| lr_fetch_shadow_cache := boundary_cache01; lr_fetch_upper_clock := 4 |}.
Definition boundary_tasks : list (control_task (@age_cache nat nat) lr_service_state) :=
  [ControlDone 9 cache_empty 0 (lr_service_initial 1);
   ControlPending ControlMEM 10 boundary_cache0 32 boundary_service;
   ControlPending ControlFI 11 boundary_cache01 8 boundary_service].
Definition boundary_snapshots : @lr_snapshot_state nat (@age_cache nat nat) :=
  {| lr_snapshot_cache := boundary_cache01;
     lr_snapshot_saved := fun i => control_owned_lookup 10 i boundary_tasks |}.
Definition boundary_step := lr_control_boundary cache_hit test_must_access
  (cache_must_join Nat.eq_dec) 2 10 boundary_snapshots boundary_shadow.
Definition boundary_final := match boundary_step with
  | Some (snapshots,_) => snapshots | None => lr_snapshot_empty cache_empty end.
Definition boundary_restarted := match boundary_step with
  | Some (_,shadow) => shadow | None => lr_fetch_initial_shadow cache_empty end.

Example boundary_initial_requests_have_coherent_service :
  lr_lru_run Nat.eq_dec 3 test_instruction 1 1 1 [LRFetch 0%nat;LRFetch 1%nat]
    (lr_lru_cold 1) boundary_actual.
Proof.
  eapply lr_fetch_run_cons with (middle := {| lr_fetch_concrete_cache := test_concrete_access cache_empty 0%nat;
    lr_fetch_service := lr_history_request_after 1 1 [] embedding_r0 |}).
  - apply lr_fetch_miss_step; [reflexivity|]. exact embedding_first_request_from_history.
  - econstructor; [|constructor]. apply lr_fetch_miss_step; [reflexivity|].
    exact embedding_continued_request_from_history.
Qed.

Example boundary_old_done_is_not_an_owner :
  lr_snapshot_saved boundary_snapshots 9%nat = None /\
  lr_snapshot_saved boundary_snapshots 10%nat = Some boundary_cache0 /\
  lr_snapshot_saved boundary_snapshots 11%nat = Some boundary_cache01.
Proof. repeat split; reflexivity. Qed.
Lemma boundary_tasks_agree : lr_control_tasks_agree 10 boundary_tasks boundary_snapshots.
Proof. intros i; reflexivity. Qed.
Example boundary_flush_derives_snapshot_agreement :
  lr_control_tasks_agree 10 (control_flush 10 boundary_tasks)
    (lr_control_discard 10 boundary_snapshots).
Proof. apply lr_control_task_flush_agrees, boundary_tasks_agree. Qed.
Example boundary_flush_retains_younger_access_and_history :
  lr_snapshot_cache (lr_control_discard 10 boundary_snapshots) 1%nat = Some (0%nat,101%nat) /\
  map control_task_history (control_flush 10 boundary_tasks) = map control_task_history boundary_tasks /\
  lr_busy_work (lr_service_block boundary_service) == 2 /\
  lr_service_clock boundary_service == 2.
Proof. repeat split; reflexivity. Qed.
Lemma boundary_initial_cover : lr_lru_covers 1 1 boundary_shadow boundary_actual.
Proof.
  split.
  - apply cache_must_access_contains, cache_must_access_contains, cache_information_refl.
  - split; apply Qle_bool_iff; reflexivity.
Qed.
Lemma boundary_returns : boundary_step = Some (boundary_final,boundary_restarted).
Proof. reflexivity. Qed.
Example boundary_exact_upper_clock_preserved : lr_fetch_upper_clock boundary_restarted = 4.
Proof. reflexivity. Qed.
Example boundary_concrete_lru_admitted :
  exists final after,
    lr_control_boundary cache_hit test_must_access (cache_must_join Nat.eq_dec)
      2 10 boundary_snapshots boundary_shadow = Some (final,after) /\
    lr_snapshot_table_empty final /\ lr_control_cache_agrees final after /\
    lr_fetch_upper_clock after = 4 /\ lr_lru_covers 1 1 after boundary_actual.
Proof.
  eapply lr_lru_control_boundary_admitted.
  - reflexivity.
  - reflexivity.
  - exact boundary_initial_cover.
Qed.
Example boundary_missing_selected_fails :
  lr_control_boundary cache_hit test_must_access (cache_must_join Nat.eq_dec)
    2 9 boundary_snapshots boundary_shadow = None.
Proof. reflexivity. Qed.
Example boundary_selected_cannot_retire_twice :
  lr_control_boundary cache_hit test_must_access (cache_must_join Nat.eq_dec)
    2 10 boundary_final boundary_restarted = None.
Proof. reflexivity. Qed.
Example boundary_restart_reissues_same_address_with_fresh_serial :
  match lr_snapshot_step Nat.eq_dec test_must_access (cache_must_join Nat.eq_dec)
    (LRSnapshotIssue 12%nat 0%nat) boundary_final with
  | Some (event,final) => event = LRFetch 0%nat /\
      lr_snapshot_saved final 10%nat = None /\ lr_snapshot_saved final 11%nat = None /\
      lr_snapshot_saved final 12%nat = Some
        (test_must_access (cache_must_join Nat.eq_dec boundary_cache01 boundary_cache0) 0%nat)
  | None => False
  end.
Proof. repeat split; reflexivity. Qed.

Definition boundary_advance (_ : control_stage) (target : nat) (history : lr_service_state) := (target,history).
Definition boundary_final_tasks := control_round boundary_advance boundary_cache01 10 (control_flush 10 boundary_tasks).
Lemma boundary_driver : control_driver boundary_advance boundary_cache01 10
  (control_flush 10 boundary_tasks) 1 boundary_final_tasks.
Proof. apply control_driver_round; [reflexivity|reflexivity|]. apply control_driver_stop; reflexivity. Qed.
Example boundary_gate_rebases_inert_snapshots :
  map control_task_snapshot boundary_final_tasks = [boundary_cache01;boundary_cache0;boundary_cache01] /\
  map control_task_history boundary_final_tasks = map control_task_history boundary_tasks.
Proof. split; reflexivity. Qed.
Lemma boundary_unique_selected : control_unique_layout 10
  (ControlPending ControlMEM 10 boundary_cache0 32 boundary_service) boundary_tasks.
Proof.
  exists [ControlDone 9 cache_empty 0 (lr_service_initial 1)].
  exists [ControlPending ControlFI 11 boundary_cache01 8 boundary_service].
  repeat split; repeat constructor; discriminate.
Qed.
Example boundary_driver_connected_to_retirement :
  exists final after,
    control_selected_done 10 boundary_final_tasks = true /\
    lr_control_tasks_agree 10 boundary_final_tasks (lr_control_discard 10 boundary_snapshots) /\
    lr_control_boundary cache_hit test_must_access (cache_must_join Nat.eq_dec)
      2 10 boundary_snapshots boundary_shadow = Some (final,after) /\
    lr_snapshot_table_empty final /\ lr_control_cache_agrees final after /\
    lr_fetch_upper_clock after = 4 /\ lr_lru_covers 1 1 after boundary_actual.
Proof.
  eapply lr_control_driver_retirement with (advance_metadata:=boundary_advance)
    (slots:=boundary_tasks) (stage:=ControlMEM) (saved:=boundary_cache0)
    (target:=32%nat) (history:=boundary_service) (rounds:=1%nat).
  - intros a c extra H. apply cache_join_contains_left, H.
  - exact boundary_unique_selected.
  - exact boundary_tasks_agree.
  - exact boundary_driver.
  - reflexivity.
  - exact boundary_initial_cover.
Qed.

Definition boundary_idle_actual : @lr_fetch_concrete_state (@age_cache nat nat) :=
  {| lr_fetch_concrete_cache := lr_fetch_concrete_cache boundary_actual;
     lr_fetch_service := lr_fetch_ordinary_service boundary_service |}.
Example boundary_idle_starts_from_retained_history :
  lr_lru_run Nat.eq_dec 3 test_instruction 1 1 1 [LRFetchIdle]
    boundary_actual boundary_idle_actual /\
  lr_service_clock (lr_fetch_service boundary_idle_actual) == 3 /\
  lr_busy_work (lr_service_block (lr_fetch_service boundary_idle_actual)) == 2.
Proof. split; [econstructor; [constructor|constructor]|]. split; reflexivity. Qed.
Example boundary_idle_continuation_covered :
  lr_lru_covers 1 1
    (lr_lru_shadow_run Nat.eq_dec Nat.eq_dec 3 test_instruction 2 [LRFetchIdle] boundary_restarted)
    boundary_idle_actual.
Proof.
  eapply lr_lru_control_boundary_continuation with (size:=1) (upperSize:=1)
    (selected:=10%nat) (snapshots:=boundary_snapshots) (shadow:=boundary_shadow)
    (final:=boundary_final) (before:=boundary_actual).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_refl.
  - exact boundary_returns.
  - exact boundary_initial_cover.
  - exact (proj1 boundary_idle_starts_from_retained_history).
Qed.

(* A further actual cache miss extends the existing busy period. Resetting
   its work at the control boundary would change this work threshold. *)
Definition boundary_three_packets time :=
  (if Qle_bool 1 time then 1 else 0) +
  (if Qle_bool 2 time then 1 else 0) +
  (if Qle_bool 3 time then 1 else 0).
Lemma boundary_three_packets_service : lr_server_service 1 1 0 3 boundary_three_packets.
Proof.
  intros time Hbase Hlast. unfold boundary_three_packets.
  destruct (Qle_bool 1 time) eqn:Hone.
  - apply Qle_bool_iff in Hone. rewrite Q.max_r by lra.
    destruct (Qle_bool 2 time) eqn:Htwo.
    + destruct (Qle_bool 3 time); lra.
    + assert (Htime : time < 2).
      { destruct (Qlt_le_dec time 2); [assumption|].
        assert (Qle_bool 2 time = true) by (apply Qle_bool_iff; assumption). congruence. }
      destruct (Qle_bool 3 time); lra.
  - assert (Htime : time < 1).
    { destruct (Qlt_le_dec time 1); [assumption|].
      assert (Qle_bool 1 time = true) by (apply Qle_bool_iff; assumption). congruence. }
    rewrite Q.max_l by lra. destruct (Qle_bool 2 time), (Qle_bool 3 time); lra.
Qed.
Lemma boundary_three_packets_complete : lr_completion_semantics 3 boundary_three_packets 3.
Proof.
  intros time Hwork. unfold boundary_three_packets in Hwork.
  destruct (Qle_bool 3 time) eqn:Hthree; [apply Qle_bool_iff,Hthree|].
  destruct (Qle_bool 1 time), (Qle_bool 2 time); lra.
Qed.
Definition boundary_next_request : @lr_fetch_concrete_state (@age_cache nat nat) :=
  {| lr_fetch_concrete_cache := test_concrete_access (lr_fetch_concrete_cache boundary_actual) 2%nat;
     lr_fetch_service := {| lr_service_clock := 3;
       lr_service_block := lr_busy_extend 1 (lr_service_block boundary_service) 2 1 |} |}.
Lemma boundary_request_run : lr_lru_run Nat.eq_dec 3 test_instruction 1 1 1 [LRFetch 2%nat]
  boundary_actual boundary_next_request.
Proof.
  econstructor; [|constructor]. apply lr_fetch_miss_step; [reflexivity|].
  apply lr_service_request_step with (finish:=3) (lastFinish:=3) (served:=boundary_three_packets).
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_refl.
  - exact boundary_three_packets_service.
  - exact boundary_three_packets_complete.
Qed.
Example boundary_request_retains_accumulated_work :
  lr_busy_base (lr_service_block (lr_fetch_service boundary_next_request)) == 0 /\
  lr_busy_work (lr_service_block (lr_fetch_service boundary_next_request)) == 3 /\
  lr_service_envelope 1 1 (lr_fetch_service boundary_next_request) == 4 /\
  lr_service_clock (lr_fetch_service boundary_next_request) == 3.
Proof. repeat split; reflexivity. Qed.
Example boundary_request_continuation_covered :
  lr_lru_covers 1 1
    (lr_lru_shadow_run Nat.eq_dec Nat.eq_dec 3 test_instruction 2 [LRFetch 2%nat] boundary_restarted)
    boundary_next_request.
Proof.
  eapply lr_lru_control_boundary_continuation with (size:=1) (upperSize:=1)
    (selected:=10%nat) (snapshots:=boundary_snapshots) (shadow:=boundary_shadow)
    (final:=boundary_final) (before:=boundary_actual).
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_refl.
  - exact boundary_returns.
  - exact boundary_initial_cover.
  - exact boundary_request_run.
Qed.

Print Assumptions boundary_driver_connected_to_retirement.
Print Assumptions boundary_request_continuation_covered.
