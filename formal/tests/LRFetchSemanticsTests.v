(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Tiny one-line cache isolates the operational product and classification
   tests.  CacheLRU supplies the separately proved age-cache instantiation. *)
From Stdlib Require Import QArith Qminmax List Bool Lqa.
From WcetProof Require Import LRArithmetic LRService LRClock LRSemantics LRFetchSemantics.
Import ListNotations.
Local Open Scope Q_scope.
Definition fetch_bool_contains (must concrete : bool) := must = true -> concrete = true.
Definition fetch_bool_hit (cache : bool) (_ : unit) := cache.
Definition fetch_bool_access (_ : bool) (_ : unit) := true.
Lemma fetch_bool_hit_sound must concrete address :
  fetch_bool_contains must concrete -> fetch_bool_hit must address = true ->
  fetch_bool_hit concrete address = true.
Proof. auto. Qed.
Lemma fetch_bool_access_sound must concrete address :
  fetch_bool_contains must concrete ->
  fetch_bool_contains (fetch_bool_access must address) (fetch_bool_access concrete address).
Proof. intros _ _. reflexivity. Qed.
Lemma fetch_bool_join_sound must concrete extra :
  fetch_bool_contains must concrete -> fetch_bool_contains (andb must extra) concrete.
Proof. intros H Hjoin. apply andb_true_iff in Hjoin as [Hmust _]. apply H, Hmust. Qed.

Definition fetch_warm_state clock : @lr_fetch_concrete_state bool :=
  {| lr_fetch_concrete_cache := true;
     lr_fetch_service := {| lr_service_clock := clock;
       lr_service_block := lr_service_block (lr_service_initial 1) |} |}.
Definition fetch_unknown_shadow := lr_fetch_initial_shadow false.
Definition fetch_test_events : list (@lr_fetch_event unit bool) :=
  [LRFetch tt;LRFetch tt;LRFetchRetire false;LRFetchControl false;
   LRFetch tt;LRFetchIdle;LRFetchIdle].

Example fetch_concrete_hits_through_trailing_idle :
  lr_fetch_run fetch_bool_hit fetch_bool_access 1 1 1
    fetch_test_events (fetch_warm_state 0) (fetch_warm_state 5).
Proof.
  unfold fetch_test_events, fetch_warm_state.
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_retire_step|].
  econstructor; [apply lr_fetch_control_step|].
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_idle_step|].
  econstructor; [apply lr_fetch_idle_step|]. constructor.
Qed.

Example fetch_concrete_hit_unknown_must_charges :
  lr_fetch_upper_clock
    (lr_fetch_shadow_step fetch_bool_hit fetch_bool_access andb 3
      (LRFetch tt) fetch_unknown_shadow) == 3 /\
  lr_service_clock (lr_fetch_service (fetch_warm_state 1)) == 1.
Proof. split; reflexivity. Qed.
Example fetch_shadow_rounds_count_boundaries_once :
  lr_fetch_round_count fetch_test_events = 5%nat /\
  lr_fetch_shadow_misses fetch_bool_hit fetch_bool_access andb false fetch_test_events = 2%nat /\
  lr_fetch_upper_clock
    (lr_fetch_shadow_run fetch_bool_hit fetch_bool_access andb 3
      fetch_test_events fetch_unknown_shadow) == 9.
Proof. repeat split; reflexivity. Qed.
Example fetch_shadow_preserves_joint_bound :
  lr_fetch_covers fetch_bool_contains 1 1
    (lr_fetch_shadow_run fetch_bool_hit fetch_bool_access andb 3
      fetch_test_events fetch_unknown_shadow) (fetch_warm_state 5).
Proof.
  eapply lr_fetch_run_sound with
    (concrete_hit:=fetch_bool_hit) (concrete_access:=fetch_bool_access)
    (requestSize:=1) (upperSize:=1) (before:=fetch_warm_state 0).
  - exact fetch_bool_hit_sound.
  - exact fetch_bool_access_sound.
  - exact fetch_bool_join_sound.
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_refl.
  - exact fetch_concrete_hits_through_trailing_idle.
  - apply lr_fetch_initial_covers. discriminate.
Qed.
Example fetch_projection_has_no_requests_for_warm_hits :
  lr_fetch_service_events fetch_bool_hit fetch_bool_access 1 true fetch_test_events =
    repeat LRServiceIdle 5 /\
  lr_fetch_request_count
    (lr_fetch_service_events fetch_bool_hit fetch_bool_access 1 true fetch_test_events) = 0%nat /\
  lr_fetch_actual_misses fetch_bool_hit fetch_bool_access true fetch_test_events = 0%nat.
Proof. repeat split; reflexivity. Qed.
Example fetch_projection_is_actual_service_run :
  lr_service_run 1 1 (repeat LRServiceIdle 5)
    (lr_fetch_service (fetch_warm_state 0)) (lr_fetch_service (fetch_warm_state 5)).
Proof.
  exact (lr_fetch_run_service_projection fetch_bool_hit fetch_bool_access
    1 1 1 fetch_test_events (fetch_warm_state 0) (fetch_warm_state 5)
    fetch_concrete_hits_through_trailing_idle).
Qed.

Definition fetch_packet_service time := if Qle_bool 1 time then 1 else 0.
Lemma fetch_packet_contract : lr_server_service 1 1 0 1 fetch_packet_service.
Proof.
  intros time Hbase Hlast. unfold fetch_packet_service. rewrite Q.max_l by lra.
  destruct (Qle_bool 1 time); apply Qle_bool_iff; reflexivity.
Qed.
Lemma fetch_packet_completion : lr_completion_semantics 1 fetch_packet_service 1.
Proof.
  intros time Hwork. unfold fetch_packet_service in Hwork.
  destruct (Qle_bool 1 time) eqn:Htime; [apply Qle_bool_iff, Htime|lra].
Qed.
Definition fetch_cold_state := lr_fetch_initial 1 false.
Definition fetch_after_miss : @lr_fetch_concrete_state bool :=
  {| lr_fetch_concrete_cache := true;
     lr_fetch_service := {| lr_service_clock := 1;
       lr_service_block := lr_busy_extend 1 (lr_service_block (lr_service_initial 1)) 0 1 |} |}.
Example fetch_actual_miss_requires_service :
  @lr_fetch_step unit bool bool fetch_bool_hit fetch_bool_access 1 1 1
    (LRFetch tt) fetch_cold_state fetch_after_miss.
Proof.
  apply lr_fetch_miss_step; [reflexivity|].
  apply lr_service_request_step with (finish:=1) (lastFinish:=1) (served:=fetch_packet_service).
  - apply Qle_bool_iff; reflexivity.
  - apply lr_service_initial_work_nonnegative.
  - apply Qle_refl.
  - exact fetch_packet_contract.
  - exact fetch_packet_completion.
Qed.
Example fetch_control_preserves_nonempty_service_history :
  @lr_fetch_step unit bool bool fetch_bool_hit fetch_bool_access 1 1 1
    (LRFetchControl false) fetch_after_miss fetch_after_miss /\
  lr_service_envelope 1 1 (lr_fetch_service fetch_after_miss) == 2.
Proof. split; [constructor|reflexivity]. Qed.
Example fetch_cold_projection_requests_once :
  lr_fetch_service_events fetch_bool_hit fetch_bool_access 1 false fetch_test_events =
    [LRServiceRequest 1;LRServiceIdle;LRServiceIdle;LRServiceIdle;LRServiceIdle].
Proof. reflexivity. Qed.

Print Assumptions fetch_shadow_preserves_joint_bound.
Print Assumptions fetch_projection_is_actual_service_run.
Print Assumptions fetch_actual_miss_requires_service.
