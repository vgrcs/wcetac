(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith List Bool Lqa.
From WcetProof Require Import LRSemantics LRFetchSemantics LRFetchAlignment.
Import ListNotations.
Local Open Scope Q_scope.

Definition alignment_hit (cache : bool) (_ : unit) := cache.
Definition alignment_access (_ : bool) (_ : unit) := true.
Definition alignment_contains (must concrete : bool) := must = true -> concrete = true.
Definition alignment_actual : list (@lr_fetch_event unit bool) := [LRFetch tt;LRFetchIdle].
Definition alignment_calculated : list (@lr_fetch_event unit bool) :=
  [LRFetchIdle;LRFetch tt;LRFetchIdle;LRFetchIdle].
Definition alignment_shadow := lr_fetch_initial_shadow false.
Definition alignment_after : @lr_fetch_concrete_state bool :=
  {| lr_fetch_concrete_cache := true;
     lr_fetch_service := {| lr_service_clock := 2;
       lr_service_block := lr_service_block (lr_service_initial 1) |} |}.

Example alignment_distinct_rounds_common_word :
  alignment_actual <> alignment_calculated /\
  lr_fetch_resource_word alignment_actual = lr_fetch_resource_word alignment_calculated /\
  lr_fetch_round_count alignment_actual = 2%nat /\
  lr_fetch_round_count alignment_calculated = 4%nat.
Proof. repeat split; try discriminate; reflexivity. Qed.

Example alignment_actual_run :
  lr_fetch_run alignment_hit alignment_access 1 1 1 alignment_actual
    (lr_fetch_initial 1 true) alignment_after.
Proof.
  econstructor; [apply lr_fetch_hit_step; reflexivity|].
  econstructor; [apply lr_fetch_idle_step|]. constructor.
Qed.

Example alignment_actual_and_calculated_request_counts_differ :
  lr_fetch_actual_misses alignment_hit alignment_access true alignment_actual = 0%nat /\
  lr_fetch_shadow_misses alignment_hit alignment_access andb false alignment_calculated = 1%nat.
Proof. split; reflexivity. Qed.

Example alignment_retimed_upper_clock :
  lr_fetch_upper_clock
    (lr_fetch_shadow_run alignment_hit alignment_access andb 3 alignment_calculated alignment_shadow) == 6 /\
  lr_service_clock (lr_fetch_service alignment_after) == 2.
Proof. split; reflexivity. Qed.

Example alignment_retimed_service_sound :
  lr_fetch_covers alignment_contains 1 1
    (lr_fetch_shadow_run alignment_hit alignment_access andb 3
      alignment_calculated alignment_shadow) alignment_after.
Proof.
  eapply lr_fetch_retimed_run_sound with
    (concrete_hit:=alignment_hit) (concrete_access:=alignment_access)
    (requestSize:=1) (upperSize:=1) (actual:=alignment_actual)
    (before:=lr_fetch_initial 1 true).
  - intros must concrete address Hcontains Hhit. apply Hcontains, Hhit.
  - intros must concrete address Hcontains. intros _. reflexivity.
  - intros must concrete extra Hcontains Hjoin.
    apply andb_true_iff in Hjoin as [Hmust _]. apply Hcontains, Hmust.
  - apply Qle_bool_iff; reflexivity.
  - vm_compute; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_bool_iff; reflexivity.
  - apply Qle_refl.
  - exact alignment_actual_run.
  - apply lr_fetch_initial_covers. intros _. reflexivity.
  - reflexivity.
  - repeat constructor.
Qed.

Example alignment_retirement_order_matters :
  lr_fetch_shadow_misses alignment_hit alignment_access andb false
    [LRFetch tt;LRFetchRetire false;LRFetch tt] = 2%nat /\
  lr_fetch_shadow_misses alignment_hit alignment_access andb false
    [LRFetchRetire false;LRFetch tt;LRFetch tt] = 1%nat.
Proof. split; reflexivity. Qed.

Example alignment_control_keeps_issued_access :
  lr_fetch_resource_word [LRFetchIdle;LRFetch tt;LRFetchControl false;LRFetchIdle] =
    [LRFetch tt;LRFetchControl false].
Proof. reflexivity. Qed.

Example alignment_repeated_address_occurrences_keep_distinct_hits :
  lr_fetch_actual_hits alignment_hit alignment_access true
    [LRFetch tt;LRFetch tt;LRFetchRetire false;LRFetch tt] = [true;true;true] /\
  lr_fetch_must_hits alignment_hit alignment_access andb false
    [LRFetch tt;LRFetchIdle;LRFetch tt;LRFetchRetire false;LRFetch tt] = [false;true;false].
Proof. split; reflexivity. Qed.

Example alignment_pointwise_delays_follow_cache_containment :
  Forall2 (fun actualHit mustHit =>
    (lr_fetch_miss_bit actualHit <= lr_fetch_miss_bit mustHit)%nat)
    (lr_fetch_actual_hits alignment_hit alignment_access true alignment_actual)
    (lr_fetch_must_hits alignment_hit alignment_access andb false alignment_calculated).
Proof.
  eapply lr_fetch_each_retimed_delay_covered with (cache_contains:=alignment_contains).
  - intros must concrete address Hcontains Hhit. apply Hcontains, Hhit.
  - intros must concrete address Hcontains. intros _. reflexivity.
  - intros must concrete extra Hcontains Hjoin.
    apply andb_true_iff in Hjoin as [Hmust _]. apply Hcontains, Hmust.
  - intros _. reflexivity.
  - reflexivity.
Qed.

Print Assumptions alignment_retimed_service_sound.
Print Assumptions alignment_pointwise_delays_follow_cache_containment.
