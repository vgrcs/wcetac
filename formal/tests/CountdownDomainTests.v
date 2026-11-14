(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Preparatory domain witnesses for the requested countdown, NOT a loop WCET
   certificate. These use the actual word, backward-guard and cache operations.
   Their integration with CMP/BNE pipeline rounds remains a separate obligation. *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineGuards
  CacheLRU CollectingCache.
Import ListNotations.
Local Open Scope Z_scope.

Definition countdown_head counter accumulator : register_file signed_interval :=
  register_write (register_write (fun _ => SignedInterval 0 0) R0 counter) R1 accumulator.
Definition countdown_body abstract :=
  match machine_execute_abstract None abstract abstract
    (MachineBinary MachineAdd R1 R1 (MachineConstant 1)) with
  | None => None
  | Some added => machine_execute_abstract None added added
      (MachineBinary MachineSub R0 R0 (MachineConstant 1)) end.
Definition countdown_compare abstract :=
  guard_compare_control (guard_seed abstract R0 (MachineConstant 0)) R0 (MachineConstant 0)
    (register_read abstract R0) (SignedInterval 0 0).
Definition countdown_route predicate abstract := guard_select predicate (countdown_compare abstract).
Definition countdown_observe head := match countdown_body head with
  | None => None
  | Some after => Some (register_read after R0,register_read after R1,
      option_map (fun p => p (register_key R0)) (countdown_route PredicateEQ after),
      option_map (fun p => p (register_key R0)) (countdown_route PredicateNE after)) end.

Example countdown_first_context :
  countdown_observe (countdown_head (SignedInterval 1 3) (SignedInterval 4 7)) =
  Some (SignedInterval 0 2,SignedInterval 5 8,
    Some (GuardInterval (SignedInterval 0 0)),Some (GuardInterval (SignedInterval 1 2))).
Proof. vm_compute; reflexivity. Qed.
Example countdown_second_context :
  countdown_observe (countdown_head (SignedInterval 1 2) (SignedInterval 5 8)) =
  Some (SignedInterval 0 1,SignedInterval 6 9,
    Some (GuardInterval (SignedInterval 0 0)),Some (GuardInterval (SignedInterval 1 1))).
Proof. vm_compute; reflexivity. Qed.
Example countdown_third_context :
  countdown_observe (countdown_head (SignedInterval 1 1) (SignedInterval 6 9)) =
  Some (SignedInterval 0 0,SignedInterval 7 10,
    Some (GuardInterval (SignedInterval 0 0)),None).
Proof. vm_compute; reflexivity. Qed.
Example countdown_exit_interval_join :
  interval_join (SignedInterval 5 8) (interval_join (SignedInterval 6 9) (SignedInterval 7 10)) =
    SignedInterval 5 10.
Proof. reflexivity. Qed.

(* Relational information comes from concrete committed progress, never from
   inferring a relation between the two nonrelational interval components. *)
Lemma countdown_cutpoint_arithmetic n x k :
  1 <= n <= 3 -> 4 <= x <= 7 -> 0 <= k < n ->
  word_wrap (n-k-1) = n-k-1 /\ word_wrap (x+k+1) = x+k+1 /\
  ((n-k-1 = 0 -> x+k+1 = x+n /\ 5 <= x+k+1 <= 10) /\
   (n-k-1 <> 0 -> 0 <= k+1 < n /\ k+1 <= 2)).
Proof.
  intros Hn Hx Hk; split.
  - apply word_wrap_signed_identity; unfold word_minimum,word_maximum; lia.
  - split.
    + apply word_wrap_signed_identity; unfold word_minimum,word_maximum; lia.
    + split; intros; lia.
Qed.

Definition countdown_cache := @age_cache Z Z.
Definition countdown_exact_access := cache_concrete_access Z.eq_dec 4 (fun address : Z => address).
Definition countdown_must_access := cache_must_access Z.eq_dec 4 (fun address : Z => address).
Definition countdown_exact_cache := fold_left countdown_exact_access [0;4;8;12] (fun _ => None).
Definition countdown_must_cache := fold_left countdown_must_access [0;4;8;12] (fun _ => None).

Example countdown_cache_after_four_static_fetches :
  map countdown_must_cache [0;4;8;12] =
    [Some (3%nat,0);Some (2%nat,4);Some (1%nat,8);Some (0%nat,12)] /\
  map countdown_exact_cache [0;4;8;12] =
    [Some (3%nat,0);Some (2%nat,4);Some (1%nat,8);Some (0%nat,12)].
Proof. vm_compute; split; reflexivity. Qed.

Example countdown_repeated_static_address_hit :
  cache_hit countdown_exact_cache 0 = true /\
  collecting_cache_outcomes countdown_must_cache 0 = [true].
Proof. vm_compute; split; reflexivity. Qed.

(* This holds for any represented cache, not only the reachable cold fixture.
   It is conditional on this prefetch annotation; a pipeline adapter must
   establish that intervening fetches/joins have not changed the annotation. *)
Theorem countdown_prefetch_annotation_contains concrete :
  cache_contains countdown_must_cache concrete ->
  cache_hit concrete 0 = true /\
  cache_contains (countdown_must_access countdown_must_cache 0)
    (countdown_exact_access concrete 0).
Proof.
  intro H; split.
  - eapply cache_must_hit_sound; [exact H|reflexivity].
  - apply cache_must_access_contains; exact H.
Qed.

Example countdown_join_losing_residency_preserves_both_cases :
  collecting_cache_outcomes
    (cache_must_join Z.eq_dec countdown_must_cache (fun _ => None)) 0 = [true;false].
Proof. reflexivity. Qed.

Print Assumptions countdown_cutpoint_arithmetic.
Print Assumptions countdown_prefetch_annotation_contains.
