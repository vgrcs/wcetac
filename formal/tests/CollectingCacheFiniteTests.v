(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import CacheLRU CollectingCache CollectingCacheFinite.
Import ListNotations.

Definition collecting_finite_test_precise : collecting_finite_cache :=
  [(10%Z, 0); (20%Z, 1)].
Definition collecting_finite_test_nonleast : collecting_finite_cache :=
  [(10%Z, 3); (20%Z, 3)].

Example collecting_finite_warm_cache_admitted :
  collecting_finite_cache_admitb 4 collecting_finite_test_precise = true.
Proof. vm_compute; reflexivity. Qed.
Example collecting_finite_repeated_and_noncontiguous_age_bounds_admitted :
  collecting_finite_cache_admitb 4 collecting_finite_test_nonleast = true.
Proof. vm_compute; reflexivity. Qed.
Example collecting_finite_duplicate_address_rejected :
  collecting_finite_cache_admitb 4 [(10%Z, 0); (10%Z, 1)] = false.
Proof. vm_compute; reflexivity. Qed.
Example collecting_finite_out_of_capacity_age_rejected :
  collecting_finite_cache_admitb 4 [(10%Z, 4)] = false.
Proof. vm_compute; reflexivity. Qed.
Example collecting_finite_nonleast_inclusion_accepted :
  collecting_finite_cache_leb collecting_finite_test_precise
    collecting_finite_test_nonleast = true.
Proof. vm_compute; reflexivity. Qed.
Example collecting_finite_nonleast_inclusion_is_sound :
  cache_contains (collecting_finite_cache_gamma collecting_finite_test_nonleast)
    (collecting_finite_cache_gamma collecting_finite_test_precise).
Proof.
  apply (collecting_finite_cache_leb_contains collecting_finite_test_precise).
  - exact collecting_finite_nonleast_inclusion_accepted.
  - apply cache_information_refl.
Qed.
Example collecting_finite_unsupported_younger_age_rejected :
  collecting_finite_cache_leb collecting_finite_test_nonleast
    collecting_finite_test_precise = false.
Proof. vm_compute; reflexivity. Qed.
Example collecting_finite_forgetting_promises_accepted :
  collecting_finite_cache_leb collecting_finite_test_precise [] = true.
Proof. reflexivity. Qed.
Example collecting_finite_inventing_promises_rejected :
  collecting_finite_cache_leb [] collecting_finite_test_precise = false.
Proof. reflexivity. Qed.
Example collecting_finite_unknown_outcomes_remain_separate :
  collecting_cache_outcomes
    (collecting_finite_cache_gamma [(20%Z, 1)]) 10%Z = [true; false].
Proof. reflexivity. Qed.
Example collecting_finite_access_filters_and_ages :
  collecting_finite_cache_access 4 [(10%Z, 0); (20%Z, 1); (30%Z, 3)] 10%Z =
    [(10%Z, 0); (20%Z, 2)].
Proof. reflexivity. Qed.
Example collecting_finite_nonleast_access_can_forget_resident :
  collecting_finite_cache_access 4 collecting_finite_test_nonleast 10%Z =
    [(10%Z, 0)].
Proof. reflexivity. Qed.
Example collecting_finite_nonleast_access_still_covers_warm_cache :
  cache_contains
    (collecting_finite_cache_gamma
      (collecting_finite_cache_access 4 collecting_finite_test_nonleast 10%Z))
    (cache_concrete_access Z.eq_dec 4 (fun address : Z => address)
      (collecting_finite_cache_gamma collecting_finite_test_precise) 10%Z).
Proof.
  apply collecting_finite_cache_access_contains.
  - exact (proj1 (proj1 (collecting_finite_cache_admitb_spec 4
      collecting_finite_test_nonleast)
      collecting_finite_repeated_and_noncontiguous_age_bounds_admitted)).
  - exact collecting_finite_nonleast_inclusion_is_sound.
Qed.
Example collecting_finite_zero_capacity_admits_only_no_promises :
  collecting_finite_cache_admitb 0 [] = true /\
  collecting_finite_cache_admitb 0 [(10%Z, 0)] = false /\
  collecting_finite_cache_access 0 collecting_finite_test_precise 10%Z = [].
Proof. repeat split; reflexivity. Qed.

Print Assumptions collecting_finite_nonleast_inclusion_is_sound.
Print Assumptions collecting_finite_nonleast_access_still_covers_warm_cache.
