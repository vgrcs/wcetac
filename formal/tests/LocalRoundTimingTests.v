(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith Qminmax Lqa List.
From WcetProof Require Import LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.

Example local_fractional_delay_is_exact :
  local_round_charge (3#2) LocalCacheMiss == (3#2).
Proof. vm_compute. reflexivity. Qed.

Example local_short_service_overlaps_unit_round :
  Qmax (0 + 1) (1#2) == 1 /\
  local_round_charge (1#2) LocalCacheMiss == 1.
Proof. split; vm_compute; reflexivity. Qed.

Example local_long_service_overlaps_unit_round :
  Qmax (0 + 1) (3#2) == (3#2) /\
  ~ (Qmax (0 + 1) (3#2) == 1 + (3#2)).
Proof. split; vm_compute; congruence. Qed.

Example local_hit_and_miss_keep_distinct_observations :
  LocalCacheHit <> LocalCacheMiss /\
  local_round_charge 3 LocalCacheHit <
    local_round_charge 3 LocalCacheMiss.
Proof. split; [discriminate|vm_compute; reflexivity]. Qed.

Example local_fractional_completed_round :
  local_round_step (3#2) 0 LocalCacheMiss (Qmax (0 + 1) (3#2)).
Proof. apply local_round_miss; vm_compute; discriminate. Qed.

Example local_covered_clock_can_already_be_later :
  Qmax (0 + 1) (3#2) <=
    local_round_advance (3#2) (7#3) LocalCacheMiss.
Proof.
  eapply local_round_clock_contains; [exact local_fractional_completed_round|].
  vm_compute. discriminate.
Qed.

Definition local_example_first := Qmax (0 + 1) (3#2).
Definition local_example_second := local_example_first + 1.
Definition local_example_last := Qmax (local_example_second + 1) 4.
Definition local_example_labels := [LocalCacheMiss; LocalCacheHit; LocalCacheMiss].

Example local_three_round_trace :
  local_round_trace (3#2) 0 local_example_labels local_example_last.
Proof.
  unfold local_example_labels.
  eapply local_round_trace_cons with (middle := local_example_first).
  - exact local_fractional_completed_round.
  - eapply local_round_trace_cons with (middle := local_example_second).
    + apply local_round_hit.
    + eapply local_round_trace_cons with (middle := local_example_last).
      * apply local_round_miss; vm_compute; discriminate.
      * apply local_round_trace_nil.
Qed.

Example local_three_round_clock_and_charge :
  local_example_last == 4 /\
  local_round_charge_sum (3#2) local_example_labels == 4.
Proof. split; vm_compute; reflexivity. Qed.

Example local_three_round_bound_from_trace : local_example_last - 0 <= 4.
Proof.
  eapply local_round_execution_bound; [exact local_three_round_trace|].
  vm_compute. discriminate.
Qed.

Example local_no_request_needs_no_service_budget :
  local_round_step 0 17 LocalNoAccess 18.
Proof. change (local_round_step 0 17 LocalNoAccess (17 + 1)). constructor. Qed.

(* No departure exists: the conditional bound is vacuously true, but the
   progress-bearing service contract must fail. *)
Example local_departure_bound_alone_does_not_prove_completion :
  local_existing_departures_bounded
    (fun (_ : unit) (_ : Q) => True)
    (fun (_ : unit) (_ _ : Q) => False) 1 /\
  ~ local_pending_service
    (fun (_ : unit) (_ : Q) => True)
    (fun (_ : unit) (_ _ : Q) => False) 1.
Proof.
  split.
  - intros request arrival finish Hpending Hdeparture. contradiction.
  - intros [_ [_ Hprogress]].
    destruct (Hprogress tt 0 I) as [finish Hfalse]. contradiction.
Qed.

Example local_half_unit_service_is_pending_complete :
  local_pending_service
    (fun (_ : unit) (_ : Q) => True)
    (fun (_ : unit) (arrival finish : Q) => finish == arrival + (1#2)) (1#2).
Proof.
  split; [lra|]. split.
  - intros request arrival finish Hpending Hdeparture. split; lra.
  - intros request arrival Hpending. exists (arrival + (1#2)). reflexivity.
Qed.

Example local_pending_request_produces_completed_round :
  exists finish, finish == 7 + (1#2) /\
    local_round_step (1#2) 7 LocalCacheMiss (Qmax (7 + 1) finish).
Proof.
  eapply (local_pending_service_completed_round
    (pending := fun (_ : unit) (_ : Q) => True)
    (departure := fun (_ : unit) (arrival finish : Q) =>
      finish == arrival + (1#2))
    tt 7); [exact local_half_unit_service_is_pending_complete|exact I].
Qed.

Print Assumptions local_three_round_bound_from_trace.
Print Assumptions local_departure_bound_alone_does_not_prove_completion.
Print Assumptions local_pending_request_produces_completed_round.
