(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Origins belong to the service/history relation. Empty and nonempty
   histories retain their actual partition, including arrivals before zero. *)
From Stdlib Require Import List QArith Qminmax Lqa.
From WcetProof Require Import LRService LRSemantics LRPendingEvents LRPendingOwnership
  LRPendingStreams LRStreamRecurrence LRRoundHistory LRNormalization
  LRHistoryNormalization LRRoundNormalization.
Import ListNotations.
Local Open Scope Q_scope.

Definition rn_waiting_empty : lr_service_state :=
  {| lr_service_clock := 0; lr_service_block := {| lr_busy_base := -11; lr_busy_work := 0 |} |}.

Example rn_empty_origin_is_explicit :
  lr_round_history_matches_at 1 1 (-10) [] rn_waiting_empty.
Proof. split; [cbn; lra|split; reflexivity]. Qed.

Example rn_nonnegative_clock_does_not_fix_wrong_empty_sentinel :
  ~ lr_round_history_matches 1 1 [] rn_waiting_empty.
Proof. intros [_ [Hbase _]]. change (-11 == -1) in Hbase; lra. Qed.

Example rn_shifted_initial_history_keeps_sentinel :
  lr_round_history_matches_at 1 1 (-10) [] (lr_service_at_origin 1 (-10)).
Proof. apply lr_round_history_initial_at. Qed.

Example rn_legacy_zero_origin_is_preserved history service :
  lr_round_history_matches 1 (1#2) history service <->
  lr_round_history_matches_at 1 (1#2) 0 history service.
Proof. symmetry; apply lr_round_history_matches_at_zero. Qed.

Definition rn_original_history := [LRPendingRequest 4 4 3 4].
Definition rn_original_service : lr_service_state :=
  {| lr_service_clock := 10; lr_service_block := {| lr_busy_base := 3; lr_busy_work := 4 |} |}.

Example rn_nonempty_history_translates_before_zero :
  lr_round_history_matches_at 1 1 (-10)
    (map (lr_request_shift (-10)) rn_original_history)
    (lr_state_shift (-10) rn_original_service) /\
  lr_pending_arrival (lr_request_shift (-10) (hd (LRPendingRequest 0 0 0 1) rn_original_history)) == -7 /\
  lr_busy_work (lr_service_block (lr_state_shift (-10) rn_original_service)) == 4.
Proof.
  split.
  - change (lr_round_history_matches_at 1 1 (0 + -10)
      (map (lr_request_shift (-10)) rn_original_history) (lr_state_shift (-10) rn_original_service)).
    apply lr_round_history_matches_at_shift. split; [cbn; lra|split; reflexivity].
  - split; reflexivity.
Qed.

Definition rn_tied_history :=
  [LRPendingRequest 4 0 3 4; LRPendingRequest 5 0 7 1; LRPendingRequest 6 0 9 1].

Example rn_endpoint_tie_and_new_period_owners_survive :
  map lr_pending_period_owner (lr_pending_partition 1 rn_tied_history) = [4%nat;6%nat] /\
  map lr_pending_period_owner (lr_pending_partition 1 (map (lr_request_shift (-10)) rn_tied_history)) =
    [4%nat;6%nat].
Proof. split; reflexivity. Qed.

Example rn_partition_retains_every_shifted_request :
  map lr_pending_period_requests
    (lr_pending_partition 1 (map (lr_request_shift (-10)) rn_tied_history)) =
  [[LRPendingRequest 4 0 (-7) 4;LRPendingRequest 5 0 (-3) 1];[LRPendingRequest 6 0 (-1) 1]].
Proof. reflexivity. Qed.

Definition rn_before_negative_request : lr_service_state :=
  {| lr_service_clock := -7; lr_service_block := {| lr_busy_base := -11; lr_busy_work := 0 |} |}.
Definition rn_negative_request := LRPendingRequest 8 0 (-7) 1.
Definition rn_negative_departure := LRDepartureEvent 8 (-5).

Example rn_origin_aware_update_accepts_negative_local_arrival :
  lr_round_history_matches_at 1 1 (-10) [rn_negative_request]
    (lr_round_after 1 rn_before_negative_request rn_negative_request rn_negative_departure).
Proof.
  change (lr_round_history_matches_at 1 1 (-10) ([] ++ [rn_negative_request])
    (lr_round_after 1 rn_before_negative_request rn_negative_request rn_negative_departure)).
  apply lr_round_history_after_at; [lra|split; [cbn; lra|split; reflexivity]|reflexivity].
Qed.

Example rn_clock_translation_does_not_claim_fraction_encoding_equality :
  lr_service_clock (lr_state_shift (1#2)
    {| lr_service_clock := (1#2); lr_service_block := {| lr_busy_base := 0; lr_busy_work := 0 |} |}) == 1 /\
  lr_service_clock (lr_state_shift (1#2)
    {| lr_service_clock := (1#2); lr_service_block := {| lr_busy_base := 0; lr_busy_work := 0 |} |}) <> 1.
Proof. split; [reflexivity|discriminate]. Qed.
