(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Regression witnesses for the identity between filtered owner-prefix work
   and the partition block used by the LR recurrence.  The numerical edge
   cases below exercise only this structural identity: they do not assert
   admission to the positive-rate, positive-size LR service model. *)
From Stdlib Require Import QArith Lqa Lists.List Bool Arith.
From WcetProof Require Import LRService LRPendingEvents LRPendingOwnership
  LRPendingStreams LRPendingWork.
Import ListNotations.
Local Open Scope Q_scope.

(* Supplied owner fields intentionally coincide.  Computed ownership must
   use the distinct request identities and the arrival-only partition. *)
Definition pw_first := LRPendingRequest 7 42 0 1.
Definition pw_continue := LRPendingRequest 8 42 (1#2) 2.
Definition pw_tie := LRPendingRequest 9 42 3 (1#2).
Definition pw_restart := LRPendingRequest 10 42 4 1.
Definition pw_after_restart := LRPendingRequest 11 42 (9#2) (1#2).
Definition pw_old_period := [pw_first; pw_continue; pw_tie].
Definition pw_all := pw_old_period ++ [pw_restart; pw_after_restart].

Example pw_distinct_ids_despite_repeated_input_owner : lr_event_stable_ids pw_all.
Proof. repeat constructor; simpl; intuition discriminate. Qed.

Example pw_first_block_identity rho :
  lr_stream_selected_block rho [] pw_first =
    lr_pending_step_block rho (lr_stream_selected_state rho []) pw_first.
Proof.
  apply lr_stream_selected_block_is_step.
  repeat constructor; simpl; intuition discriminate.
Qed.

Example pw_continuing_block_identity :
  lr_stream_selected_block 1 [pw_first] pw_continue =
    lr_pending_step_block 1 (lr_stream_selected_state 1 [pw_first]) pw_continue.
Proof.
  apply lr_stream_selected_block_is_step.
  repeat constructor; simpl; intuition discriminate.
Qed.

Example pw_continuing_block_keeps_base_and_sums_work :
  lr_busy_base (lr_stream_selected_block 1 [pw_first] pw_continue) == 0 /\
  lr_busy_work (lr_stream_selected_block 1 [pw_first] pw_continue) == 3.
Proof. split; reflexivity. Qed.

Example pw_endpoint_tie_block_identity :
  lr_stream_selected_block 1 [pw_first; pw_continue] pw_tie =
    lr_pending_step_block 1 (lr_stream_selected_state 1 [pw_first; pw_continue]) pw_tie.
Proof.
  apply lr_stream_selected_block_is_step.
  repeat constructor; simpl; intuition discriminate.
Qed.

Example pw_endpoint_tie_retains_owner_and_adds_work :
  lr_stream_selected_owner 1 [pw_first; pw_continue] pw_tie = 7%nat /\
  lr_busy_base (lr_stream_selected_block 1 [pw_first; pw_continue] pw_tie) == 0 /\
  lr_busy_work (lr_stream_selected_block 1 [pw_first; pw_continue] pw_tie) == 7#2.
Proof. repeat split; reflexivity. Qed.

Example pw_strict_gap_block_identity :
  lr_stream_selected_block 1 pw_old_period pw_restart =
    lr_pending_step_block 1 (lr_stream_selected_state 1 pw_old_period) pw_restart.
Proof.
  apply lr_stream_selected_block_is_step.
  repeat constructor; simpl; intuition discriminate.
Qed.

Example pw_strict_gap_resets_base_owner_and_work :
  lr_stream_selected_owner 1 pw_old_period pw_restart = 10%nat /\
  lr_busy_base (lr_stream_selected_block 1 pw_old_period pw_restart) == 4 /\
  lr_busy_work (lr_stream_selected_block 1 pw_old_period pw_restart) == 1.
Proof. repeat split; reflexivity. Qed.

Example pw_old_period_has_no_request_of_new_owner :
  lr_stream_owner_before 1 pw_old_period pw_restart = [].
Proof. reflexivity. Qed.

Example pw_continuation_after_restart_block_identity :
  lr_stream_selected_block 1 (pw_old_period ++ [pw_restart]) pw_after_restart =
    lr_pending_step_block 1
      (lr_stream_selected_state 1 (pw_old_period ++ [pw_restart])) pw_after_restart.
Proof.
  apply lr_stream_selected_block_is_step, pw_distinct_ids_despite_repeated_input_owner.
Qed.

Example pw_continuation_after_restart_uses_only_current_period :
  lr_stream_owner_before 1 (pw_old_period ++ [pw_restart]) pw_after_restart =
    [lr_pending_assign_owner 10 pw_restart] /\
  lr_busy_work
    (lr_stream_selected_block 1 (pw_old_period ++ [pw_restart]) pw_after_restart) == 3#2.
Proof. split; reflexivity. Qed.

Example pw_reconstructed_owner_labels :
  map lr_pending_owner (lr_pending_catalogue 1 pw_all) =
    [7%nat; 7%nat; 7%nat; 10%nat; 10%nat].
Proof. reflexivity. Qed.

Definition pw_old_departures : lr_departure_trace :=
  fun _ => [LRDepartureEvent 7 1; LRDepartureEvent 8 3; LRDepartureEvent 9 (7#2)].

Example pw_old_completed_service_is_positive :
  lr_event_owner_service 7 (lr_pending_catalogue 1 pw_all) pw_old_departures 5 == 7#2.
Proof. reflexivity. Qed.

Example pw_old_completed_service_cannot_pay_new_owner :
  lr_event_owner_service
    (lr_stream_selected_owner 1 (pw_old_period ++ [pw_restart]) pw_after_restart)
    (lr_pending_catalogue 1 pw_all) pw_old_departures 5 == 0.
Proof. reflexivity. Qed.

(* The identity theorem requires no numerical side conditions.  In
   particular, the supplied list is not required to be arrival-sorted. *)
Example pw_identity_has_no_rate_size_or_arrival_order_hypothesis
    rho firstArrival firstSize selectedArrival selectedSize :
  let first := LRPendingRequest 7 42 firstArrival firstSize in
  let selected := LRPendingRequest 8 42 selectedArrival selectedSize in
  lr_stream_selected_block rho [first] selected =
    lr_pending_step_block rho (lr_stream_selected_state rho [first]) selected.
Proof.
  cbv zeta. apply lr_stream_selected_block_is_step.
  repeat constructor; simpl; intuition discriminate.
Qed.

Example pw_zero_rate_and_zero_size_remain_structural :
  lr_stream_selected_block 0 [LRPendingRequest 7 42 10 0]
    (LRPendingRequest 8 42 0 0) =
  lr_pending_step_block 0 (lr_stream_selected_state 0 [LRPendingRequest 7 42 10 0])
    (LRPendingRequest 8 42 0 0).
Proof. apply pw_identity_has_no_rate_size_or_arrival_order_hypothesis. Qed.

Example pw_negative_rate_and_size_remain_structural :
  lr_stream_selected_block (-1) [LRPendingRequest 7 42 10 (-2)]
    (LRPendingRequest 8 42 0 (-3)) =
  lr_pending_step_block (-1)
    (lr_stream_selected_state (-1) [LRPendingRequest 7 42 10 (-2)])
    (LRPendingRequest 8 42 0 (-3)).
Proof. apply pw_identity_has_no_rate_size_or_arrival_order_hypothesis. Qed.

(* Reusing an identifier across periods makes the owner filter collect
   unrelated historical work.  Positive sizes, positive rate and ordered
   arrivals alone therefore cannot replace the unique-identifier premise. *)
Definition pw_reused_id := LRPendingRequest 7 99 2 1.

Example pw_reused_ids_are_not_stable :
  ~ lr_event_stable_ids [pw_first; pw_reused_id].
Proof.
  intros Hids. inversion Hids as [|id ids Hfresh Hrest]; subst.
  apply Hfresh. simpl; auto.
Qed.

Example pw_reused_id_starts_a_distinct_partition_period :
  length (lr_pending_partition 1 [pw_first; pw_reused_id]) = 2%nat.
Proof. reflexivity. Qed.

Example pw_reused_id_owner_filter_collects_old_period :
  lr_stream_owner_before 1 [pw_first] pw_reused_id =
    [lr_pending_assign_owner 7 pw_first].
Proof. reflexivity. Qed.

Example pw_reused_id_filtered_work_is_two :
  lr_busy_work (lr_stream_selected_block 1 [pw_first] pw_reused_id) == 2.
Proof. reflexivity. Qed.

Example pw_reused_id_partition_work_is_one :
  lr_busy_work
    (lr_pending_step_block 1 (lr_stream_selected_state 1 [pw_first]) pw_reused_id) == 1.
Proof. reflexivity. Qed.

Example pw_reused_id_disproves_unconditional_block_identity :
  lr_stream_selected_block 1 [pw_first] pw_reused_id <>
    lr_pending_step_block 1 (lr_stream_selected_state 1 [pw_first]) pw_reused_id.
Proof.
  intros Hblocks. pose proof (f_equal lr_busy_work Hblocks) as Hwork.
  vm_compute in Hwork. discriminate.
Qed.
