(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List Bool Arith.
From WcetProof Require Import LRService LRCompletion LRHistory LRPendingEvents
  LRPendingOwnership LRPendingEventsTests.
Import ListNotations.
Local Open Scope Q_scope.

(* Input owner fields are deliberately wrong.  Arrival-only annotation
   reconstructs them from the first request of each computed virtual period. *)
Definition po_first := LRPendingRequest 10 77 0 1.
Definition po_tie := LRPendingRequest 11 99 1 1.
Definition po_gap := LRPendingRequest 12 77 (5#2) 1.
Definition po_last := LRPendingRequest 13 99 (7#2) 1.
Definition po_requests := [po_first; po_tie; po_gap; po_last].

Example po_empty_partition : lr_pending_partition 1 [] = [].
Proof. reflexivity. Qed.

Example po_first_request_owns_first_period :
  map lr_pending_period_owner (lr_pending_partition 1 [po_first]) = [10%nat].
Proof. reflexivity. Qed.

Example po_tied_arrival_extends_period :
  map lr_pending_period_owner (lr_pending_partition 1 [po_first; po_tie]) = [10%nat].
Proof. reflexivity. Qed.

Example po_tied_arrival_keeps_original_base :
  lr_busy_base (lr_pending_step_block 1
    (lr_pending_partition_fold 1 [po_first] lr_pending_partition_empty) po_tie) == 0.
Proof. reflexivity. Qed.

Example po_tied_arrival_increases_prefix_work :
  lr_busy_work (lr_pending_step_block 1
    (lr_pending_partition_fold 1 [po_first] lr_pending_partition_empty) po_tie) == 2.
Proof. reflexivity. Qed.

Example po_strict_gap_starts_new_owner :
  map lr_pending_period_owner (lr_pending_partition 1 [po_first; po_tie; po_gap]) =
    [10%nat; 12%nat].
Proof. reflexivity. Qed.

Example po_rational_new_period_base :
  lr_busy_base (lr_pending_step_block 1
    (lr_pending_partition_fold 1 [po_first; po_tie] lr_pending_partition_empty) po_gap) == 5#2.
Proof. reflexivity. Qed.

Example po_owner_labels_recomputed :
  map lr_pending_owner (lr_pending_catalogue 1 po_requests) = [10%nat; 10%nat; 12%nat; 12%nat].
Proof. reflexivity. Qed.

Example po_exact_request_preservation :
  concat (map lr_pending_period_requests (lr_pending_partition 1 po_requests)) = po_requests.
Proof. apply lr_pending_partition_exact. Qed.

Example po_catalogue_matches_partition :
  lr_pending_catalogue 1 po_requests =
    concat (map lr_pending_period_catalogue (lr_pending_partition 1 po_requests)).
Proof. apply lr_pending_catalogue_partition. Qed.

Example po_prefix_labels_stable :
  exists later, lr_pending_catalogue 1 po_requests =
    lr_pending_catalogue 1 [po_first; po_tie] ++ later.
Proof. apply (lr_pending_catalogue_extension 1 [po_first; po_tie] [po_gap; po_last]). Qed.

Example po_pending_owner_may_grow_later :
  lr_pending_catalogue 1 [po_first; po_tie] =
    lr_pending_catalogue 1 [po_first] ++ [lr_pending_assign_owner 10 po_tie].
Proof. reflexivity. Qed.

Example po_owner_stable_across_later_gap :
  exists prefix whole earlier later,
    lr_pending_current (lr_pending_partition_step 1
      (lr_pending_partition_fold 1 [po_first] lr_pending_partition_empty) po_tie) = Some prefix /\
    lr_pending_period_requests prefix = earlier ++ [po_tie] /\
    In whole (lr_pending_partition 1 po_requests) /\
    lr_pending_period_owner prefix = lr_pending_period_owner whole /\
    lr_busy_base (lr_pending_period_block prefix) = lr_busy_base (lr_pending_period_block whole) /\
    lr_pending_period_requests whole = earlier ++ po_tie :: later.
Proof. apply (lr_pending_request_owner_stable 1 [po_first] po_tie [po_gap; po_last]). Qed.

Example po_derived_catalogue_owner_matches_final_period :
  exists prefix whole earlier later,
    In (lr_pending_assign_owner (lr_pending_period_owner prefix) po_tie)
      (lr_pending_catalogue 1 po_requests) /\
    lr_pending_period_requests prefix = earlier ++ [po_tie] /\
    In whole (lr_pending_partition 1 po_requests) /\
    lr_pending_period_owner prefix = lr_pending_period_owner whole /\
    lr_pending_period_requests whole = earlier ++ po_tie :: later.
Proof. apply (lr_pending_catalogue_request_owner 1 [po_first] po_tie [po_gap; po_last]). Qed.

Example po_input_ids_unique : lr_event_stable_ids po_requests.
Proof. repeat constructor; simpl; intuition discriminate. Qed.

Example po_annotation_preserves_ids :
  lr_event_stable_ids (lr_pending_catalogue 1 po_requests).
Proof. apply lr_pending_catalogue_stable_ids, po_input_ids_unique. Qed.

Example po_annotation_preserves_sizes :
  map lr_pending_size (lr_pending_catalogue 1 po_requests) = map lr_pending_size po_requests.
Proof. apply lr_pending_annotation_sizes. Qed.

Example po_computed_owner_has_positive_work :
  lr_event_positive (lr_event_owner_requests 10 (lr_pending_catalogue 1 po_requests)).
Proof. apply lr_pending_catalogue_owner_positive. repeat constructor; cbv; easy. Qed.

Example po_history_bridge_accepts_any_finish_assignment finish :
  map (lr_pending_period_image finish) (lr_pending_partition 1 po_requests) =
    lr_history_partition 1 (map (lr_pending_history_image finish) po_requests).
Proof. apply lr_pending_partition_history_image. Qed.

(* These values are deliberately impossible finishing times.  The statement
   is only a partition identity and therefore cannot assert completion. *)
Example po_finish_fields_not_read_by_partition :
  map lr_period_block
    (lr_history_partition 1 (map (lr_pending_history_image (fun _ => -100)) po_requests)) =
  map lr_period_block
    (lr_history_partition 1 (map (lr_pending_history_image (fun _ => 100)) po_requests)).
Proof. reflexivity. Qed.

Example po_simultaneous_arrivals_share_owner :
  map lr_pending_owner (lr_pending_catalogue 1
    [po_first; LRPendingRequest 11 999 0 1]) = [10%nat; 10%nat].
Proof. reflexivity. Qed.

Example po_other_period_cannot_supply_first_owner_service :
  lr_event_owner_service 10 (lr_pending_catalogue 1 po_requests)
    (fun _ => [LRDepartureEvent 12 3; LRDepartureEvent 13 4]) 4 == 0.
Proof. reflexivity. Qed.

Example po_early_actual_finish_does_not_reset_virtual_owner :
  lr_pending_step_owner 1
    (lr_pending_partition_fold 1 [po_first] lr_pending_partition_empty)
    (LRPendingRequest 11 999 (1#2) 1) = 10%nat.
Proof. reflexivity. Qed.

Example po_computed_owner_completion_uses_event_witness :
  lr_event_completed_by pe_trace pe_first 1.
Proof.
  pose proof (lr_pending_computed_owner_completion (1#2) 2 [] pe_first [] [] [] pe_trace)
    as Hcompletion. cbv zeta in Hcompletion.
  assert (Hpositive : lr_event_positive [pe_first]) by (repeat constructor; cbv; easy).
  assert (Hfifo : lr_event_fifo
    (lr_event_owner_requests 7 (lr_pending_catalogue 2 [pe_first])) pe_trace).
  { intros before request after Hsplit later Hin time Hdone.
    change ([lr_pending_assign_owner 7 pe_first] = before ++ request :: after) in Hsplit.
    destruct before as [|head rest]; simpl in Hsplit.
    - inversion Hsplit; subst. contradiction.
    - inversion Hsplit. destruct rest; discriminate. }
  specialize (Hcompletion ltac:(lra) ltac:(lra) Hpositive eq_refl Hfifo pe_pending_contract).
  eapply lr_event_completion_time_equiv; [exact pe_trace_extensional| |exact Hcompletion].
  reflexivity.
Qed.
