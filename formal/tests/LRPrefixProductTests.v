(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import PipelineObserved LRFetchSemantics LRFetchSnapshots LRPrefixProduct.
Import ListNotations.

Definition prefix_test_hit (cache : option nat) address :=
  match cache with Some saved => Nat.eqb saved address | None => false end.
Definition prefix_test_access (_ : option nat) (address : nat) := Some address.
Definition prefix_test_join (cache saved : option nat) :=
  match cache,saved with Some a,Some b => if Nat.eqb a b then Some a else None | _,_ => None end.
Definition prefix_test_resources (_ : nat) : list nat := [].
Definition prefix_test_run addresses permits :=
  lr_prefix_product_run addresses prefix_test_hit prefix_test_access prefix_test_join
    prefix_test_resources permits observed_empty (lr_snapshot_empty None).
Definition prefix_test_summary addresses permits :=
  match prefix_test_run addresses permits with
  | None => None
  | Some (prefix,events,state) => Some
      (observed_issued prefix,observed_decoded prefix,observed_retired prefix,
       lr_fetch_round_count events,lr_snapshot_cache state)
  end.
Definition prefix_test_saved addresses permits id :=
  match prefix_test_run addresses permits with
  | None => None | Some (_,_,state) => Some (lr_snapshot_saved state id) end.
Definition prefix_test_extra addresses permits id :=
  match prefix_test_run addresses permits with
  | None => None | Some (prefix,_,_) =>
      match nth_error (observed_issues prefix) id with
      | Some issue => Some (observed_issue_extra issue) | None => None end end.

Example prefix_pending_issue_needs_no_finish :
  prefix_test_summary (fun i => i) [true] = Some (1,0,0,1,Some 0).
Proof. reflexivity. Qed.
Example prefix_post_access_snapshot_owned :
  prefix_test_saved (fun i => i) [true] 0 = Some (Some (Some 0)).
Proof. reflexivity. Qed.
Example prefix_unissued_snapshot_absent :
  prefix_test_saved (fun i => i) [true] 1 = Some None.
Proof. reflexivity. Qed.
Example prefix_cold_fetch_computed_miss : prefix_test_extra (fun _ => 0) [true] 0 = Some true.
Proof. reflexivity. Qed.
Example prefix_repeated_address_computed_hit : prefix_test_extra (fun _ => 0) [true;true] 1 = Some false.
Proof. reflexivity. Qed.
Example prefix_distinct_address_computed_miss : prefix_test_extra (fun i => i) [true;true] 1 = Some true.
Proof. reflexivity. Qed.
Example prefix_gate_keeps_younger_unissued :
  prefix_test_summary (fun i => i) [true;false] = Some (1,0,0,2,Some 0).
Proof. reflexivity. Qed.
Example prefix_control_drain_only_selected :
  prefix_test_summary (fun i => i) [true;false;false;false;false] = Some (1,1,1,5,Some 0).
Proof. reflexivity. Qed.
Example prefix_retirement_removes_owned_snapshot :
  prefix_test_saved (fun i => i) [true;false;false;false;false] 0 = Some None.
Proof. reflexivity. Qed.
Example prefix_three_live_slots_stop_issue :
  prefix_test_summary (fun i => i) [true;true;true;true] = Some (3,2,0,4,Some 2).
Proof. reflexivity. Qed.
Example prefix_retirement_join_keeps_global_effects_conservative :
  prefix_test_summary (fun i => i) [true;true;true;true;true] = Some (3,3,1,5,None).
Proof. reflexivity. Qed.
Example prefix_same_round_new_fetch_before_old_retirement :
  prefix_test_summary (fun i => i) [true;true;true;true;true;true] = Some (4,3,2,6,None).
Proof. reflexivity. Qed.
Example prefix_new_owner_saves_pre_retirement_post_fetch :
  prefix_test_saved (fun i => i) [true;true;true;true;true;true] 3 = Some (Some (Some 3)).
Proof. reflexivity. Qed.
Example prefix_old_owner_removed_on_simultaneous_issue :
  prefix_test_saved (fun i => i) [true;true;true;true;true;true] 1 = Some None.
Proof. reflexivity. Qed.
Example prefix_snapshot_values_not_supplied :
  exists final events after,
    prefix_test_run (fun i => i) [true;true;false] = Some (final,events,after) /\
    observed_wf final /\ lr_observed_support final after.
Proof. apply lr_prefix_product_run_fresh. Qed.
Example prefix_snapshot_expansion_has_no_future_schedule_premise permits :
  exists final events after,
    prefix_test_run (fun i => i) permits = Some (final,events,after) /\
    observed_wf final /\ lr_observed_support final after.
Proof. apply lr_prefix_product_run_fresh. Qed.
Example prefix_generated_pending_tails_never_overdue permits :
  exists final events after,
    prefix_test_run (fun i => i) permits = Some (final,events,after) /\
    observed_wf final /\ lr_observed_support final after /\ observed_tail_pending final.
Proof. apply lr_prefix_product_run_fresh_with_pending. Qed.
Example prefix_pending_tail_property_of_computed_result addresses permits final events after :
  prefix_test_run addresses permits = Some (final,events,after) -> observed_tail_pending final.
Proof. apply lr_prefix_product_fresh_tail_pending. Qed.
Example prefix_generated_decoded_pending_finishes_soon addresses permits final events after i d :
  prefix_test_run addresses permits = Some (final,events,after) ->
  observed_retired final <= i -> nth_error (observed_decodes final) i = Some d ->
  d+2 = observed_round final \/ d+2 = S (observed_round final).
Proof.
  intros Hrun Hi Hd. destruct (lr_prefix_product_run_fresh addresses prefix_test_hit
    prefix_test_access prefix_test_join prefix_test_resources permits None)
    as [last [emitted [state [Hfresh [Hwf _]]]]].
  unfold prefix_test_run in Hrun. rewrite Hrun in Hfresh. inversion Hfresh; subst.
  eapply observed_pending_decoded_finishes_soon; [exact (proj1 (proj2 Hwf))| |exact Hi|exact Hd].
  eapply prefix_pending_tail_property_of_computed_result. exact Hrun.
Qed.

(* Count/shape admission is deliberately distinct from the pending-tail
   premise: a fabricated overdue prefix can satisfy the count constraints. *)
Definition prefix_overdue := ObservedPrefix 10 [ObservedIssue 0 false] [1] [].
Example prefix_overdue_counts_still_well_formed : observed_count_wf prefix_overdue.
Proof. unfold observed_count_wf,observed_retired,observed_decoded,observed_issued,prefix_overdue; simpl; lia. Qed.
Example prefix_overdue_tail_is_not_assumed_valid : ~ observed_tail_pending prefix_overdue.
Proof. intros H. specialize (H 0 1 (Nat.le_refl 0) eq_refl). simpl in H. lia. Qed.

Definition prefix_bad_saved : @lr_snapshot_state nat (option nat) :=
  {| lr_snapshot_cache := None; lr_snapshot_saved := fun _ => Some None |}.
Example prefix_stale_ownership_does_not_expand :
  lr_prefix_product_step (fun i => i) prefix_test_hit prefix_test_access prefix_test_join
    prefix_test_resources true observed_empty prefix_bad_saved = None.
Proof. reflexivity. Qed.
