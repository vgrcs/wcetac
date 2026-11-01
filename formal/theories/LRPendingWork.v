(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   Structural connection between selected owner-prefix work and the computed
   current period.  Stable request identifiers prevent a closed period from
   sharing the current period's owner.  Filtering the catalogue consequently
   selects exactly that current period, with all request sizes unchanged.

   These identities require no arrival ordering, positivity, departure, FIFO
   or service assumptions.  They do not establish the paper's service premise;
   they identify the block to which the separate completion theorem applies. *)
From Stdlib Require Import QArith Lists.List Bool Arith.
From WcetProof Require Import LRCompletion LRPendingEvents LRPendingOwnership LRPendingStreams.
Import ListNotations.

Definition lr_pending_current_owner_disjoint state :=
  forall current, lr_pending_current state = Some current ->
    ~ In (lr_pending_period_owner current)
      (map lr_pending_period_owner (lr_pending_closed state)).

Lemma lr_pending_stable_prefix before after :
  lr_event_stable_ids (before ++ after) -> lr_event_stable_ids before.
Proof.
  unfold lr_event_stable_ids. rewrite map_app.
  induction (map lr_pending_id before) as [|first rest IH]; simpl; intros Hids.
  - constructor.
  - inversion Hids; subst. constructor.
    + intros Hin. apply H1. apply in_or_app; left; exact Hin.
    + apply IH; assumption.
Qed.

Theorem lr_stream_selection_stable_prefix arrivals before request :
  lr_stream_stable_ids arrivals -> lr_stream_selection arrivals before request ->
  lr_event_stable_ids (before ++ [request]).
Proof.
  intros Hids [after Hselection].
  pose proof (Hids (lr_pending_arrival request)) as Hprefix.
  rewrite Hselection in Hprefix.
  apply lr_pending_stable_prefix with (after := after).
  rewrite <- app_assoc; exact Hprefix.
Qed.

Theorem lr_pending_state_stable_owner_disjoint state :
  lr_event_stable_ids (lr_pending_state_requests state) ->
  lr_pending_current_owner_disjoint state.
Proof.
  destruct state as [closed [current|]]; unfold lr_pending_current_owner_disjoint; simpl;
    intros Hids selected Hselected; [inversion Hselected; subst selected|discriminate].
  unfold lr_event_stable_ids, lr_pending_state_requests, lr_pending_periods in Hids; simpl in Hids.
  rewrite map_app, concat_app in Hids; simpl in Hids.
  rewrite app_nil_r, map_app in Hids.
  intros Howner. apply in_map_iff in Howner as [previous [Hequal Hprevious]].
  eapply (lr_stream_nodup_disjoint _ _ (lr_pending_period_owner current) Hids).
  - rewrite <- Hequal. unfold lr_pending_period_owner.
    apply in_map. apply in_concat. exists (lr_pending_period_requests previous).
    split; [apply in_map; exact Hprevious|]. simpl; auto.
  - unfold lr_pending_period_owner, lr_pending_period_requests; simpl; auto.
Qed.

Lemma lr_pending_owner_filter_assigned owner requests :
  lr_event_owner_requests owner (map (lr_pending_assign_owner owner) requests) =
  map (lr_pending_assign_owner owner) requests.
Proof.
  unfold lr_event_owner_requests. induction requests; simpl; [reflexivity|].
  rewrite Nat.eqb_refl, IHrequests. reflexivity.
Qed.

Lemma lr_pending_other_owner_filter_assigned owner other requests :
  other <> owner ->
  lr_event_owner_requests owner (map (lr_pending_assign_owner other) requests) = [].
Proof.
  intros Hneq. assert (Heqb : Nat.eqb other owner = false) by (apply Nat.eqb_neq; exact Hneq).
  unfold lr_event_owner_requests. induction requests; simpl; [reflexivity|].
  rewrite Heqb; exact IHrequests.
Qed.

Lemma lr_pending_closed_owner_filter_empty owner closed :
  ~ In owner (map lr_pending_period_owner closed) ->
  lr_event_owner_requests owner (concat (map lr_pending_period_catalogue closed)) = [].
Proof.
  induction closed as [|period rest IH]; intros Hfresh; [reflexivity|].
  change (lr_event_owner_requests owner
    (lr_pending_period_catalogue period ++ concat (map lr_pending_period_catalogue rest)) = []).
  unfold lr_event_owner_requests at 1. rewrite filter_app.
  change (lr_event_owner_requests owner (lr_pending_period_catalogue period) ++
    lr_event_owner_requests owner (concat (map lr_pending_period_catalogue rest)) = []).
  unfold lr_pending_period_catalogue at 1. rewrite lr_pending_other_owner_filter_assigned.
  - simpl. apply IH. intros Hin. apply Hfresh; right; exact Hin.
  - intros Hequal. apply Hfresh; left; exact Hequal.
Qed.

Theorem lr_pending_current_owner_filter state current :
  lr_pending_current state = Some current ->
  lr_pending_current_owner_disjoint state ->
  lr_event_owner_requests (lr_pending_period_owner current) (lr_pending_state_catalogue state) =
  lr_pending_period_catalogue current.
Proof.
  intros Hcurrent Hdisjoint.
  unfold lr_pending_state_catalogue, lr_pending_periods. rewrite Hcurrent, map_app, concat_app.
  change (lr_event_owner_requests (lr_pending_period_owner current)
    (concat (map lr_pending_period_catalogue (lr_pending_closed state)) ++
      (lr_pending_period_catalogue current ++ [])) = lr_pending_period_catalogue current).
  rewrite app_nil_r. unfold lr_event_owner_requests at 1. rewrite filter_app.
  change (lr_event_owner_requests (lr_pending_period_owner current)
    (concat (map lr_pending_period_catalogue (lr_pending_closed state))) ++
    lr_event_owner_requests (lr_pending_period_owner current) (lr_pending_period_catalogue current) =
    lr_pending_period_catalogue current).
  rewrite lr_pending_closed_owner_filter_empty by (apply Hdisjoint; exact Hcurrent).
  change (lr_event_owner_requests (lr_pending_period_owner current)
    (lr_pending_period_catalogue current) = lr_pending_period_catalogue current).
  unfold lr_pending_period_catalogue. apply lr_pending_owner_filter_assigned.
Qed.

Lemma lr_pending_assign_owner_preserves_work owner requests :
  lr_event_work (map (lr_pending_assign_owner owner) requests) = lr_event_work requests.
Proof. induction requests; simpl; [reflexivity|rewrite IHrequests; reflexivity]. Qed.

Theorem lr_stream_selected_owner_requests_is_current rho before request current :
  lr_event_stable_ids (before ++ [request]) ->
  lr_pending_current (lr_pending_partition_step rho (lr_stream_selected_state rho before) request) =
    Some current ->
  lr_stream_owner_before rho before request ++ [lr_stream_selected_request rho before request] =
    lr_pending_period_catalogue current.
Proof.
  intros Hids Hcurrent.
  assert (Hstate : lr_pending_state_requests
    (lr_pending_partition_step rho (lr_stream_selected_state rho before) request) = before ++ [request]).
  { rewrite lr_pending_step_requests. unfold lr_stream_selected_state.
    rewrite lr_pending_fold_requests. reflexivity. }
  assert (Hdisjoint : lr_pending_current_owner_disjoint
    (lr_pending_partition_step rho (lr_stream_selected_state rho before) request)).
  { apply lr_pending_state_stable_owner_disjoint. rewrite Hstate; exact Hids. }
  pose proof (lr_pending_current_owner_filter _ current Hcurrent Hdisjoint) as Hfilter.
  rewrite lr_pending_step_catalogue in Hfilter.
  unfold lr_stream_selected_state in Hfilter.
  rewrite lr_pending_fold_catalogue in Hfilter; simpl in Hfilter.
  change (lr_event_owner_requests (lr_pending_period_owner current)
    (lr_pending_catalogue rho before ++ [lr_stream_selected_request rho before request]) =
    lr_pending_period_catalogue current) in Hfilter.
  assert (Howner : lr_stream_selected_owner rho before request = lr_pending_period_owner current).
  { unfold lr_stream_selected_owner, lr_pending_step_owner. rewrite Hcurrent; reflexivity. }
  rewrite <- Howner in Hfilter.
  unfold lr_event_owner_requests at 1 in Hfilter. rewrite filter_app in Hfilter.
  change (lr_stream_owner_before rho before request ++
    (if Nat.eqb (lr_stream_selected_owner rho before request) (lr_stream_selected_owner rho before request)
     then [lr_stream_selected_request rho before request] else []) =
    lr_pending_period_catalogue current) in Hfilter.
  rewrite Nat.eqb_refl in Hfilter; exact Hfilter.
Qed.

Theorem lr_stream_selected_block_is_step rho before request :
  lr_event_stable_ids (before ++ [request]) ->
  lr_stream_selected_block rho before request =
  lr_pending_step_block rho (lr_stream_selected_state rho before) request.
Proof.
  intros Hids.
  destruct (lr_pending_step_current rho (lr_stream_selected_state rho before) request)
    as [current [earlier [Hcurrent _]]].
  pose proof (lr_stream_selected_owner_requests_is_current rho before request current Hids Hcurrent) as Hrequests.
  unfold lr_stream_selected_block. rewrite Hrequests.
  unfold lr_pending_step_block. rewrite Hcurrent.
  unfold lr_pending_period_catalogue. rewrite lr_pending_assign_owner_preserves_work.
  reflexivity.
Qed.

Print Assumptions lr_stream_selection_stable_prefix.
Print Assumptions lr_pending_state_stable_owner_disjoint.
Print Assumptions lr_pending_current_owner_filter.
Print Assumptions lr_stream_selected_owner_requests_is_current.
Print Assumptions lr_stream_selected_block_is_step.
