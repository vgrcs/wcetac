(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Whole computed partition separation, independent of finish fields. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List.
From WcetProof Require Import LRService LRHistory LRPendingEvents LRPendingOwnership LRBusyMaximality.
Import ListNotations.
Local Open Scope Q_scope.

Definition period_before rho p q :=
  lr_busy_end rho (lr_period_block p) < lr_period_base q.
Fixpoint period_chain rho periods : Prop :=
  match periods with
  | [] => True
  | p :: rest => Forall (period_before rho p) rest /\ period_chain rho rest
  end.

Lemma period_chain_snoc rho periods last :
  period_chain rho (periods ++ [last]) <->
  period_chain rho periods /\ Forall (fun p => period_before rho p last) periods.
Proof.
  induction periods as [|p rest IH]; simpl.
  - split; intros; [split; [exact I|constructor]|split; [constructor|exact I]].
  - rewrite Forall_app, IH. split.
    + intros [[Hrest Hlast] [Hchain Hall]]. inversion Hlast; subst.
      split; [split; assumption|constructor; assumption].
    + intros [[Hrest Hchain] Hall]. inversion Hall; subst.
      split; [split; [exact Hrest|constructor; [assumption|constructor]]|].
      split; assumption.
Qed.

Definition partition_chain_state rho state :=
  period_chain rho (lr_state_periods state) /\
  match lr_period_current state with
  | None => lr_periods_completed state = []
  | Some p => 0 <= lr_history_work (lr_period_requests p)
  end.

Lemma nonnegative_period_end rho p :
  0 < rho -> 0 <= lr_history_work (lr_period_requests p) ->
  lr_period_base p <= lr_busy_end rho (lr_period_block p).
Proof.
  intros Hr Hw. unfold lr_busy_end, lr_period_block; simpl.
  assert (Hdiv : 0 <= lr_history_work (lr_period_requests p) / rho).
  { unfold Qdiv. apply Qmult_le_0_compat; [exact Hw|apply Qinv_le_0_compat; lra]. }
  lra.
Qed.

Theorem partition_step_chain rho state r :
  0 < rho -> 0 < lr_request_size r -> partition_chain_state rho state ->
  partition_chain_state rho (lr_history_step rho state r).
Proof.
  intros Hr Hsize. destruct state as [closed [active|]];
    unfold partition_chain_state, lr_state_periods, lr_history_step; simpl.
  - intros [Hchain Hwork]. destruct (lr_period_continues rho active r) eqn:E; simpl.
    + split.
      * apply period_chain_snoc. apply period_chain_snoc in Hchain as [Hclosed Hbefore].
        split; [exact Hclosed|exact Hbefore].
      * rewrite lr_history_work_app. simpl. lra.
    + split.
      * apply period_chain_snoc. split; [exact Hchain|].
        pose proof (lr_period_restart_has_gap rho active r E) as Hgap.
        pose proof (nonnegative_period_end rho active Hr Hwork) as Hend.
        apply period_chain_snoc in Hchain as [_ Hbefore].
        apply Forall_app; split.
        -- apply Forall_forall. intros p Hin.
           apply Forall_forall with (x:=p) in Hbefore; [|exact Hin].
           unfold period_before in *. simpl in *. lra.
        -- constructor; [exact Hgap|constructor].
      * simpl. lra.
  - intros [_ ->]. split; [simpl; split; [constructor|exact I]|simpl; lra].
Qed.

Theorem partition_fold_chain rho requests state :
  0 < rho -> lr_history_positive requests -> partition_chain_state rho state ->
  partition_chain_state rho (lr_history_fold rho requests state).
Proof.
  intros Hr Hp. revert state. induction Hp; intros state Hstate; simpl; [exact Hstate|].
  apply IHHp. apply partition_step_chain; assumption.
Qed.

Theorem computed_partition_separated rho requests :
  0 < rho -> lr_history_positive requests ->
  period_chain rho (lr_history_partition rho requests).
Proof.
  intros Hr Hp. assert (Hempty : partition_chain_state rho lr_history_empty) by (split; simpl; auto).
  exact (proj1 (partition_fold_chain rho requests lr_history_empty Hr Hp Hempty)).
Qed.

Lemma period_chain_tail rho before rest :
  period_chain rho (before ++ rest) -> period_chain rho rest.
Proof. induction before; simpl; intros H; [exact H|apply IHbefore; tauto]. Qed.

Theorem computed_partition_later_gap rho requests before p after q :
  0 < rho -> lr_history_positive requests ->
  lr_history_partition rho requests = before ++ p :: after -> In q after ->
  period_before rho p q.
Proof.
  intros Hr Hp E Hin. pose proof (computed_partition_separated rho requests Hr Hp) as Hchain.
  rewrite E in Hchain. apply period_chain_tail in Hchain.
  destruct Hchain as [Hlater _]. apply Forall_forall with (x:=q) in Hlater; assumption.
Qed.

Theorem pending_partition_separated rho requests :
  0 < rho -> lr_event_positive requests ->
  period_chain rho (map (lr_pending_period_image (fun _ => 0))
    (lr_pending_partition rho requests)).
Proof.
  intros Hr Hp. rewrite lr_pending_partition_history_image.
  apply computed_partition_separated; [exact Hr|].
  induction Hp; simpl; constructor; assumption.
Qed.
Lemma computed_partition_suffix_properties rho requests before after :
  lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_history_partition rho requests = before ++ after ->
  lr_history_positive (concat (map lr_period_requests after)) /\
  lr_history_arrival_ordered (concat (map lr_period_requests after)).
Proof.
  intros Hp Ho E.
  assert (Hrequests : requests = concat (map lr_period_requests before) ++
    concat (map lr_period_requests after)).
  { rewrite <- (lr_history_partition_exact rho requests), E, map_app, concat_app.
    reflexivity. }
  rewrite Hrequests in Hp, Ho. split.
  - unfold lr_history_positive in *. apply Forall_app in Hp; tauto.
  - apply (lr_history_arrival_ordered_segment (concat (map lr_period_requests before))
      (concat (map lr_period_requests after)) []).
    rewrite app_nil_r; exact Ho.
Qed.

Theorem computed_partition_right_maximal rho requests before p after :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_right_maximal rho (lr_period_base p)
    (lr_busy_end rho (lr_period_block p))
    (lr_history_arrived (lr_period_requests p ++ concat (map lr_period_requests after))).
Proof.
  intros Hr Hp Ho E.
  assert (Hin : In p (lr_history_partition rho requests)).
  { rewrite E; apply in_or_app; right; simpl; auto. }
  assert (Hv : lr_virtual_busy_period rho p).
  { pose proof (lr_history_partition_virtual rho requests) as H.
    apply Forall_forall with (x:=p) in H; assumption. }
  assert (Hpp : lr_history_positive (lr_period_requests p)).
  { destruct (lr_history_period_segment rho requests p Hin) as [b [a Es]].
    eapply lr_history_positive_segment. rewrite <- Es; exact Hp. }
  destruct after as [|q rest].
  - simpl; rewrite app_nil_r. apply busy_last_period_right_maximal; assumption.
  - assert (Eq : lr_history_partition rho requests = (before ++ [p]) ++ q :: rest).
    { rewrite E, <- app_assoc; reflexivity. }
    destruct (computed_partition_suffix_properties rho requests (before ++ [p])
      (q::rest) Hp Ho Eq) as [Hpositive Hordered].
    eapply busy_period_right_maximal with (nextArrival := lr_period_base q);
      [exact Hr|exact Hv|exact Hpp|exact Hpositive| |].
    + exact (computed_partition_later_gap rho requests before p (q::rest) q Hr Hp E (or_introl eq_refl)).
    + assert (Hqv : lr_virtual_busy_period rho q).
      { pose proof (lr_history_partition_virtual rho requests) as H.
        apply Forall_forall with (x:=q) in H; [exact H|].
        rewrite E; apply in_or_app; right; simpl; auto. }
      destruct (lr_virtual_period_first_request rho q Hqv)
        as [first [remaining [Hqrequests Hbase]]].
      simpl in Hordered |- *. rewrite Hqrequests, Hbase in *.
      intros r [<-|Hinrest]; [apply Qle_refl|].
      eapply (Hordered [] first (remaining ++ concat (map lr_period_requests rest)));
        [reflexivity|exact Hinrest].
Qed.

Theorem computed_period_ranges_disjoint rho requests before p middle q after :
  0 < rho -> lr_history_positive requests ->
  lr_history_partition rho requests = before ++ p :: (middle ++ q :: after) ->
  ~ exists t, lr_period_base p <= t /\ t <= lr_busy_end rho (lr_period_block p) /\
      lr_period_base q <= t /\ t <= lr_busy_end rho (lr_period_block q).
Proof.
  intros Hr Hp E [t [Hpb [Hpe [Hqb Hqe]]]].
  assert (Hin : In q (middle ++ q :: after)) by
    (apply in_or_app; right; simpl; auto).
  pose proof (computed_partition_later_gap rho requests before p
    (middle ++ q :: after) q Hr Hp E Hin) as Hgap.
  unfold period_before in Hgap. lra.
Qed.

Print Assumptions computed_partition_later_gap.
Print Assumptions pending_partition_separated.

Print Assumptions computed_partition_right_maximal.
