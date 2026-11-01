(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Coherent finite LR histories instantiate the service transition used by
   the abstract-interpretation embedding.  The virtual partition and prefix
   ownership are computed from the immutable arrival/size sequence.  FIFO
   completed-packet service supplies prefix completion; the whole owning
   period supplies the LR service curve.  No recurrence or prefix-completion
   inequality is assumed by the adapter.

   Histories already record actual finite finishing times.  This theorem
   does not establish existence of finishes, nor alignment with machine or
   pipeline events.  Nonnegative arrival times are relative to the empty
   sentinel; nonempty block identities use exact rational equivalence. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRArithmetic LRService LRHistory LRSemantics
  LRAbstraction.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_history_active_block theta state : lr_busy_block :=
  match lr_period_current state with
  | Some period => lr_period_block period
  | None => {| lr_busy_base := -theta; lr_busy_work := 0 |}
  end.

Definition lr_history_request_before theta rho before r : lr_service_state :=
  {| lr_service_clock := lr_request_arrival r;
     lr_service_block := lr_history_active_block theta
       (lr_history_fold rho before lr_history_empty) |}.

Definition lr_history_request_after theta rho before r : lr_service_state :=
  let state := lr_history_request_before theta rho before r in
  {| lr_service_clock := Qmax (lr_service_clock state + 1) (lr_request_finish r);
     lr_service_block := lr_busy_extend rho (lr_service_block state)
       (lr_service_clock state) (lr_request_size r) |}.

Lemma lr_history_extended_prefix theta rho state r prefix :
  0 <= theta -> 0 <= lr_request_arrival r ->
  lr_period_current (lr_history_step rho state r) = Some prefix ->
  lr_busy_base (lr_busy_extend rho (lr_history_active_block theta state)
    (lr_request_arrival r) (lr_request_size r)) == lr_period_base prefix /\
  lr_busy_work (lr_busy_extend rho (lr_history_active_block theta state)
    (lr_request_arrival r) (lr_request_size r)) ==
    lr_history_work (lr_period_requests prefix).
Proof.
  intros Htheta Harrival. destruct state as [completed [active|]];
    unfold lr_history_step, lr_history_active_block; simpl.
  - destruct (lr_period_continues rho active r) eqn:Hcontinue; simpl; intros Hprefix;
      inversion Hprefix; subst prefix; clear Hprefix.
    + unfold lr_period_continues in Hcontinue. apply Qle_bool_iff in Hcontinue.
      unfold lr_busy_extend. destruct (Qlt_le_dec
        (lr_busy_end rho (lr_period_block active)) (lr_request_arrival r)); [lra|].
      unfold lr_period_add, lr_period_block; simpl.
      split; [reflexivity|]. rewrite lr_history_work_app; simpl. ring.
    + assert (Hafter : lr_busy_end rho (lr_period_block active) < lr_request_arrival r).
      { destruct (Qlt_le_dec (lr_busy_end rho (lr_period_block active))
          (lr_request_arrival r)); [assumption|].
        assert (Htrue : lr_period_continues rho active r = true)
          by (unfold lr_period_continues; apply Qle_bool_iff; assumption).
        congruence. }
      unfold lr_busy_extend. destruct (Qlt_le_dec
        (lr_busy_end rho (lr_period_block active)) (lr_request_arrival r)); [|lra].
      unfold lr_period_start; simpl. split; [reflexivity|ring].
  - intros Hprefix. inversion Hprefix; subst prefix; clear Hprefix.
    unfold lr_busy_extend. destruct (Qlt_le_dec
      (lr_busy_end rho {| lr_busy_base := -theta; lr_busy_work := 0 |})
      (lr_request_arrival r)) as [Hnew|Hsame].
    + unfold lr_period_start; simpl. split; [reflexivity|ring].
    + assert (Hend : lr_busy_end rho
          {| lr_busy_base := -theta; lr_busy_work := 0 |} == -theta)
        by (unfold lr_busy_end, Qdiv; simpl; ring).
      unfold lr_period_start; simpl. split; [rewrite Hend in Hsame; lra|ring].
Qed.

Lemma lr_history_active_nonnegative theta rho before :
  lr_history_positive before ->
  0 <= lr_busy_work (lr_history_active_block theta
    (lr_history_fold rho before lr_history_empty)).
Proof.
  intros Hpositive. unfold lr_history_active_block.
  destruct (lr_period_current (lr_history_fold rho before lr_history_empty))
    as [active|] eqn:Hcurrent; simpl; [|apply Qle_refl].
  assert (Hin : In active (lr_history_partition rho before)).
  { unfold lr_history_partition, lr_state_periods. rewrite Hcurrent.
    apply in_or_app; right; simpl; auto. }
  destruct (lr_history_period_segment rho before active Hin) as [first [last Hsegment]].
  apply lr_history_work_nonnegative. eapply lr_history_positive_segment.
  rewrite <- Hsegment. exact Hpositive.
Qed.

Lemma lr_history_active_envelope theta rho state :
  lr_busy_deadline theta rho (lr_history_active_block theta state) ==
    lr_state_envelope theta rho state.
Proof.
  unfold lr_history_active_block, lr_state_envelope.
  destruct (lr_period_current state); [reflexivity|].
  unfold lr_busy_deadline, lr_busy_end, Qdiv; simpl; ring.
Qed.

Theorem lr_history_request_after_envelope theta rho before r :
  0 <= theta -> 0 <= lr_request_arrival r ->
  lr_service_envelope theta rho (lr_history_request_after theta rho before r) ==
    lr_history_envelope theta rho (before ++ [r]).
Proof.
  intros Htheta Harrival.
  unfold lr_service_envelope, lr_history_request_after, lr_history_request_before; simpl.
  rewrite lr_busy_extend_deadline, lr_history_envelope_recurrence by assumption.
  unfold lr_finish, lr_history_envelope.
  setoid_rewrite lr_history_active_envelope. reflexivity.
Qed.

Theorem lr_history_request_service_step theta rho requests before r after :
  0 <= theta -> 0 < rho ->
  lr_history_positive requests -> lr_history_fifo requests ->
  (forall p, In p (lr_history_partition rho requests) -> lr_period_service theta rho p) ->
  requests = before ++ r :: after -> 0 <= lr_request_arrival r ->
  lr_service_step theta rho (LRServiceRequest (lr_request_size r))
    (lr_history_request_before theta rho before r)
    (lr_history_request_after theta rho before r).
Proof.
  intros Htheta Hrate Hpositive Hfifo Hserver Hrequests Harrival.
  destruct (lr_history_request_ownership rho before r after)
    as [prefix [whole [earlier [later [Hcurrent [Hprefix [Hin [Hbase Hwhole]]]]]]]].
  rewrite <- Hrequests in Hin.
  destruct (lr_history_period_segment rho requests whole Hin) as [first [last Hsegment]].
  assert (HpositiveWhole : lr_history_positive (lr_period_requests whole)).
  { eapply lr_history_positive_segment. rewrite <- Hsegment; exact Hpositive. }
  assert (HfifoWhole : lr_history_fifo (lr_period_requests whole)).
  { eapply lr_history_fifo_segment. rewrite <- Hsegment; exact Hfifo. }
  assert (HpositiveBefore : lr_history_positive before).
  { unfold lr_history_positive in *. rewrite Hrequests, Forall_app in Hpositive. tauto. }
  assert (Hsize : 0 <= lr_request_size r).
  { unfold lr_history_positive in Hpositive. rewrite Hrequests, Forall_app in Hpositive.
    destruct Hpositive as [_ Htail]. inversion Htail; subst; lra. }
  destruct (lr_history_extended_prefix theta rho
    (lr_history_fold rho before lr_history_empty) r prefix
    Htheta Harrival Hcurrent) as [HextendedBase HextendedWork].
  unfold lr_history_request_after.
  eapply lr_service_request_step with
    (lastFinish := lr_history_last_completion (lr_period_requests whole))
    (served := lr_history_served (lr_period_requests whole)).
  - exact Hsize.
  - unfold lr_service_work_nonnegative, lr_history_request_before; simpl.
    apply lr_history_active_nonnegative; exact HpositiveBefore.
  - apply lr_history_completion_bounded. rewrite Hwhole. apply in_or_app; right; simpl; auto.
  - unfold lr_history_request_before; simpl. unfold lr_server_service.
    setoid_rewrite HextendedBase. rewrite Hbase. exact (Hserver whole Hin).
  - unfold lr_history_request_before; simpl. unfold lr_completion_semantics.
    setoid_rewrite HextendedWork. rewrite Hprefix, Hwhole.
    apply lr_history_fifo_prefix_completion; rewrite <- Hwhole; assumption.
Qed.

Theorem lr_history_request_embedding theta rho requests before r after abstract :
  0 <= theta -> 0 < rho ->
  lr_history_positive requests -> lr_history_fifo requests ->
  (forall p, In p (lr_history_partition rho requests) -> lr_period_service theta rho p) ->
  requests = before ++ r :: after -> 0 <= lr_request_arrival r ->
  lr_embedding_gamma theta rho abstract (lr_history_request_before theta rho before r) ->
  lr_embedding_gamma theta rho
    (lr_abstract_event theta rho (LRServiceRequest (lr_request_size r)) abstract)
    (lr_history_request_after theta rho before r).
Proof.
  intros Htheta Hrate Hpositive Hfifo Hserver Hrequests Harrival Hinvariant.
  eapply lr_embedding_step_sound; [exact Htheta|exact Hrate|exact Hinvariant|].
  eapply lr_history_request_service_step; eauto.
Qed.

Print Assumptions lr_history_extended_prefix.
Print Assumptions lr_history_request_service_step.
Print Assumptions lr_history_request_embedding.
