(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Compose maximal arrival-period correspondence with owner service and FIFO
   prefix completion. Finite rational arrival traces; unfinished service is
   permitted. Historical finish fields are never consulted. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRHistory LRUnitService
  LROwnerContinuation LRIntervalDemand LRLeftMaximality.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_maximal_interval_service theta rho requests
    (delivered : lr_history_request -> Q -> Q) :=
  forall base endpoint, lr_arrival_maximal rho requests base endpoint ->
    lr_owner_continuation lr_request_size delivered theta rho base
      (lr_requests_between base endpoint requests).

Theorem computed_period_owner_service theta rho requests delivered before p after :
  0 < rho -> lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_maximal_interval_service theta rho requests delivered ->
  lr_owner_continuation lr_request_size delivered theta rho (lr_period_base p)
    (lr_period_requests p).
Proof.
  intros Hr Hp Ho E Hservice.
  specialize (Hservice (lr_period_base p) (lr_busy_end rho (lr_period_block p))
    (computed_partition_maximal_interval rho requests before p after Hr Hp Ho E)).
  rewrite (computed_partition_exact_interval_owner rho requests before p after Hr Hp Ho E)
    in Hservice. exact Hservice.
Qed.

Lemma history_unit_work requests :
  unit_work lr_request_size requests = lr_history_work requests.
Proof. induction requests; simpl; [reflexivity|rewrite IHrequests; reflexivity]. Qed.

Theorem maximal_service_prefix_completion theta rho requests delivered before p after
    earlier r later (departure : lr_history_request -> Q -> Prop) :
  0 <= theta -> 0 < rho ->
  lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_period_requests p = earlier ++ r :: later ->
  lr_maximal_interval_service theta rho requests delivered ->
  unit_accounting lr_request_size delivered (lr_period_requests p) ->
  unit_fifo lr_request_size delivered (lr_period_requests p) ->
  (forall t, delivered r t == lr_request_size r -> exists f, departure r f /\ f <= t) ->
  exists f, departure r f /\
    f <= lr_period_base p + theta + lr_history_work (earlier ++ [r]) / rho.
Proof.
  intros Htheta Hr Hp Ho E Eprefix Hservice Ha Hfifo Hdeparture.
  pose proof (computed_period_owner_service theta rho requests delivered before p after
    Hr Hp Ho E Hservice) as Howner.
  rewrite Eprefix in Ha, Hfifo, Howner.
  assert (Hpositive : lr_history_positive (earlier ++ [r])).
  { assert (Hin : In p (lr_history_partition rho requests)).
    { rewrite E; apply in_or_app; right; simpl; auto. }
    destruct (lr_history_period_segment rho requests p Hin) as [b [a Es]].
    assert (Hpp : lr_history_positive (lr_period_requests p)).
    { eapply lr_history_positive_segment. rewrite <- Es; exact Hp. }
    rewrite Eprefix in Hpp. unfold lr_history_positive in *.
    apply Forall_app in Hpp as [Hearly Hrl]. inversion Hrl; subst.
    apply Forall_app; split; [exact Hearly|constructor; [assumption|constructor]]. }
  rewrite <- history_unit_work.
  eapply unit_lr_completion; [exact Htheta|exact Hr| |exact Ha|exact Hfifo| |exact Hdeparture].
  - rewrite history_unit_work. apply lr_history_work_nonnegative; exact Hpositive.
  - assert (Esplit : earlier ++ r :: later = (earlier ++ [r]) ++ later)
      by (rewrite <- app_assoc; reflexivity).
    rewrite Esplit in Ha, Howner |- *.
    eapply lr_owner_prefix_pending; [exact Ha|reflexivity|exact Howner].
Qed.
Print Assumptions computed_period_owner_service.
Print Assumptions maximal_service_prefix_completion.

Theorem maximal_service_request_recurrence theta rho requests delivered
    (departure : lr_history_request -> Q -> Prop) :
  0 <= theta -> 0 < rho ->
  lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_maximal_interval_service theta rho requests delivered ->
  (forall p, In p (lr_history_partition rho requests) ->
    unit_accounting lr_request_size delivered (lr_period_requests p) /\
    unit_fifo lr_request_size delivered (lr_period_requests p)) ->
  forall before r after, requests = before ++ r :: after ->
    0 <= lr_request_arrival r ->
    (forall t, delivered r t == lr_request_size r -> exists f, departure r f /\ f <= t) ->
    exists f, departure r f /\
      f <= lr_finish theta rho (lr_request_arrival r)
        (lr_history_envelope theta rho before) (lr_request_size r).
Proof.
  intros Htheta Hr Hp Ho Hservice Haccount before r after E Harrival Hdeparture.
  destruct (lr_history_request_ownership rho before r after)
    as [prefix [whole [earlier [later [Hcurrent [Hprefix [Hin [Hbase Hwhole]]]]]]]].
  rewrite <- E in Hin.
  destruct (Haccount whole Hin) as [Ha Hfifo].
  apply in_split in Hin as [groupsBefore [groupsAfter Epartition]].
  destruct (maximal_service_prefix_completion theta rho requests delivered groupsBefore
    whole groupsAfter earlier r later departure Htheta Hr Hp Ho Epartition Hwhole
    Hservice Ha Hfifo Hdeparture) as [f [Hf Hfinish]].
  exists f; split; [exact Hf|].
  assert (HprefixBound : f <= lr_period_deadline theta rho prefix).
  { unfold lr_period_deadline, lr_busy_deadline, lr_busy_end, lr_period_block.
    simpl. rewrite Hprefix, Hbase. lra. }
  pose proof (lr_history_step_envelope theta rho
    (lr_history_fold rho before lr_history_empty) r Htheta Harrival) as Henvelope.
  unfold lr_state_envelope at 1 in Henvelope. rewrite Hcurrent in Henvelope.
  unfold lr_history_envelope. rewrite <- Henvelope. exact HprefixBound.
Qed.
Print Assumptions maximal_service_request_recurrence.
