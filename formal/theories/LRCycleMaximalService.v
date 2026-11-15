(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Finite unit-profile LR completion from maximal discrete busy intervals.
   Pending owner service is an explicit external resource guarantee. *)
From Stdlib Require Import QArith Qround Lqa Lists.List.
From WcetProof Require Import LRArithmetic LRService LRHistory LRUnitService
  LRDiscreteService LRIntervalDemand LRMaximalService LRCycleBusy LRCycleOwnership.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_cycle_maximal_service theta rho requests
    (delivered : lr_history_request -> Q -> Q) :=
  forall base last, lr_cycle_maximal rho requests base last ->
    lr_cycle_owner_service lr_request_size delivered theta rho base
      (lr_requests_between (inject_Z base) (inject_Z last) requests).

Theorem computed_cycle_owner_service theta rho requests delivered before p after base :
  0 < rho -> rho <= 1 -> lr_history_positive requests ->
  lr_history_arrival_ordered requests -> lr_integer_arrivals requests ->
  (forall r, In r requests -> 1 <= lr_request_size r) ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_period_base p == inject_Z base ->
  lr_cycle_maximal_service theta rho requests delivered ->
  lr_cycle_owner_service lr_request_size delivered theta rho base (lr_period_requests p).
Proof.
  intros Hr Hrate Hp Ho Hi Hsizes E Hb Hservice.
  specialize (Hservice base (Qfloor (lr_busy_end rho (lr_period_block p))-1)%Z
    (computed_unit_period_cycle_maximal rho requests before p after base
      Hr Hrate Hp Ho Hi Hsizes E Hb)).
  rewrite (computed_cycle_exact_owner rho requests before p after base
    Hr Hrate Hp Ho Hi Hsizes E Hb) in Hservice. exact Hservice.
Qed.

Theorem cycle_maximal_prefix_completion theta rho requests delivered before p after
    earlier r later (departure : lr_history_request -> Q -> Prop) :
  0 <= theta -> 0 < rho -> rho <= 1 ->
  lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_integer_arrivals requests ->
  (forall q, In q requests -> 1 <= lr_request_size q) ->
  lr_history_partition rho requests = before ++ p :: after ->
  lr_period_requests p = earlier ++ r :: later ->
  lr_cycle_maximal_service theta rho requests delivered ->
  unit_accounting lr_request_size delivered (lr_period_requests p) ->
  unit_fifo lr_request_size delivered (lr_period_requests p) ->
  (forall tick : Z, delivered r (inject_Z tick) == lr_request_size r ->
    exists f, departure r f /\ f <= inject_Z tick) ->
  exists f, departure r f /\ f <= inject_Z (Qceiling
    (lr_period_base p + theta + lr_history_work (earlier ++ [r])/rho)).
Proof.
  intros Htheta Hr Hrate Hp Ho Hi Hsizes E Ep Hservice Ha Hfifo Hdepart.
  assert (Hin : In p (lr_history_partition rho requests)).
  { rewrite E; apply in_or_app; right; simpl; auto. }
  assert (Hmember : forall q, In q (lr_period_requests p) -> In q requests).
  { intros q Hq. destruct (lr_history_period_segment rho requests p Hin) as [b [a Es]].
    rewrite Es. apply in_or_app; right; apply in_or_app; left; exact Hq. }
  pose proof (lr_history_partition_virtual rho requests) as Hv.
  apply Forall_forall with (x:=p) in Hv; [|exact Hin].
  destruct (lr_virtual_period_first_request rho p Hv) as [first [rest [Ef Hb]]].
  destruct (Hi first ltac:(apply Hmember; rewrite Ef; simpl; auto)) as [base Hbase].
  assert (Hbq : lr_period_base p == inject_Z base) by (rewrite Hb; exact Hbase).
  pose proof (computed_cycle_owner_service theta rho requests delivered before p after base
    Hr Hrate Hp Ho Hi Hsizes E Hbq Hservice) as Howner.
  rewrite Ep in Ha, Hfifo, Howner.
  set (block := {| lr_busy_base := lr_period_base p; lr_busy_work := unit_work lr_request_size (earlier ++ [r]) |}).
  assert (Hw : 0 <= lr_busy_work block).
  { unfold block; simpl. rewrite history_unit_work. apply lr_history_work_nonnegative.
    apply Forall_forall. intros q Hq.
    assert (Hsize : 1 <= lr_request_size q).
    { apply Hsizes, Hmember. rewrite Ep. apply in_app_or in Hq.
      destruct Hq as [Hq|[<-|[]]]; apply in_or_app; [left; exact Hq|right; simpl; auto]. } lra. }
  assert (Hpending : lr_discrete_pending_service theta rho block
    (unit_service delivered (earlier ++ r :: later))).
  { assert (Es : earlier ++ r :: later = (earlier ++ [r]) ++ later)
      by (rewrite <- app_assoc; reflexivity).
    rewrite Es in Ha, Howner |- *.
    eapply lr_cycle_owner_prefix_pending; eauto; reflexivity. }
  pose proof (lr_discrete_reaches_work theta rho block
    (unit_service delivered (earlier ++ r :: later)) Htheta Hr Hw Hpending) as Hthreshold.
  destruct (Hdepart (Qceiling (lr_busy_deadline theta rho block))
    (unit_prefix_threshold lr_request_size delivered earlier r later _ Ha Hfifo Hthreshold))
    as [f [Hf Htime]].
  exists f; split; [exact Hf|].
  unfold lr_busy_deadline, lr_busy_end, block in Htime; simpl in Htime.
  rewrite history_unit_work in Htime.
  setoid_replace (lr_period_base p + theta + lr_history_work (earlier ++ [r])/rho)
    with (lr_period_base p + lr_history_work (earlier ++ [r])/rho + theta) by ring.
  exact Htime.
Qed.

Theorem cycle_maximal_service_request_recurrence theta rho requests delivered
    (departure : lr_history_request -> Q -> Prop) :
  0 <= theta -> 0 < rho -> rho <= 1 ->
  lr_history_positive requests -> lr_history_arrival_ordered requests ->
  lr_integer_arrivals requests ->
  (forall r, In r requests -> 1 <= lr_request_size r) ->
  lr_cycle_maximal_service theta rho requests delivered ->
  (forall p, In p (lr_history_partition rho requests) ->
    unit_accounting lr_request_size delivered (lr_period_requests p) /\
    unit_fifo lr_request_size delivered (lr_period_requests p)) ->
  forall before r after, requests = before ++ r :: after ->
    0 <= lr_request_arrival r ->
    (forall tick : Z, delivered r (inject_Z tick) == lr_request_size r ->
      exists f, departure r f /\ f <= inject_Z tick) ->
    exists f, departure r f /\ f <= inject_Z (Qceiling
      (lr_finish theta rho (lr_request_arrival r)
        (lr_history_envelope theta rho before) (lr_request_size r))).
Proof.
  intros Htheta Hr Hrate Hp Ho Hi Hsizes Hservice Haccount before r after E Harrival Hdepart.
  destruct (lr_history_request_ownership rho before r after)
    as [prefix [whole [earlier [later [Hcurrent [Hprefix [Hin [Hbase Hwhole]]]]]]]].
  rewrite <- E in Hin.
  destruct (Haccount whole Hin) as [Ha Hfifo].
  apply in_split in Hin as [groupsBefore [groupsAfter Epartition]].
  destruct (cycle_maximal_prefix_completion theta rho requests delivered groupsBefore
    whole groupsAfter earlier r later departure Htheta Hr Hrate Hp Ho Hi Hsizes
    Epartition Hwhole Hservice Ha Hfifo Hdepart) as [f [Hf Hfinish]].
  exists f; split; [exact Hf|].
  assert (Hdeadline : lr_period_deadline theta rho prefix ==
    lr_period_base whole + theta + lr_history_work (earlier ++ [r])/rho).
  { unfold lr_period_deadline, lr_busy_deadline, lr_busy_end, lr_period_block.
    simpl. rewrite Hprefix, Hbase. ring. }
  rewrite <- Hdeadline in Hfinish.
  pose proof (lr_history_step_envelope theta rho
    (lr_history_fold rho before lr_history_empty) r Htheta Harrival) as Henvelope.
  unfold lr_state_envelope at 1 in Henvelope. rewrite Hcurrent in Henvelope.
  unfold lr_history_envelope. rewrite <- Henvelope. exact Hfinish.
Qed.
Print Assumptions computed_cycle_owner_service.
Print Assumptions cycle_maximal_prefix_completion.
Print Assumptions cycle_maximal_service_request_recurrence.
