(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Locally finite, potentially infinite arrival streams. Service is observed
   on the same continuing execution, not on a separately truncated run. *)
From Stdlib Require Import QArith Qround Qminmax Lqa Lia Arith Lists.List.
From WcetProof Require Import LRArithmetic LRService LRHistory LRUnitService
  LROwnerContinuation LRMaximalService LRIntervalDemand LRCycleBusy LRCycleOwnership.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_stream_prefix (stream : nat -> lr_history_request) n :=
  map stream (seq 0 n).
Definition lr_stream_cut stream n (tick : Z) :=
  forall k, (n <= k)%nat -> inject_Z tick < lr_request_arrival (stream k).
Definition lr_stream_locally_finite stream :=
  forall tick : Z, exists n, lr_stream_cut stream n tick.

Lemma stream_prefix_split stream k extra :
  lr_stream_prefix stream (S k + extra) =
    lr_stream_prefix stream k ++ stream k :: map stream (seq (S k) extra).
Proof.
  unfold lr_stream_prefix. replace (S k + extra)%nat with (k + S extra)%nat by lia.
  rewrite seq_app, map_app. simpl. reflexivity.
Qed.

(* All local profiles are checked on arrival prefixes; none asserts a finite
   end to the complete stream or a preassigned completion time. *)
Definition lr_stream_profile stream := forall n,
  lr_history_positive (lr_stream_prefix stream n) /\
  lr_history_arrival_ordered (lr_stream_prefix stream n) /\
  lr_integer_arrivals (lr_stream_prefix stream n) /\
  (forall r, In r (lr_stream_prefix stream n) -> 1 <= lr_request_size r).

(* Causal pending-service contract at one observation boundary. A cut must
   include every arrival through that boundary. It may include later arrivals;
   global accounting/FIFO on the same execution prevents crediting younger
   work while the selected request is unfinished. *)
Definition lr_stream_pending_service theta rho stream delivered :=
  forall n tick, lr_stream_cut stream n tick ->
  forall base last, lr_cycle_maximal rho (lr_stream_prefix stream n) base last ->
    inject_Z base <= inject_Z tick ->
    (exists r, In r (lr_requests_between (inject_Z base) (inject_Z last)
      (lr_stream_prefix stream n)) /\ delivered r (inject_Z tick) < lr_request_size r) ->
    Qmax 0 (rho*(inject_Z tick-inject_Z base-theta)) <=
      unit_service delivered (lr_requests_between (inject_Z base) (inject_Z last)
        (lr_stream_prefix stream n)) (inject_Z tick).

Theorem growing_stream_request_completion theta rho stream delivered departure :
  0 <= theta -> 0 < rho -> rho <= 1 ->
  lr_stream_profile stream -> lr_stream_locally_finite stream ->
  lr_stream_pending_service theta rho stream delivered ->
  (forall n p, In p (lr_history_partition rho (lr_stream_prefix stream n)) ->
    unit_accounting lr_request_size delivered (lr_period_requests p) /\
    unit_fifo lr_request_size delivered (lr_period_requests p)) ->
  forall k, 0 <= lr_request_arrival (stream k) ->
    (forall tick : Z, delivered (stream k) (inject_Z tick) == lr_request_size (stream k) ->
      exists f, departure (stream k) f /\ f <= inject_Z tick) ->
    exists f, departure (stream k) f /\ f <= inject_Z (Qceiling
      (lr_finish theta rho (lr_request_arrival (stream k))
        (lr_history_envelope theta rho (lr_stream_prefix stream k)) (lr_request_size (stream k)))).
Proof.
  intros Htheta Hr Hrate Hprofile Hfinite Hservice Haccount k Harrival Hdepart.
  set (deadline := lr_finish theta rho (lr_request_arrival (stream k))
    (lr_history_envelope theta rho (lr_stream_prefix stream k)) (lr_request_size (stream k))).
  set (tick := Qceiling deadline).
  destruct (Hfinite tick) as [extra Hcut].
  set (n := (S k + extra)%nat).
  assert (Hcutn : lr_stream_cut stream n tick).
  { intros j Hj. apply Hcut. unfold n in Hj; lia. }
  destruct (Hprofile n) as [Hp [Ho [Hi Hsizes]]].
  pose proof (stream_prefix_split stream k extra) as Esplit.
  fold n in Esplit.
  destruct (lr_history_request_ownership rho (lr_stream_prefix stream k) (stream k)
    (map stream (seq (S k) extra)))
    as [prefix [whole [earlier [later [Hcurrent [Hprefix [Hin [Hbase Hwhole]]]]]]]].
  rewrite <- Esplit in Hin.
  destruct (Haccount n whole Hin) as [Ha Hfifo].
  assert (Hmember : forall r, In r (lr_period_requests whole) -> In r (lr_stream_prefix stream n)).
  { intros r HrIn. destruct (lr_history_period_segment rho _ whole Hin) as [b [a E]].
    rewrite E. apply in_or_app; right; apply in_or_app; left; exact HrIn. }
  pose proof (lr_history_partition_virtual rho (lr_stream_prefix stream n)) as Hv.
  apply Forall_forall with (x:=whole) in Hv; [|exact Hin].
  destruct (lr_virtual_period_first_request rho whole Hv) as [first [rest [Efirst Hbfirst]]].
  destruct (Hi first ltac:(apply Hmember; rewrite Efirst; simpl; auto)) as [base Hb].
  assert (Hbaseq : lr_period_base whole == inject_Z base) by (rewrite Hbfirst; exact Hb).
  apply in_split in Hin as [groupsBefore [groupsAfter Epartition]].
  pose proof (computed_unit_period_cycle_maximal rho (lr_stream_prefix stream n)
    groupsBefore whole groupsAfter base Hr Hrate Hp Ho Hi Hsizes Epartition Hbaseq) as Hmax.
  pose proof (computed_cycle_exact_owner rho (lr_stream_prefix stream n)
    groupsBefore whole groupsAfter base Hr Hrate Hp Ho Hi Hsizes Epartition Hbaseq) as Howner.
  assert (Hdeadline : deadline == lr_period_base whole +
    lr_history_work (earlier ++ [stream k])/rho + theta).
  { pose proof (lr_history_step_envelope theta rho
      (lr_history_fold rho (lr_stream_prefix stream k) lr_history_empty) (stream k)
      Htheta Harrival) as Henvelope.
    unfold lr_state_envelope at 1 in Henvelope. rewrite Hcurrent in Henvelope.
    unfold deadline, lr_history_envelope. rewrite <- Henvelope.
    unfold lr_period_deadline, lr_busy_deadline, lr_busy_end, lr_period_block; simpl.
    rewrite Hprefix, Hbase. reflexivity. }
  assert (Hwork : 0 <= lr_history_work (earlier ++ [stream k])).
  { apply lr_history_work_nonnegative, Forall_forall. intros r HrIn.
    assert (1 <= lr_request_size r).
    { apply Hsizes, Hmember. rewrite Hwhole. apply in_app_or in HrIn.
      destruct HrIn as [HrIn|[<-|[]]]; apply in_or_app; [left; exact HrIn|right; simpl; auto]. } lra. }
  assert (HbaseTime : inject_Z base <= inject_Z tick).
  { pose proof (Qle_ceiling deadline) as Hround.
    pose proof (Qinv_le_0_compat rho ltac:(lra)) as Hinv.
    pose proof (Qmult_le_0_compat _ _ Hwork Hinv) as Hnonneg.
    unfold Qdiv in Hdeadline. unfold tick. lra. }
  assert (Hcurve : lr_history_work (earlier ++ [stream k]) <=
    rho*(inject_Z tick-inject_Z base-theta)).
  { pose proof (Qle_ceiling deadline) as Hround.
    assert (Hidentity : rho*(deadline-inject_Z base-theta) ==
      lr_history_work (earlier ++ [stream k])).
    { rewrite Hdeadline, Hbaseq. field; lra. }
    unfold tick. nra. }
  assert (Hthreshold : unit_work lr_request_size (earlier ++ [stream k]) <=
    unit_service delivered (lr_period_requests whole) (inject_Z tick)).
  { destruct (Qlt_le_dec (unit_service delivered (lr_period_requests whole) (inject_Z tick))
      (unit_work lr_request_size (earlier ++ [stream k]))) as [Hpending|Hdone]; [|exact Hdone].
    assert (HpendingOwner : exists r, In r (lr_period_requests whole) /\
      delivered r (inject_Z tick) < lr_request_size r).
    { assert (Htail : 0 <= unit_service delivered later (inject_Z tick)).
      { apply owner_service_nonnegative. intros r HrIn. apply Ha.
        rewrite Hwhole; apply in_or_app; right; simpl; right; exact HrIn. }
      rewrite Hwhole, unit_service_app in Hpending.
      change (unit_service delivered earlier (inject_Z tick) +
        (delivered (stream k) (inject_Z tick) + unit_service delivered later (inject_Z tick)) <
        unit_work lr_request_size (earlier ++ [stream k])) in Hpending.
      assert (HprefixPending : unit_service delivered (earlier ++ [stream k]) (inject_Z tick) <
        unit_work lr_request_size (earlier ++ [stream k])).
      { rewrite unit_service_app; simpl; lra. }
      destruct (owner_insufficient_service_witness lr_request_size delivered
        (earlier ++ [stream k]) (inject_Z tick) HprefixPending) as [r [HrIn Hless]].
      exists r; split; [|exact Hless]. rewrite Hwhole. apply in_app_or in HrIn.
      destruct HrIn as [HrIn|[<-|[]]]; apply in_or_app; [left; exact HrIn|right; simpl; auto]. }
    specialize (Hservice n tick Hcutn base _ Hmax HbaseTime).
    rewrite Howner in Hservice. specialize (Hservice HpendingOwner).
    pose proof (Q.le_max_r 0 (rho*(inject_Z tick-inject_Z base-theta))) as Hmaxcurve.
    rewrite history_unit_work. lra. }
  rewrite Hwhole in Ha, Hfifo, Hthreshold.
  destruct (Hdepart tick (unit_prefix_threshold lr_request_size delivered earlier (stream k)
    later _ Ha Hfifo Hthreshold)) as [f [Hf Hbound]].
  exists f; split; assumption.
Qed.
Print Assumptions growing_stream_request_completion.

(* Adding any finite suffix preserves the selected request's owning base and
   preceding owner work. The full period may acquire younger requests. *)
Theorem growing_stream_owner_stable rho stream k extra :
  exists prefix whole earlier later,
    lr_period_current (lr_history_step rho
      (lr_history_fold rho (lr_stream_prefix stream k) lr_history_empty) (stream k)) = Some prefix /\
    lr_period_requests prefix = earlier ++ [stream k] /\
    In whole (lr_history_partition rho (lr_stream_prefix stream (S k + extra))) /\
    lr_period_base prefix = lr_period_base whole /\
    lr_period_requests whole = earlier ++ stream k :: later.
Proof.
  rewrite stream_prefix_split.
  apply lr_history_request_ownership.
Qed.
Print Assumptions growing_stream_owner_stable.
