(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Delivered service units, including partially served requests. This bridge
   does not identify service with the sizes of completed requests. The LR
   pending-service premise remains explicit; exact discrete paper busy-period
   correspondence is NOT assumed or claimed by this module. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List.
From WcetProof Require Import LRArithmetic LRService LRCompletion.
Import ListNotations.
Local Open Scope Q_scope.

Section Units.
Context {Request : Type}.
Variable size : Request -> Q.
Variable delivered : Request -> Q -> Q.

Fixpoint unit_work (requests : list Request) : Q :=
  match requests with [] => 0 | r :: rest => size r + unit_work rest end.
Fixpoint unit_service (requests : list Request) (t : Q) : Q :=
  match requests with [] => 0 | r :: rest => delivered r t + unit_service rest t end.

Definition unit_accounting requests :=
  forall r t, In r requests -> 0 <= delivered r t <= size r.
Definition unit_fifo requests :=
  forall before r after t, requests = before ++ r :: after ->
    delivered r t < size r ->
    forall younger, In younger after -> delivered younger t == 0.

Lemma unit_work_app xs ys :
  unit_work (xs ++ ys) == unit_work xs + unit_work ys.
Proof. induction xs; simpl; [ring|rewrite IHxs; ring]. Qed.
Lemma unit_service_app xs ys t :
  unit_service (xs ++ ys) t == unit_service xs t + unit_service ys t.
Proof. induction xs; simpl; [ring|rewrite IHxs; ring]. Qed.
Lemma unit_service_upper xs t :
  (forall r, In r xs -> delivered r t <= size r) ->
  unit_service xs t <= unit_work xs.
Proof.
  induction xs as [|r rest IH]; simpl; intros H; [lra|].
  assert (Hr := H r (or_introl eq_refl)).
  assert (Hs : unit_service rest t <= unit_work rest).
  { apply IH. intros q Hq. apply H. right; exact Hq. }
  lra.
Qed.
Lemma unit_service_zero xs t :
  (forall r, In r xs -> delivered r t == 0) -> unit_service xs t == 0.
Proof.
  induction xs as [|r rest IH]; simpl; intros H; [reflexivity|].
  rewrite (H r (or_introl eq_refl)), IH; [ring|].
  intros q Hq. apply H. right; exact Hq.
Qed.

(* No finish field is needed: a prefix threshold forces the selected request
   to have received its entire size. FIFO prevents younger service from being
   mistaken for service needed by this prefix. *)
Theorem unit_prefix_threshold before r after t :
  unit_accounting (before ++ r :: after) ->
  unit_fifo (before ++ r :: after) ->
  unit_work (before ++ [r]) <= unit_service (before ++ r :: after) t ->
  delivered r t == size r.
Proof.
  intros Haccount Hfifo Hthreshold.
  assert (Hr : 0 <= delivered r t <= size r).
  { apply Haccount. apply in_or_app; right; simpl; auto. }
  destruct (Qlt_le_dec (delivered r t) (size r)) as [Hpending|Hdone]; [|lra].
  assert (Htail : unit_service after t == 0).
  { apply unit_service_zero. eapply Hfifo; [reflexivity|exact Hpending]. }
  assert (Hbefore : unit_service before t <= unit_work before).
  { apply unit_service_upper. intros q Hq. apply Haccount.
    apply in_or_app; left; exact Hq. }
  rewrite unit_work_app, unit_service_app in Hthreshold.
  simpl in Hthreshold. rewrite Htail in Hthreshold. lra.
Qed.

(* A service contract at the owner-period level gives a completion witness.
   The operational completion law relates delivered units to actual events;
   it assumes neither a finite finish in advance nor the LR deadline. *)
Theorem unit_lr_completion before r after theta rho base
    (departure : Request -> Q -> Prop) :
  0 <= theta -> 0 < rho -> 0 <= unit_work (before ++ [r]) ->
  unit_accounting (before ++ r :: after) ->
  unit_fifo (before ++ r :: after) ->
  lr_pending_service theta rho
    {| lr_busy_base := base; lr_busy_work := unit_work (before ++ [r]) |}
    (unit_service (before ++ r :: after)) ->
  (forall t, delivered r t == size r ->
    exists f, departure r f /\ f <= t) ->
  exists f, departure r f /\
    f <= base + theta + unit_work (before ++ [r]) / rho.
Proof.
  intros Htheta Hr Hw Ha Hfifo Hservice Hdeparture.
  set (block := {| lr_busy_base := base;
                  lr_busy_work := unit_work (before ++ [r]) |}).
  pose proof (lr_pending_service_reaches_work theta rho block
    (unit_service (before ++ r :: after)) Htheta Hr Hw Hservice) as Hthreshold.
  destruct (Hdeparture (lr_busy_deadline theta rho block)
    (unit_prefix_threshold before r after _ Ha Hfifo Hthreshold)) as [f [Hf Htime]].
  exists f. split; [exact Hf|].
  unfold lr_busy_deadline, lr_busy_end, block in Htime; simpl in Htime; lra.
Qed.

Theorem unit_lr_recurrence before r after theta rho previous arrival
    (departure : Request -> Q -> Prop) :
  0 <= theta -> 0 < rho -> 0 <= unit_work (before ++ [r]) ->
  unit_accounting (before ++ r :: after) ->
  unit_fifo (before ++ r :: after) ->
  lr_busy_work (lr_busy_extend rho previous arrival (size r)) ==
    unit_work (before ++ [r]) ->
  lr_pending_service theta rho
    (lr_busy_extend rho previous arrival (size r))
    (unit_service (before ++ r :: after)) ->
  (forall t, delivered r t == size r ->
    exists f, departure r f /\ f <= t) ->
  exists f, departure r f /\
    f <= lr_finish theta rho arrival (lr_busy_deadline theta rho previous) (size r).
Proof.
  intros Htheta Hr Hw Ha Hfifo Hwork Hservice Hdeparture.
  set (block := lr_busy_extend rho previous arrival (size r)).
  assert (Hnonneg : 0 <= lr_busy_work block) by (unfold block; rewrite Hwork; exact Hw).
  pose proof (lr_pending_service_reaches_work theta rho block
    (unit_service (before ++ r :: after)) Htheta Hr Hnonneg Hservice) as Hthreshold.
  assert (Hprefix : unit_work (before ++ [r]) <=
    unit_service (before ++ r :: after) (lr_busy_deadline theta rho block)).
  { unfold block in Hthreshold. rewrite Hwork in Hthreshold. exact Hthreshold. }
  destruct (Hdeparture (lr_busy_deadline theta rho block)
    (unit_prefix_threshold before r after _ Ha Hfifo Hprefix)) as [f [Hf Htime]].
  exists f. split; [exact Hf|].
  unfold block in Htime. rewrite lr_busy_extend_deadline in Htime. exact Htime.
Qed.
End Units.

Print Assumptions unit_prefix_threshold.
Print Assumptions unit_lr_completion.
Print Assumptions unit_lr_recurrence.
