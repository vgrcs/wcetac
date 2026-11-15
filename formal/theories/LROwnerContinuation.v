(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Period-wide service until owned requests finish, and its prefix consequence.
   Stiliadis/Varma Definition 4 extends service through the last departure of
   the owning busy period. The unfinished-history formulation below states
   continuation without assuming such a departure already exists. The finite
   adapter proves one direction from their completed-period formulation; it
   does not assert logical equivalence for potentially infinite histories.
   Actual/maximal busy-period ownership is a separate stream adapter. *)
From Stdlib Require Import QArith Qminmax Lqa Lists.List.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRUnitService.
Import ListNotations.
Local Open Scope Q_scope.

Section Owner.
Context {Request : Type}.
Variable size : Request -> Q.
Variable delivered : Request -> Q -> Q.

Definition lr_owner_continuation theta rho base requests : Prop :=
  forall t, base <= t ->
    (exists r, In r requests /\ delivered r t < size r) ->
    Qmax 0 (rho * (t-base-theta)) <= unit_service delivered requests t.

Lemma owner_service_nonnegative requests t :
  (forall r, In r requests -> 0 <= delivered r t) ->
  0 <= unit_service delivered requests t.
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [lra|].
  assert (Hr := H r (or_introl eq_refl)).
  assert (Hs : 0 <= unit_service delivered rest t).
  { apply IH. intros q Hq. apply H. right; exact Hq. }
  lra.
Qed.

Lemma owner_insufficient_service_witness requests t :
  unit_service delivered requests t < unit_work size requests ->
  exists r, In r requests /\ delivered r t < size r.
Proof.
  induction requests as [|r rest IH]; simpl; intros H; [exfalso; lra|].
  destruct (Qlt_le_dec (delivered r t) (size r)) as [Hless|Hfull].
  - exists r. split; [left; reflexivity|exact Hless].
  - destruct (IH ltac:(lra)) as [q [Hin Hq]].
    exists q. split; [right; exact Hin|exact Hq].
Qed.

(* A single period-wide service assumption supplies every prefix obligation.
   It is not necessary to assume a new resource guarantee per request. *)
Theorem lr_owner_prefix_pending theta rho block prefix suffix :
  unit_accounting size delivered (prefix ++ suffix) ->
  lr_busy_work block == unit_work size prefix ->
  lr_owner_continuation theta rho (lr_busy_base block) (prefix ++ suffix) ->
  lr_pending_service theta rho block (unit_service delivered (prefix ++ suffix)).
Proof.
  intros Ha Hwork Howner t Hbase Hpending.
  apply Howner; [exact Hbase|].
  assert (Htail : 0 <= unit_service delivered suffix t).
  { apply owner_service_nonnegative. intros r Hin. apply Ha.
    apply in_or_app; right; exact Hin. }
  rewrite unit_service_app in Hpending. rewrite Hwork in Hpending.
  destruct (owner_insufficient_service_witness prefix t ltac:(lra)) as [r [Hin Hr]].
  exists r; split; [apply in_or_app; left; exact Hin|exact Hr].
Qed.

(* Finite completed-period correspondence: lastFinish is allowed HERE only.
   It is deliberately absent from the general owner and recurrence theorems. *)
Theorem lr_completed_period_owner_continuation theta rho base requests lastFinish :
  lr_server_service theta rho base lastFinish (unit_service delivered requests) ->
  (forall t r, lastFinish <= t -> In r requests -> delivered r t == size r) ->
  lr_owner_continuation theta rho base requests.
Proof.
  intros Hservice Hfinished t Hbase [r [Hin Hpending]].
  destruct (Qlt_le_dec t lastFinish) as [Hbefore|Hafter].
  - apply Hservice; lra.
  - specialize (Hfinished t r Hafter Hin). exfalso; lra.
Qed.

Theorem lr_owner_unit_recurrence before r after theta rho previous arrival
    (departure : Request -> Q -> Prop) :
  0 <= theta -> 0 < rho -> 0 <= unit_work size (before ++ [r]) ->
  unit_accounting size delivered (before ++ r :: after) ->
  unit_fifo size delivered (before ++ r :: after) ->
  lr_busy_work (lr_busy_extend rho previous arrival (size r)) ==
    unit_work size (before ++ [r]) ->
  lr_owner_continuation theta rho
    (lr_busy_base (lr_busy_extend rho previous arrival (size r)))
    (before ++ r :: after) ->
  (forall t, delivered r t == size r -> exists f, departure r f /\ f <= t) ->
  exists f, departure r f /\
    f <= lr_finish theta rho arrival (lr_busy_deadline theta rho previous) (size r).
Proof.
  intros Htheta Hr Hw Ha Hfifo Hwork Howner Hdeparture.
  eapply unit_lr_recurrence; eauto.
  assert (Heq : before ++ r :: after = (before ++ [r]) ++ after).
  { rewrite <- app_assoc. reflexivity. }
  rewrite Heq in Ha, Howner |- *.
  eapply lr_owner_prefix_pending; eauto.
Qed.
End Owner.
Print Assumptions lr_owner_prefix_pending.
Print Assumptions lr_completed_period_owner_continuation.
Print Assumptions lr_owner_unit_recurrence.
