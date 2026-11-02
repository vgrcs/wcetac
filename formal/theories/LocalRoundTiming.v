(* SPDX-License-Identifier: BSD-3-Clause
   Timing of COMPLETED rounds under an independent bounded local-memory
   service contract.  This is not an LR response-time theorem.  A round's
   simultaneous stage work advances the clock once; a blocking access is
   combined with that unit advance by maximum, never by summing stage costs.

   Labels are observations of the round, not instruction opcodes.  In the
   collecting cache profile an unknown classification has both hit and miss
   successors, each with its own label and whole machine configuration. *)
From Stdlib Require Import QArith Qminmax Lqa List.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Inductive local_round_label :=
| LocalNoAccess
| LocalCacheHit
| LocalCacheMiss.

Definition local_round_charge (delay : Q) (label : local_round_label) : Q :=
  match label with
  | LocalNoAccess | LocalCacheHit => 1
  | LocalCacheMiss => Qmax 1 delay
  end.

Definition local_round_advance delay clock label :=
  clock + local_round_charge delay label.

Inductive local_round_step (delay : Q) :
    Q -> local_round_label -> Q -> Prop :=
| local_round_no_access clock :
    local_round_step delay clock LocalNoAccess (clock + 1)
| local_round_hit clock :
    local_round_step delay clock LocalCacheHit (clock + 1)
| local_round_miss clock finish :
    clock <= finish -> finish <= clock + delay ->
    local_round_step delay clock LocalCacheMiss (Qmax (clock + 1) finish).

Lemma local_qmax_upper x y upper :
  x <= upper -> y <= upper -> Qmax x y <= upper.
Proof.
  intros Hx Hy. destruct (Qlt_le_dec x y).
  - rewrite Q.max_r by lra. exact Hy.
  - rewrite Q.max_l by lra. exact Hx.
Qed.

Lemma local_round_charge_positive delay label :
  1 <= local_round_charge delay label.
Proof. destruct label; simpl; try lra. apply Q.le_max_l. Qed.

Lemma local_round_miss_charge_covers_delay delay :
  delay <= local_round_charge delay LocalCacheMiss.
Proof. apply Q.le_max_r. Qed.

Theorem local_round_clock_contains delay before label after upper :
  local_round_step delay before label after -> before <= upper ->
  after <= local_round_advance delay upper label.
Proof.
  intros Hstep Hbefore. inversion Hstep; subst;
    unfold local_round_advance, local_round_charge; try lra.
  pose proof (Q.le_max_l 1 delay).
  pose proof (Q.le_max_r 1 delay).
  apply local_qmax_upper; lra.
Qed.

Theorem local_round_clock_progress delay before label after :
  local_round_step delay before label after -> before + 1 <= after.
Proof.
  intro Hstep. inversion Hstep; subst; try lra. apply Q.le_max_l.
Qed.

Corollary local_round_clock_nondecreasing delay before label after :
  local_round_step delay before label after -> before <= after.
Proof. intro H. pose proof (local_round_clock_progress H). lra. Qed.

Theorem local_round_charge_sound delay before label after :
  local_round_step delay before label after ->
  after - before <= local_round_charge delay label.
Proof.
  intro Hstep.
  pose proof (local_round_clock_contains Hstep (Qle_refl before)).
  unfold local_round_advance in *. lra.
Qed.

Lemma local_round_advance_nondecreasing delay before label :
  before <= local_round_advance delay before label.
Proof.
  unfold local_round_advance. pose proof (local_round_charge_positive delay label).
  lra.
Qed.

Lemma local_round_advance_monotone delay before upper label :
  before <= upper ->
  local_round_advance delay before label <= local_round_advance delay upper label.
Proof. unfold local_round_advance. lra. Qed.

Fixpoint local_round_charge_sum delay (labels : list local_round_label) : Q :=
  match labels with
  | [] => 0
  | label :: rest => local_round_charge delay label +
                     local_round_charge_sum delay rest
  end.

Fixpoint local_round_calculate delay clock (labels : list local_round_label) : Q :=
  match labels with
  | [] => clock
  | label :: rest =>
      local_round_calculate delay (local_round_advance delay clock label) rest
  end.

Inductive local_round_trace delay : Q -> list local_round_label -> Q -> Prop :=
| local_round_trace_nil clock : local_round_trace delay clock [] clock
| local_round_trace_cons before label middle labels after :
    local_round_step delay before label middle ->
    local_round_trace delay middle labels after ->
    local_round_trace delay before (label :: labels) after.

Theorem local_round_calculate_exact delay labels clock :
  local_round_calculate delay clock labels ==
  clock + local_round_charge_sum delay labels.
Proof.
  revert clock. induction labels as [|label rest IH]; intro clock; simpl.
  - ring.
  - rewrite IH. unfold local_round_advance. ring.
Qed.

Theorem local_round_trace_clock_contains delay before labels after upper :
  local_round_trace delay before labels after -> before <= upper ->
  after <= local_round_calculate delay upper labels.
Proof.
  intro Htrace. revert upper. induction Htrace; intros upper Hupper; simpl.
  - exact Hupper.
  - apply IHHtrace. eapply local_round_clock_contains; eauto.
Qed.

Theorem local_round_charge_telescoping delay before labels after :
  local_round_trace delay before labels after ->
  after - before <= local_round_charge_sum delay labels.
Proof.
  intro Htrace. induction Htrace; simpl.
  - lra.
  - pose proof (local_round_charge_sound H). lra.
Qed.

Theorem local_round_trace_clock_nondecreasing delay before labels after :
  local_round_trace delay before labels after -> before <= after.
Proof.
  intro Htrace. induction Htrace; [lra|].
  pose proof (local_round_clock_nondecreasing H). lra.
Qed.

Lemma local_round_charge_sum_app delay left right :
  local_round_charge_sum delay (left ++ right) ==
  local_round_charge_sum delay left + local_round_charge_sum delay right.
Proof. induction left; simpl; [ring|]. rewrite IHleft. ring. Qed.

Lemma local_round_trace_append delay before left middle right after :
  local_round_trace delay before left middle ->
  local_round_trace delay middle right after ->
  local_round_trace delay before (left ++ right) after.
Proof.
  intros Hleft Hright. induction Hleft; simpl; auto.
  eapply local_round_trace_cons; eauto.
Qed.

Theorem local_round_sequential_charge delay before left middle right after :
  local_round_trace delay before left middle ->
  local_round_trace delay middle right after ->
  after - before <= local_round_charge_sum delay left +
                    local_round_charge_sum delay right.
Proof.
  intros Hleft Hright.
  pose proof (local_round_charge_telescoping Hleft).
  pose proof (local_round_charge_telescoping Hright). lra.
Qed.

Theorem local_round_execution_bound delay before labels after bound :
  local_round_trace delay before labels after ->
  local_round_charge_sum delay labels <= bound -> after - before <= bound.
Proof.
  intros Htrace Hbound. pose proof (local_round_charge_telescoping Htrace). lra.
Qed.

(* A bound on departures which happen to exist does NOT imply progress.
   This contract additionally requires a bounded departure witness whenever
   a request is pending.  Request identities are arbitrary and stable; the
   pending and departure predicates belong to an independent service model.
   No completed history or future finish is supplied as a request input. *)
Section IndependentService.
  Context {Request : Type}.
  Variable pending : Request -> Q -> Prop.
  Variable departure : Request -> Q -> Q -> Prop.

  Definition local_existing_departures_bounded delay : Prop :=
    forall request arrival finish,
      pending request arrival -> departure request arrival finish ->
      arrival <= finish /\ finish <= arrival + delay.

  Definition local_pending_service delay : Prop :=
    0 <= delay /\
    local_existing_departures_bounded delay /\
    forall request arrival, pending request arrival ->
      exists finish, departure request arrival finish.

  Theorem local_pending_service_completion delay request arrival :
    local_pending_service delay -> pending request arrival ->
    exists finish, departure request arrival finish /\
      arrival <= finish /\ finish <= arrival + delay.
  Proof.
    intros [_ [Hbounds Hprogress]] Hpending.
    destruct (Hprogress request arrival Hpending) as [finish Hdeparture].
    exists finish. split; [exact Hdeparture|].
    eapply Hbounds; eauto.
  Qed.

  Theorem local_pending_service_completed_round delay request arrival :
    local_pending_service delay -> pending request arrival ->
    exists finish, departure request arrival finish /\
      local_round_step delay arrival LocalCacheMiss (Qmax (arrival + 1) finish).
  Proof.
    intros Hservice Hpending.
    destruct (local_pending_service_completion Hservice Hpending)
      as [finish [Hdeparture [Harrival Hfinish]]].
    exists finish. split; [exact Hdeparture|]. constructor; assumption.
  Qed.
End IndependentService.

Print Assumptions local_round_clock_contains.
Print Assumptions local_round_charge_telescoping.
Print Assumptions local_round_execution_bound.
Print Assumptions local_pending_service_completed_round.
