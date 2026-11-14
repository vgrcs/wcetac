(* SPDX-License-Identifier: BSD-3-Clause
   Elapsed accounting for the existing post-selection control projection.
   Labels must be derived from operational events by the machine adapter.
   This module neither assigns an opcode cost nor proves that adapter. The
   selection/update/flush round precedes this driver and is charged separately. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import PipelineControlTasks LocalRoundTiming.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Section TimedControl.
Context {Snapshot History : Type}.
Variable advance : control_stage -> nat -> History -> nat * History.
Variable cache : Snapshot.
Variable selected : nat.
Variable delay : Q.
(* The relation is supplied by the operational projection, not a certificate.
   Keeping it explicit prevents assigning arbitrary hit/miss labels to work. *)
Variable observes : list (control_task Snapshot History) -> local_round_label -> Prop.

Inductive charged_control : list (control_task Snapshot History) -> Q ->
    list local_round_label -> list (control_task Snapshot History) -> Q -> Prop :=
| charged_control_stop slots clock :
    control_selected_done selected slots = true ->
    charged_control slots clock [] slots clock
| charged_control_round slots clock label middle labels final finish :
    control_selected_done selected slots = false ->
    control_selected_pending selected slots = true ->
    observes slots label ->
    local_round_step delay clock label middle ->
    charged_control (control_round advance cache selected slots) middle labels final finish ->
    charged_control slots clock (label :: labels) final finish.

Theorem charged_control_erases slots clock labels final finish :
  charged_control slots clock labels final finish ->
  control_driver advance cache selected slots (length labels) final.
Proof.
  intro H. induction H; simpl.
  - constructor; assumption.
  - econstructor; eauto.
Qed.

Theorem charged_control_trace slots clock labels final finish :
  charged_control slots clock labels final finish ->
  local_round_trace delay clock labels finish.
Proof. intro H. induction H.
  - apply local_round_trace_nil.
  - eapply local_round_trace_cons; eauto.
Qed.

Theorem charged_control_elapsed slots clock labels final finish :
  charged_control slots clock labels final finish ->
  finish - clock <= local_round_charge_sum delay labels.
Proof. intro H. apply local_round_charge_telescoping. eapply charged_control_trace; eauto. Qed.

Theorem charged_control_done slots clock labels final finish :
  charged_control slots clock labels final finish ->
  control_selected_done selected final = true.
Proof.
  intro H. eapply control_driver_final_done. eapply charged_control_erases; eauto.
Qed.

Theorem charged_control_no_free_pending slots clock final finish :
  control_selected_done selected slots = false ->
  ~ charged_control slots clock [] final finish.
Proof. intros H E. inversion E; congruence. Qed.

(* A timed realization needs progress for each observed operational round;
   a bound on already completed rounds alone cannot supply this premise. *)
Theorem charged_control_realize slots rounds final :
  (forall slots clock,
    control_selected_done selected slots = false ->
    control_selected_pending selected slots = true ->
    exists label middle, observes slots label /\ local_round_step delay clock label middle) ->
  control_driver advance cache selected slots rounds final ->
  forall clock, exists labels finish,
    charged_control slots clock labels final finish /\ length labels = rounds.
Proof.
  intros Hprogress Hrun. induction Hrun; intro clock.
  - exists [], clock. split; [constructor; assumption|reflexivity].
  - destruct (Hprogress slots clock H H0) as [label [middle [Hobs Hstep]]].
    destruct (IHHrun middle) as [labels [finish [Htail Hlength]]].
    exists (label :: labels), finish. split.
    + econstructor; eauto.
    + simpl. now rewrite Hlength.
Qed.

Theorem charged_control_selection_composition entry selection clock slots labels final finish :
  local_round_trace delay entry selection clock ->
  charged_control slots clock labels final finish ->
  finish - entry <= local_round_charge_sum delay selection + local_round_charge_sum delay labels.
Proof.
  intros Hselection Hrun. eapply local_round_sequential_charge; eauto using charged_control_trace.
Qed.
End TimedControl.
