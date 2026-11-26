(* SPDX-License-Identifier: BSD-3-Clause
   Single-client blocking fetch resource. The queue has capacity one. Processing
   is one timed transition of fixed rational duration, not an externally supplied
   completion relation. No arbitration, fairness or physical device is modeled. *)
From Stdlib Require Import QArith Lqa Lia.
From WcetProof Require Import LocalRoundTiming.
Local Open Scope Q_scope.

Inductive blocking_state :=
| BlockingIdle (clock:Q)
| BlockingQueued (request:nat) (arrival:Q)
| BlockingReady (request:nat) (arrival finish:Q).
Inductive blocking_event :=
| BlockingSubmit (request:nat) (arrival:Q)
| BlockingProcess
| BlockingDepart (request:nat) (arrival finish:Q).

Inductive blocking_step (delay:Q) : blocking_state -> blocking_event -> blocking_state -> Prop :=
| blocking_submit request arrival :
    blocking_step delay (BlockingIdle arrival) (BlockingSubmit request arrival)
      (BlockingQueued request arrival)
| blocking_process request arrival : 0 <= delay ->
    blocking_step delay (BlockingQueued request arrival) BlockingProcess
      (BlockingReady request arrival (arrival+delay))
| blocking_depart request arrival finish :
    blocking_step delay (BlockingReady request arrival finish)
      (BlockingDepart request arrival finish) (BlockingIdle finish).

Definition blocking_completion delay request arrival finish :=
 exists queued ready,
 blocking_step delay (BlockingIdle arrival) (BlockingSubmit request arrival) queued /\
 blocking_step delay queued BlockingProcess ready /\
 blocking_step delay ready (BlockingDepart request arrival finish) (BlockingIdle finish).

Theorem blocking_completion_exact delay request arrival finish :
 blocking_completion delay request arrival finish -> finish = arrival+delay.
Proof.
 intros [queued [ready [Ha [Hp Hd]]]].
 inversion Ha; subst. inversion Hp; subst. inversion Hd; subst. reflexivity.
Qed.
Theorem blocking_completion_exists delay request arrival :
 0 <= delay -> exists finish, blocking_completion delay request arrival finish.
Proof.
 intro H. exists (arrival+delay), (BlockingQueued request arrival),
 (BlockingReady request arrival (arrival+delay)). repeat split; constructor; assumption.
Qed.

Definition blocking_rank state : nat :=
 match state with BlockingIdle _=>0 | BlockingQueued _ _=>2 | BlockingReady _ _ _=>1 end.
Theorem blocking_internal_decreases delay before event after :
 blocking_step delay before event after ->
 (forall request arrival,event<>BlockingSubmit request arrival) ->
 (blocking_rank after < blocking_rank before)%nat.
Proof. intros H Hinternal; inversion H; subst; simpl; try lia.
 exfalso; exact (Hinternal request arrival eq_refl). Qed.
Theorem blocking_pending_progress delay state :
 0 <= delay -> (0 < blocking_rank state)%nat ->
 exists event after,blocking_step delay state event after /\
 (blocking_rank after < blocking_rank state)%nat.
Proof.
 intros Hd Hr. destruct state; simpl in Hr; try lia.
 - exists BlockingProcess, (BlockingReady request arrival (arrival+delay)); split; [constructor; exact Hd|simpl; lia].
 - exists (BlockingDepart request arrival finish), (BlockingIdle finish); split; [constructor|simpl; lia].
Qed.
Theorem blocking_no_submit_while_pending delay state request arrival after :
 (0 < blocking_rank state)%nat ->
 ~blocking_step delay state (BlockingSubmit request arrival) after.
Proof. intros Hr H; inversion H; subst; simpl in Hr; lia. Qed.

(* Each use starts from an idle server. A CFG adapter must additionally show
   that successive uses start only after the previous transaction completes. *)
Theorem blocking_pending_service (pending:nat -> Q -> Prop) delay :
 0 <= delay -> local_pending_service pending (blocking_completion delay) delay.
Proof.
 intro Hd. split; [exact Hd|]. split.
 - intros request arrival finish Hp Hfinish.
   pose proof (blocking_completion_exact _ _ _ _ Hfinish); subst; split; lra.
 - intros request arrival Hp. apply blocking_completion_exists; exact Hd.
Qed.

Print Assumptions blocking_pending_service.
Print Assumptions blocking_pending_progress.

(* Idle time may pass between transactions; there is no waiting transition for
   a pending job. Thus a maximal pending evolution must process and publish. *)
Inductive blocking_evolution delay : blocking_state -> blocking_state -> Prop :=
| BlockingEvolutionRefl state : blocking_evolution delay state state
| BlockingEvolutionWait clock later after : clock<=later ->
    blocking_evolution delay (BlockingIdle later) after ->
    blocking_evolution delay (BlockingIdle clock) after
| BlockingEvolutionStep before event middle after :
    blocking_step delay before event middle -> blocking_evolution delay middle after ->
    blocking_evolution delay before after.
Lemma blocking_evolution_append delay before middle after :
 blocking_evolution delay before middle -> blocking_evolution delay middle after ->
 blocking_evolution delay before after.
Proof. intros H; induction H; intro Hrest; [exact Hrest|eapply BlockingEvolutionWait|eapply BlockingEvolutionStep]; eauto. Qed.
Lemma blocking_completion_evolution delay request arrival finish :
 blocking_completion delay request arrival finish ->
 blocking_evolution delay (BlockingIdle arrival) (BlockingIdle finish).
Proof.
 intros [queued [ready [Ha [Hp Hd]]]].
 eapply BlockingEvolutionStep; [exact Ha|].
 eapply BlockingEvolutionStep; [exact Hp|].
 eapply BlockingEvolutionStep; [exact Hd|constructor].
Qed.
