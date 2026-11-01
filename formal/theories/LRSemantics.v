(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Operational LR service fragment, independent of certificate plumbing.

   A state retains the actual blocking-round clock and the virtual busy-period
   prefix accumulated so far.  Requests extend that prefix.  The service
   function belongs to the WHOLE owning busy period, while the work threshold
   belongs to this prefix.  The supplied completion implication expresses
   prefix/FIFO ownership; LRHistory proves it for ordered finite histories.
   These are service/ownership premises, never an assumed finish <= Phi.
   Local witnesses can overapproximate coherent complete server histories;
   equivalence to one common service trace is not claimed by this state type.

   An idle round advances the clock and preserves service history.  A request
   round advances to max(old_clock+1, actual_finish).  The transition records
   an existing finish; this module does not infer termination from finite
   histories.  LRCompletion supplies a separate pending-service existence
   theorem, whose operational premises still require an adapter.

   The derived clock/envelope observation is the interface to abstract
   interpretation.  No pipeline, cache or source-program correspondence is
   asserted here, and no bound on each individual response is assumed. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRArithmetic LRService.
Import ListNotations.
Local Open Scope Q_scope.

Record lr_service_state := {
  lr_service_clock : Q;
  lr_service_block : lr_busy_block
}.
Inductive lr_service_event :=
| LRServiceIdle
| LRServiceRequest (size : Q).

Definition lr_service_envelope theta rho state :=
  lr_busy_deadline theta rho (lr_service_block state).
Definition lr_service_work_nonnegative state :=
  0 <= lr_busy_work (lr_service_block state).

Inductive lr_service_step theta rho :
    lr_service_event -> lr_service_state -> lr_service_state -> Prop :=
| lr_service_idle_step before :
    lr_service_step theta rho LRServiceIdle before
      {| lr_service_clock := lr_service_clock before + 1;
         lr_service_block := lr_service_block before |}
| lr_service_request_step before size finish lastFinish served :
    0 <= size -> lr_service_work_nonnegative before ->
    finish <= lastFinish ->
    lr_server_service theta rho
      (lr_busy_base (lr_busy_extend rho (lr_service_block before)
                        (lr_service_clock before) size)) lastFinish served ->
    lr_completion_semantics
      (lr_busy_work (lr_busy_extend rho (lr_service_block before)
                        (lr_service_clock before) size)) served finish ->
    lr_service_step theta rho (LRServiceRequest size) before
      {| lr_service_clock := Qmax (lr_service_clock before + 1) finish;
         lr_service_block := lr_busy_extend rho (lr_service_block before)
                               (lr_service_clock before) size |}.

(* The empty-history sentinel has deadline zero.  For theta>0 the first
   nonnegative arrival starts a fresh busy period.  At theta=0 the arithmetic
   extension is equivalent because the sentinel has zero accumulated work. *)
Definition lr_service_initial theta : lr_service_state :=
  {| lr_service_clock := 0;
     lr_service_block := {| lr_busy_base := -theta; lr_busy_work := 0 |} |}.

Definition lr_event_clock theta rho event actual_upper envelope_upper :=
  match event with
  | LRServiceIdle => actual_upper + 1
  | LRServiceRequest size =>
      Qmax (actual_upper + 1) (lr_finish theta rho actual_upper envelope_upper size)
  end.
Definition lr_event_envelope theta rho event actual_upper envelope_upper :=
  match event with
  | LRServiceIdle => envelope_upper
  | LRServiceRequest size => lr_finish theta rho actual_upper envelope_upper size
  end.

Theorem lr_service_initial_observation theta rho :
  lr_service_clock (lr_service_initial theta) == 0 /\
  lr_service_envelope theta rho (lr_service_initial theta) == 0.
Proof.
  split; [reflexivity|].
  unfold lr_service_envelope, lr_service_initial, lr_busy_deadline, lr_busy_end, Qdiv.
  simpl. ring.
Qed.
Theorem lr_service_initial_work_nonnegative theta :
  lr_service_work_nonnegative (lr_service_initial theta).
Proof. unfold lr_service_work_nonnegative, lr_service_initial; simpl. apply Qle_refl. Qed.

Theorem lr_service_step_preserves_work theta rho event before after :
  lr_service_step theta rho event before after ->
  lr_service_work_nonnegative before -> lr_service_work_nonnegative after.
Proof.
  intros Hstep Hwork. inversion Hstep; subst; unfold lr_service_work_nonnegative in *; simpl in *.
  - exact Hwork.
  - apply lr_busy_extend_nonnegative; assumption.
Qed.
Theorem lr_service_step_clock_advances theta rho event before after :
  lr_service_step theta rho event before after ->
  lr_service_clock before + 1 <= lr_service_clock after.
Proof.
  intros Hstep. inversion Hstep; subst; simpl; [apply Qle_refl|apply Q.le_max_l].
Qed.
Theorem lr_service_step_envelope_exact theta rho event before after :
  lr_service_step theta rho event before after ->
  lr_service_envelope theta rho after ==
    lr_event_envelope theta rho event (lr_service_clock before)
      (lr_service_envelope theta rho before).
Proof.
  intros Hstep. inversion Hstep; subst; simpl; [reflexivity|].
  unfold lr_service_envelope; simpl. apply lr_busy_extend_deadline.
Qed.

Theorem lr_service_step_observation theta rho event before after A V :
  0 <= theta -> 0 < rho ->
  lr_service_step theta rho event before after ->
  lr_service_clock before <= A -> lr_service_envelope theta rho before <= V ->
  lr_service_clock after <= lr_event_clock theta rho event A V /\
  lr_service_envelope theta rho after <= lr_event_envelope theta rho event A V.
Proof.
  intros Htheta Hr Hstep Ha Hv. inversion Hstep; subst; simpl.
  - split; [lra|exact Hv].
  - assert (Hfinish : finish <=
        lr_finish theta rho (lr_service_clock before)
          (lr_service_envelope theta rho before) size).
    { unfold lr_service_envelope.
      eapply (lr_server_implies_recurrence theta rho (lr_service_block before)
        (lr_service_clock before) size lastFinish served finish); eauto. }
    assert (Henvelope :
      lr_finish theta rho (lr_service_clock before) (lr_service_envelope theta rho before) size <=
      lr_finish theta rho A V size).
    { apply lr_finish_monotone; [exact Hr|exact Ha|exact Hv|apply Qle_refl]. }
    split.
    + apply Q.max_le_compat; [lra|]. eapply Qle_trans; eauto.
    + unfold lr_service_envelope; simpl. rewrite lr_busy_extend_deadline. exact Henvelope.
Qed.

Theorem lr_event_observation_monotone theta rho event A A' V V' :
  0 < rho -> A <= A' -> V <= V' ->
  lr_event_clock theta rho event A V <= lr_event_clock theta rho event A' V' /\
  lr_event_envelope theta rho event A V <= lr_event_envelope theta rho event A' V'.
Proof.
  intros Hr HA HV. destruct event; simpl; [split; lra|].
  assert (Hphi : lr_finish theta rho A V size <= lr_finish theta rho A' V' size)
    by (apply lr_finish_monotone; [exact Hr|exact HA|exact HV|apply Qle_refl]).
  split; [apply Q.max_le_compat; [lra|exact Hphi]|exact Hphi].
Qed.

Inductive lr_service_run theta rho :
    list lr_service_event -> lr_service_state -> lr_service_state -> Prop :=
| lr_service_run_empty state : lr_service_run theta rho [] state state
| lr_service_run_cons event events before middle after :
    lr_service_step theta rho event before middle ->
    lr_service_run theta rho events middle after ->
    lr_service_run theta rho (event :: events) before after.

Fixpoint lr_observation_run theta rho events A V : Q * Q :=
  match events with
  | [] => (A,V)
  | event :: rest => lr_observation_run theta rho rest
      (lr_event_clock theta rho event A V) (lr_event_envelope theta rho event A V)
  end.

Theorem lr_service_run_preserves_work theta rho events before after :
  lr_service_run theta rho events before after ->
  lr_service_work_nonnegative before -> lr_service_work_nonnegative after.
Proof.
  intros Hrun. induction Hrun; intros Hwork; [exact Hwork|].
  apply IHHrun. eapply lr_service_step_preserves_work; eauto.
Qed.
Theorem lr_service_run_observation theta rho events before after A V :
  0 <= theta -> 0 < rho -> lr_service_run theta rho events before after ->
  lr_service_clock before <= A -> lr_service_envelope theta rho before <= V ->
  lr_service_clock after <= fst (lr_observation_run theta rho events A V) /\
  lr_service_envelope theta rho after <= snd (lr_observation_run theta rho events A V).
Proof.
  intros Htheta Hr Hrun. revert A V. induction Hrun; intros A V Ha Hv; simpl.
  - split; assumption.
  - destruct (lr_service_step_observation theta rho event before middle A V
      Htheta Hr H Ha Hv) as [Hclock Henvelope].
    apply IHHrun; assumption.
Qed.
Theorem lr_service_initial_run_observation theta rho events after :
  0 <= theta -> 0 < rho ->
  lr_service_run theta rho events (lr_service_initial theta) after ->
  lr_service_clock after <= fst (lr_observation_run theta rho events 0 0) /\
  lr_service_envelope theta rho after <= snd (lr_observation_run theta rho events 0 0).
Proof.
  intros Htheta Hr Hrun. eapply lr_service_run_observation; eauto.
  - simpl. apply Qle_refl.
  - rewrite (proj2 (lr_service_initial_observation theta rho)). apply Qle_refl.
Qed.

Print Assumptions lr_service_step_observation.
Print Assumptions lr_service_initial_run_observation.
Print Assumptions lr_service_step_envelope_exact.
