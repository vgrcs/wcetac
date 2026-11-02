(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Change of clock origin for LR semantics.  Historical arrivals may become
   negative in local coordinates: positivity is a condition on elapsed work
   and rate, not on the chosen clock origin.  No history is discarded.
   Rational observations use Qeq; their fraction encodings need not match. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRArithmetic LRService LRCompletion LRSemantics.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_block_equiv first second :=
  lr_busy_base first == lr_busy_base second /\
  lr_busy_work first == lr_busy_work second.
Definition lr_state_equiv first second :=
  lr_service_clock first == lr_service_clock second /\
  lr_block_equiv (lr_service_block first) (lr_service_block second).
Definition lr_block_shift delta block :=
  {| lr_busy_base := lr_busy_base block + delta;
     lr_busy_work := lr_busy_work block |}.
Definition lr_state_shift delta state :=
  {| lr_service_clock := lr_service_clock state + delta;
     lr_service_block := lr_block_shift delta (lr_service_block state) |}.
Definition lr_service_shift delta (served : Q -> Q) :=
  fun time => served (time - delta).

Theorem lr_block_shift_end rho delta block :
  lr_busy_end rho (lr_block_shift delta block) == lr_busy_end rho block + delta.
Proof. unfold lr_busy_end,lr_block_shift; simpl; ring. Qed.
Theorem lr_block_shift_deadline theta rho delta block :
  lr_busy_deadline theta rho (lr_block_shift delta block) ==
  lr_busy_deadline theta rho block + delta.
Proof. unfold lr_busy_deadline. rewrite lr_block_shift_end. ring. Qed.
Theorem lr_state_shift_envelope theta rho delta state :
  lr_service_envelope theta rho (lr_state_shift delta state) ==
  lr_service_envelope theta rho state + delta.
Proof. unfold lr_service_envelope; simpl. apply lr_block_shift_deadline. Qed.
Theorem lr_state_shift_elapsed delta before after :
  lr_service_clock (lr_state_shift delta after) -
  lr_service_clock (lr_state_shift delta before) ==
  lr_service_clock after - lr_service_clock before.
Proof. simpl; ring. Qed.
Theorem lr_state_shift_pending theta rho delta state :
  lr_service_envelope theta rho (lr_state_shift delta state) -
  lr_service_clock (lr_state_shift delta state) ==
  lr_service_envelope theta rho state - lr_service_clock state.
Proof. rewrite lr_state_shift_envelope. simpl; ring. Qed.
Theorem lr_state_shift_work delta state :
  lr_service_work_nonnegative (lr_state_shift delta state) <->
  lr_service_work_nonnegative state.
Proof. reflexivity. Qed.
Theorem lr_state_shift_inverse delta state :
  lr_state_equiv (lr_state_shift (-delta) (lr_state_shift delta state)) state.
Proof. unfold lr_state_equiv,lr_block_equiv,lr_state_shift,lr_block_shift;
  simpl; repeat split; ring. Qed.
Theorem lr_state_shift_compose first second state :
  lr_state_equiv (lr_state_shift first (lr_state_shift second state))
    (lr_state_shift (first+second) state).
Proof. unfold lr_state_equiv,lr_block_equiv,lr_state_shift,lr_block_shift;
  simpl; repeat split; ring. Qed.

Theorem lr_block_shift_extension rho delta block arrival size :
  lr_block_equiv
    (lr_busy_extend rho (lr_block_shift delta block) (arrival+delta) size)
    (lr_block_shift delta (lr_busy_extend rho block arrival size)).
Proof.
  unfold lr_busy_extend.
  destruct (Qlt_le_dec (lr_busy_end rho (lr_block_shift delta block)) (arrival+delta));
    destruct (Qlt_le_dec (lr_busy_end rho block) arrival).
  - unfold lr_block_equiv,lr_block_shift; simpl; split; reflexivity.
  - rewrite lr_block_shift_end in q. exfalso; lra.
  - rewrite lr_block_shift_end in q. exfalso; lra.
  - unfold lr_block_equiv,lr_block_shift; simpl; split; reflexivity.
Qed.

Theorem lr_server_service_shift theta rho base lastFinish served delta :
  lr_server_service theta rho base lastFinish served ->
  lr_server_service theta rho (base+delta) (lastFinish+delta)
    (lr_service_shift delta served).
Proof.
  intros H time Hbase Hlast. unfold lr_service_shift.
  specialize (H (time-delta) ltac:(lra) ltac:(lra)).
  setoid_replace (time-(base+delta)-theta) with (time-delta-base-theta) by ring.
  exact H.
Qed.
Theorem lr_completion_semantics_shift work served finish delta :
  lr_completion_semantics work served finish ->
  lr_completion_semantics work (lr_service_shift delta served) (finish+delta).
Proof. intros H time Hwork. specialize (H (time-delta) Hwork). lra. Qed.
Theorem lr_pending_service_shift theta rho block served delta :
  lr_pending_service theta rho block served ->
  lr_pending_service theta rho (lr_block_shift delta block) (lr_service_shift delta served).
Proof.
  intros H time Hbase Hpending.
  unfold lr_block_shift in *; simpl in *.
  specialize (H (time-delta) ltac:(lra) Hpending).
  unfold lr_service_shift.
  setoid_replace (time-(lr_busy_base block+delta)-theta)
    with (time-delta-lr_busy_base block-theta) by ring. exact H.
Qed.

(* Nonzero origins retain the empty-history sentinel at origin-theta. *)
Definition lr_service_at_origin theta origin := lr_state_shift origin (lr_service_initial theta).
Theorem lr_service_at_origin_observation theta rho origin :
  lr_service_clock (lr_service_at_origin theta origin) == origin /\
  lr_service_envelope theta rho (lr_service_at_origin theta origin) == origin.
Proof.
  unfold lr_service_at_origin. split; [simpl; ring|].
  rewrite lr_state_shift_envelope, (proj2 (lr_service_initial_observation theta rho)); ring.
Qed.
Theorem lr_first_finish_from_origin theta rho origin arrival size :
  0 <= theta -> origin <= arrival ->
  lr_finish theta rho arrival origin size == arrival + theta + size/rho.
Proof. intros. unfold lr_finish. rewrite Q.max_l by lra. reflexivity. Qed.

Theorem lr_event_clock_shift theta rho event actual envelope delta :
  lr_event_clock theta rho event (actual+delta) (envelope+delta) ==
  lr_event_clock theta rho event actual envelope + delta.
Proof.
  destruct event; simpl; [ring|]. rewrite lr_finish_translation.
  setoid_replace (actual+delta+1) with ((actual+1)+delta) by ring.
  apply lr_qmax_translation.
Qed.
Theorem lr_event_envelope_shift theta rho event actual envelope delta :
  lr_event_envelope theta rho event (actual+delta) (envelope+delta) ==
  lr_event_envelope theta rho event actual envelope + delta.
Proof. destruct event; simpl; [reflexivity|apply lr_finish_translation]. Qed.

Lemma lr_event_observation_equiv theta rho event first second oldFirst oldSecond :
  first == oldFirst -> second == oldSecond ->
  lr_event_clock theta rho event first second == lr_event_clock theta rho event oldFirst oldSecond /\
  lr_event_envelope theta rho event first second == lr_event_envelope theta rho event oldFirst oldSecond.
Proof.
  intros Hfirst Hsecond. destruct event; simpl; unfold lr_finish;
    rewrite Hfirst,Hsecond; split; reflexivity.
Qed.
Lemma lr_observation_run_equiv theta rho events first second oldFirst oldSecond :
  first == oldFirst -> second == oldSecond ->
  fst (lr_observation_run theta rho events first second) ==
    fst (lr_observation_run theta rho events oldFirst oldSecond) /\
  snd (lr_observation_run theta rho events first second) ==
    snd (lr_observation_run theta rho events oldFirst oldSecond).
Proof.
  revert first second oldFirst oldSecond. induction events as [|event rest IH];
    intros first second oldFirst oldSecond Hfirst Hsecond; simpl; [auto|].
  destruct (lr_event_observation_equiv theta rho event _ _ _ _ Hfirst Hsecond).
  apply IH; assumption.
Qed.
Theorem lr_observation_run_shift theta rho events actual envelope delta :
  fst (lr_observation_run theta rho events (actual+delta) (envelope+delta)) ==
    fst (lr_observation_run theta rho events actual envelope) + delta /\
  snd (lr_observation_run theta rho events (actual+delta) (envelope+delta)) ==
    snd (lr_observation_run theta rho events actual envelope) + delta.
Proof.
  revert actual envelope. induction events as [|event rest IH]; intros actual envelope;
    simpl; [split; reflexivity|].
  destruct (lr_observation_run_equiv theta rho rest
    (lr_event_clock theta rho event (actual+delta) (envelope+delta))
    (lr_event_envelope theta rho event (actual+delta) (envelope+delta))
    (lr_event_clock theta rho event actual envelope+delta)
    (lr_event_envelope theta rho event actual envelope+delta)
    (lr_event_clock_shift theta rho event actual envelope delta)
    (lr_event_envelope_shift theta rho event actual envelope delta)) as [Hclock Henvelope].
  destruct (IH (lr_event_clock theta rho event actual envelope)
    (lr_event_envelope theta rho event actual envelope)); split; lra.
Qed.

Theorem lr_normalized_run_coverage theta rho events before after actual envelope origin :
  0 <= theta -> 0 < rho -> lr_service_run theta rho events before after ->
  lr_service_clock before <= actual -> lr_service_envelope theta rho before <= envelope ->
  lr_service_clock after-origin <=
    fst (lr_observation_run theta rho events (actual-origin) (envelope-origin)) /\
  lr_service_envelope theta rho after-origin <=
    snd (lr_observation_run theta rho events (actual-origin) (envelope-origin)).
Proof.
  intros Htheta Hr Hrun Hactual Henvelope.
  destruct (lr_service_run_observation theta rho events before after actual envelope
    Htheta Hr Hrun Hactual Henvelope) as [Hclock Hbound].
  destruct (lr_observation_run_shift theta rho events actual envelope (-origin))
    as [HclockShift HenvelopeShift].
  change (lr_service_clock after-origin <=
    fst (lr_observation_run theta rho events (actual + -origin) (envelope + -origin)) /\
    lr_service_envelope theta rho after-origin <=
    snd (lr_observation_run theta rho events (actual + -origin) (envelope + -origin))).
  rewrite HclockShift,HenvelopeShift. split; lra.
Qed.

Print Assumptions lr_pending_service_shift.
Print Assumptions lr_normalized_run_coverage.
