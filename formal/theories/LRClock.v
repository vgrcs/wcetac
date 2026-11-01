(* SPDX-License-Identifier: BSD-3-Clause
   Joint induction on actual round time and the actual stream's LR envelope.
   This does NOT assert that each actual response is bounded by [charge].
   Pipeline/cache correspondence must separately justify the abstract miss
   and retirement counts used when applying this theorem. *)
From Stdlib Require Import QArith Qminmax ZArith Lqa List.
From WcetProof Require Import LRArithmetic LRService.
Local Open Scope Q_scope.

Record lr_clock_state := {
  lr_actual_clock : Q;
  lr_actual_envelope : Q;
  lr_charged_clock : Q
}.

Definition lr_joint_bound state :=
  lr_actual_clock state <= lr_charged_clock state /\
  lr_actual_envelope state <= lr_charged_clock state.

Inductive lr_round theta rho upperSize charge :
    lr_clock_state -> lr_clock_state -> Prop :=
| lr_round_idle state :
    lr_round theta rho upperSize charge state
      {| lr_actual_clock := lr_actual_clock state + 1;
         lr_actual_envelope := lr_actual_envelope state;
         lr_charged_clock := lr_charged_clock state + 1 |}
| lr_round_miss state size finish :
    0 <= size -> size <= upperSize ->
    finish <= lr_finish theta rho (lr_actual_clock state)
                                 (lr_actual_envelope state) size ->
    lr_round theta rho upperSize charge state
      {| lr_actual_clock := Qmax (lr_actual_clock state + 1) finish;
         lr_actual_envelope := lr_finish theta rho (lr_actual_clock state)
                                               (lr_actual_envelope state) size;
         lr_charged_clock := lr_charged_clock state + charge |}.

Theorem lr_round_preserves_joint_bound theta rho upperSize charge before after :
  0 <= theta -> 0 < rho -> 1 <= charge ->
  theta + upperSize / rho <= charge ->
  lr_round theta rho upperSize charge before after ->
  lr_joint_bound before -> lr_joint_bound after.
Proof.
  intros Ht Hr Hd Hcap Hstep [Ha Hv]. inversion Hstep; subst;
    unfold lr_joint_bound; simpl in *.
  - split; lra.
  - assert (He : lr_finish theta rho (lr_actual_clock before)
                           (lr_actual_envelope before) size <=
                  lr_charged_clock before + charge).
    { eapply lr_finish_bounded; eauto. }
    split; [apply lr_qmax_upper; lra|exact He].
Qed.

(* Compose the service lower-bound theorem with the numerical round rule.
   The bound on the actual finish is proved here, not a separate premise. *)
Theorem lr_service_round_preserves_joint_bound theta rho upperSize charge
    before block size lastFinish served finish :
  0 <= theta -> 0 < rho -> 1 <= charge ->
  theta + upperSize / rho <= charge ->
  0 <= lr_busy_work block -> 0 <= size -> size <= upperSize ->
  lr_busy_deadline theta rho block <= lr_actual_envelope before ->
  finish <= lastFinish ->
  lr_server_service theta rho
    (lr_busy_base (lr_busy_extend rho block (lr_actual_clock before) size))
    lastFinish served ->
  lr_completion_semantics
    (lr_busy_work (lr_busy_extend rho block (lr_actual_clock before) size))
    served finish ->
  lr_joint_bound before ->
  lr_joint_bound
    {| lr_actual_clock := Qmax (lr_actual_clock before + 1) finish;
       lr_actual_envelope := lr_finish theta rho (lr_actual_clock before)
                                             (lr_actual_envelope before) size;
       lr_charged_clock := lr_charged_clock before + charge |}.
Proof.
  intros Ht Hr Hd Hcap Hw Hs Hsize Henv Hlast Hservice Hcomplete Hbound.
  eapply (lr_round_preserves_joint_bound theta rho upperSize charge before).
  - exact Ht.
  - exact Hr.
  - exact Hd.
  - exact Hcap.
  - apply lr_round_miss; [exact Hs|exact Hsize|].
    eapply Qle_trans.
    + eapply (lr_server_implies_recurrence theta rho block
                (lr_actual_clock before) size lastFinish served finish); eauto.
    + eapply lr_finish_monotone; eauto; apply Qle_refl.
  - exact Hbound.
Qed.

Inductive lr_rounds theta rho upperSize charge :
    lr_clock_state -> lr_clock_state -> Prop :=
| lr_rounds_nil state : lr_rounds theta rho upperSize charge state state
| lr_rounds_cons before middle after :
    lr_round theta rho upperSize charge before middle ->
    lr_rounds theta rho upperSize charge middle after ->
    lr_rounds theta rho upperSize charge before after.

Theorem lr_rounds_preserve_joint_bound theta rho upperSize charge before after :
  0 <= theta -> 0 < rho -> 1 <= charge ->
  theta + upperSize / rho <= charge ->
  lr_rounds theta rho upperSize charge before after ->
  lr_joint_bound before -> lr_joint_bound after.
Proof.
  intros Ht Hr Hd Hcap Hsteps. induction Hsteps; intros Hbound.
  - exact Hbound.
  - apply IHHsteps. eapply lr_round_preserves_joint_bound; eauto.
Qed.

Definition lr_zero_clock : lr_clock_state :=
  {| lr_actual_clock := 0; lr_actual_envelope := 0; lr_charged_clock := 0 |}.

Theorem lr_rounded_execution_bound theta rho upperSize after :
  0 <= theta -> 0 < rho ->
  lr_rounds theta rho upperSize (inject_Z (lr_ceiling theta rho upperSize))
    lr_zero_clock after ->
  lr_actual_clock after <= lr_charged_clock after /\
  lr_actual_envelope after <= lr_charged_clock after.
Proof.
  intros Ht Hr Hsteps. eapply lr_rounds_preserve_joint_bound; eauto.
  - apply lr_ceiling_at_least_one.
  - apply lr_ceiling_outward.
  - unfold lr_joint_bound, lr_zero_clock. simpl. split; apply Qle_refl.
Qed.

Definition lr_translate_clock delta state : lr_clock_state :=
  {| lr_actual_clock := lr_actual_clock state + delta;
     lr_actual_envelope := lr_actual_envelope state + delta;
     lr_charged_clock := lr_charged_clock state + delta |}.

Theorem lr_translation_preserves_bound delta state :
  lr_joint_bound (lr_translate_clock delta state) <-> lr_joint_bound state.
Proof. unfold lr_joint_bound, lr_translate_clock. simpl. split; intros [H1 H2]; split; lra. Qed.

(* Explicit observation counts establish the elapsed-time formula used at
   corresponding retirement boundaries. These proof counters are unrelated
   to the certificate's CFG traversal counters. *)
Definition lr_natQ (n : nat) := inject_Z (Z.of_nat n).

Lemma lr_natQ_successor n : lr_natQ (S n) == lr_natQ n + 1.
Proof.
  unfold lr_natQ. rewrite Nat2Z.inj_succ, <- Z.add_1_r, inject_Z_plus.
  reflexivity.
Qed.

Inductive lr_counted_rounds theta rho upperSize charge :
    lr_clock_state -> lr_clock_state -> nat -> nat -> Prop :=
| lr_counted_nil state :
    lr_counted_rounds theta rho upperSize charge state state 0 0
| lr_counted_idle before after rounds misses :
    lr_counted_rounds theta rho upperSize charge
      {| lr_actual_clock := lr_actual_clock before + 1;
         lr_actual_envelope := lr_actual_envelope before;
         lr_charged_clock := lr_charged_clock before + 1 |}
      after rounds misses ->
    lr_counted_rounds theta rho upperSize charge before after (S rounds) misses
| lr_counted_miss before after rounds misses size finish :
    0 <= size -> size <= upperSize ->
    finish <= lr_finish theta rho (lr_actual_clock before)
                                 (lr_actual_envelope before) size ->
    lr_counted_rounds theta rho upperSize charge
      {| lr_actual_clock := Qmax (lr_actual_clock before + 1) finish;
         lr_actual_envelope := lr_finish theta rho (lr_actual_clock before)
                                               (lr_actual_envelope before) size;
         lr_charged_clock := lr_charged_clock before + charge |}
      after rounds misses ->
    lr_counted_rounds theta rho upperSize charge before after (S rounds) (S misses).

Theorem lr_counted_rounds_erase theta rho upperSize charge before after rounds misses :
  lr_counted_rounds theta rho upperSize charge before after rounds misses ->
  lr_rounds theta rho upperSize charge before after.
Proof.
  intros H. induction H.
  - apply lr_rounds_nil.
  - eapply lr_rounds_cons; [apply lr_round_idle|exact IHlr_counted_rounds].
  - eapply lr_rounds_cons; [eapply lr_round_miss; eauto|exact IHlr_counted_rounds].
Qed.

Theorem lr_counted_clock_exact theta rho upperSize charge before after rounds misses :
  lr_counted_rounds theta rho upperSize charge before after rounds misses ->
  lr_charged_clock after == lr_charged_clock before + lr_natQ rounds +
                           (charge - 1) * lr_natQ misses.
Proof.
  intros H. induction H.
  - unfold lr_natQ. simpl. ring.
  - simpl in IHlr_counted_rounds.
    rewrite IHlr_counted_rounds, lr_natQ_successor. ring.
  - simpl in IHlr_counted_rounds.
    rewrite IHlr_counted_rounds, !lr_natQ_successor. ring.
Qed.

Theorem lr_counted_actual_time_bound theta rho upperSize charge before after rounds misses :
  0 <= theta -> 0 < rho -> 1 <= charge ->
  theta + upperSize / rho <= charge ->
  lr_joint_bound before ->
  lr_counted_rounds theta rho upperSize charge before after rounds misses ->
  lr_actual_clock after <= lr_charged_clock before + lr_natQ rounds +
                            (charge - 1) * lr_natQ misses.
Proof.
  intros Ht Hr Hd Hcap Hinitial Hsteps.
  rewrite <- (lr_counted_clock_exact _ _ _ _ _ _ _ _ Hsteps).
  pose proof (lr_rounds_preserve_joint_bound theta rho upperSize charge before after
    Ht Hr Hd Hcap (lr_counted_rounds_erase _ _ _ _ _ _ _ _ Hsteps) Hinitial)
    as [Hactual Henvelope].
  exact Hactual.
Qed.

(* Joining collecting alternatives retains a witness; selecting only the
   largest elapsed clock does not establish this existential property. *)
Theorem lr_collecting_union_preserves_coverage
    {Concrete Abstract : Type} (covers : Abstract -> Concrete -> Prop)
    (left right : Abstract -> Prop) concrete :
  (exists a, left a /\ covers a concrete) ->
  exists a, (left a \/ right a) /\ covers a concrete.
Proof. intros [a [Ha Hc]]. exists a. auto. Qed.

(* The response-bound counterexample from the written argument. *)
Example lr_first_early_finish : 1 <= lr_finish 1 (1#2) 0 0 1.
Proof. vm_compute. discriminate. Qed.
Example lr_second_response_exceeds_charge :
  lr_finish 1 (1#2) 1 (lr_finish 1 (1#2) 0 0 1) 1 - 1 >
  inject_Z (lr_ceiling 1 (1#2) 1).
Proof. vm_compute. reflexivity. Qed.
