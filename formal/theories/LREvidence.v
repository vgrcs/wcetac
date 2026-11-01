(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   A checker for explicitly supplied LOCAL LR envelope obligations.

   The caller supplies independent latency/rate and local input bounds.  The
   certificate supplies only output upper envelopes.  Every paired row is
   checked once using exact rationals, and unequal lengths are invalid.
   No execution history is generated, unfolded, searched or optimized here.
   Connecting these obligations to program transitions is a separate task.

   Absolute or relatively translated clocks are allowed.  Nonnegative latency,
   positive rate and nonnegative size are checked; no nonnegative-clock test
   prevents a common change of time origin.  Supplied envelopes may be nonleast.
   The service and completion adapters below retain their explicit operational
   premises.  Neither table acceptance nor an envelope chain alone proves
   termination or bounds every individual actual response by a fixed charge. *)
From Stdlib Require Import QArith Qminmax List Arith Lia Lqa Bool.
From WcetProof Require Import LRArithmetic LRService LRCompletion.
Import ListNotations.
Local Open Scope Q_scope.

Record lr_local_input := {
  lr_arrival_upper : Q;
  lr_previous_upper : Q;
  lr_size_upper : Q
}.
Definition lr_local_finish theta rho (input : lr_local_input) : Q :=
  lr_finish theta rho (lr_arrival_upper input) (lr_previous_upper input) (lr_size_upper input).
Definition lr_local_valid theta rho input upper : bool :=
  Qle_bool 0 (lr_size_upper input) && Qle_bool (lr_local_finish theta rho input) upper.
Definition check_lr_obligation theta rho input upper : bool :=
  lr_contract_valid theta rho && lr_local_valid theta rho input upper.

Theorem lr_local_valid_spec theta rho input upper :
  lr_local_valid theta rho input upper = true <->
  0 <= lr_size_upper input /\ lr_local_finish theta rho input <= upper.
Proof. unfold lr_local_valid. rewrite andb_true_iff, !Qle_bool_iff. reflexivity. Qed.
Theorem check_lr_obligation_spec theta rho input upper :
  check_lr_obligation theta rho input upper = true <->
  0 <= theta /\ 0 < rho /\ 0 <= lr_size_upper input /\
  lr_local_finish theta rho input <= upper.
Proof.
  unfold check_lr_obligation. rewrite andb_true_iff, lr_contract_valid_spec, lr_local_valid_spec.
  tauto.
Qed.

(* Work counts actual visits of paired rows, including invalid rows.  The
   recursion inspects all explicit pairs; a shape mismatch is unsuccessful. *)
Fixpoint lr_evidence_rows_with_work theta rho (inputs : list lr_local_input)
    (uppers : list Q) : bool * nat :=
  match inputs, uppers with
  | [], [] => (true, 0%nat)
  | input :: rest, upper :: bounds =>
      let '(valid, visits) := lr_evidence_rows_with_work theta rho rest bounds in
      (lr_local_valid theta rho input upper && valid, S visits)
  | _, _ => (false, 0%nat)
  end.
Definition check_lr_evidence_with_work theta rho inputs uppers : bool * nat :=
  if lr_contract_valid theta rho
  then lr_evidence_rows_with_work theta rho inputs uppers else (false, 0%nat).
Definition check_lr_evidence theta rho inputs uppers : bool :=
  fst (check_lr_evidence_with_work theta rho inputs uppers).

Theorem lr_evidence_rows_spec theta rho inputs uppers :
  fst (lr_evidence_rows_with_work theta rho inputs uppers) = true <->
  Forall2 (fun input upper =>
    0 <= lr_size_upper input /\ lr_local_finish theta rho input <= upper) inputs uppers.
Proof.
  revert uppers. induction inputs as [|input rest IH]; intros [|upper bounds]; simpl.
  - split; [intros _; constructor|reflexivity].
  - split; [discriminate|intros H; inversion H].
  - split; [discriminate|intros H; inversion H].
  - destruct (lr_evidence_rows_with_work theta rho rest bounds) as [valid visits] eqn:Hrest.
    simpl. rewrite andb_true_iff, lr_local_valid_spec.
    specialize (IH bounds). rewrite Hrest in IH. simpl in IH. rewrite IH.
    split; [intros [Hhead Htail]; constructor; assumption|].
    intros H; inversion H; subst; auto.
Qed.
Theorem check_lr_evidence_spec theta rho inputs uppers :
  check_lr_evidence theta rho inputs uppers = true <->
  0 <= theta /\ 0 < rho /\
  Forall2 (fun input upper =>
    0 <= lr_size_upper input /\ lr_local_finish theta rho input <= upper) inputs uppers.
Proof.
  unfold check_lr_evidence, check_lr_evidence_with_work.
  destruct (lr_contract_valid theta rho) eqn:Hmodel.
  - apply lr_contract_valid_spec in Hmodel. rewrite lr_evidence_rows_spec. tauto.
  - split; [discriminate|]. intros [Ht [Hr _]].
    assert (lr_contract_valid theta rho = true) by (apply lr_contract_valid_spec; auto).
    congruence.
Qed.
Theorem lr_evidence_shape theta rho inputs uppers :
  check_lr_evidence theta rho inputs uppers = true -> List.length inputs = List.length uppers.
Proof.
  rewrite check_lr_evidence_spec. intros [_ [_ H]]. induction H; simpl; congruence.
Qed.
Theorem lr_evidence_rows_visits theta rho inputs uppers :
  snd (lr_evidence_rows_with_work theta rho inputs uppers) =
  Nat.min (List.length inputs) (List.length uppers).
Proof.
  revert uppers. induction inputs as [|input rest IH]; intros [|upper bounds]; simpl; try reflexivity.
  destruct (lr_evidence_rows_with_work theta rho rest bounds) as [valid visits] eqn:Hrest.
  simpl. specialize (IH bounds). rewrite Hrest in IH. simpl in IH. congruence.
Qed.
Theorem lr_evidence_visits_bound theta rho inputs uppers :
  (snd (check_lr_evidence_with_work theta rho inputs uppers) <= List.length inputs)%nat.
Proof.
  unfold check_lr_evidence_with_work. destruct (lr_contract_valid theta rho); simpl; [|lia].
  rewrite lr_evidence_rows_visits. apply Nat.le_min_l.
Qed.
Theorem lr_evidence_accepted_visits theta rho inputs uppers :
  check_lr_evidence theta rho inputs uppers = true ->
  snd (check_lr_evidence_with_work theta rho inputs uppers) = List.length inputs.
Proof.
  intros H. pose proof (lr_evidence_shape theta rho inputs uppers H) as Hshape.
  apply check_lr_evidence_spec in H as [Ht [Hr Hrows]].
  unfold check_lr_evidence_with_work.
  assert (Hmodel : lr_contract_valid theta rho = true) by (apply lr_contract_valid_spec; auto).
  rewrite Hmodel, lr_evidence_rows_visits, Hshape, Nat.min_id. reflexivity.
Qed.

Theorem checked_lr_phi_dominates theta rho input upper arrival previous size :
  check_lr_obligation theta rho input upper = true ->
  arrival <= lr_arrival_upper input -> previous <= lr_previous_upper input ->
  size <= lr_size_upper input -> lr_finish theta rho arrival previous size <= upper.
Proof.
  rewrite check_lr_obligation_spec. intros [_ [Hr [_ Hupper]]] Ha Hp Hs.
  eapply Qle_trans; [|exact Hupper]. apply lr_finish_monotone; assumption.
Qed.
Theorem checked_lr_forward_envelope theta rho input upper :
  check_lr_obligation theta rho input upper = true ->
  lr_arrival_upper input <= upper /\ lr_previous_upper input <= upper.
Proof.
  rewrite check_lr_obligation_spec. intros [Ht [Hr [Hs Hupper]]].
  unfold lr_local_finish, lr_finish, Qdiv in Hupper.
  pose proof (Qinv_le_0_compat rho ltac:(lra)) as Hi.
  pose proof (Qmult_le_0_compat _ _ Hs Hi) as Hwork.
  pose proof (Q.le_max_l (lr_arrival_upper input + theta) (lr_previous_upper input)).
  pose proof (Q.le_max_r (lr_arrival_upper input + theta) (lr_previous_upper input)). lra.
Qed.
Theorem checked_lr_table_rows theta rho inputs uppers :
  check_lr_evidence theta rho inputs uppers = true ->
  Forall2 (fun input upper => check_lr_obligation theta rho input upper = true) inputs uppers.
Proof.
  rewrite check_lr_evidence_spec. intros [Ht [Hr Hrows]]. induction Hrows; constructor; auto.
  apply check_lr_obligation_spec. tauto.
Qed.

Theorem checked_lr_service_finish theta rho input upper block arrival size
    lastFinish served finish :
  check_lr_obligation theta rho input upper = true ->
  0 <= lr_busy_work block -> 0 <= size ->
  arrival <= lr_arrival_upper input ->
  lr_busy_deadline theta rho block <= lr_previous_upper input ->
  size <= lr_size_upper input -> finish <= lastFinish ->
  lr_server_service theta rho
    (lr_busy_base (lr_busy_extend rho block arrival size)) lastFinish served ->
  lr_completion_semantics (lr_busy_work (lr_busy_extend rho block arrival size)) served finish ->
  finish <= upper.
Proof.
  intros Hcheck Hw Hsize Ha Hp Hs Hlast Hservice Hcompletion.
  pose proof (proj1 (check_lr_obligation_spec theta rho input upper) Hcheck)
    as [Ht [Hr _]].
  eapply Qle_trans.
  - eapply (lr_server_implies_recurrence theta rho block arrival size lastFinish served finish); eauto.
  - eapply checked_lr_phi_dominates; eauto.
Qed.
Theorem checked_lr_pending_completion theta rho input upper block arrival size
    served (completed : Q -> Prop) :
  check_lr_obligation theta rho input upper = true ->
  0 <= lr_busy_work block -> 0 <= size ->
  arrival <= lr_arrival_upper input ->
  lr_busy_deadline theta rho block <= lr_previous_upper input ->
  size <= lr_size_upper input ->
  lr_pending_service theta rho (lr_busy_extend rho block arrival size) served ->
  (forall t, lr_busy_work (lr_busy_extend rho block arrival size) <= served t -> completed t) ->
  exists t, t <= upper /\ completed t.
Proof.
  intros Hcheck Hw Hsize Ha Hp Hs Hservice Hcompletion.
  pose proof (proj1 (check_lr_obligation_spec theta rho input upper) Hcheck)
    as [Ht [Hr _]].
  destruct (lr_pending_extended_completion_exists theta rho block arrival size served completed
    Ht Hr Hw Hsize Hservice Hcompletion) as [t [Htime Hdone]].
  exists t. split; [|exact Hdone]. eapply Qle_trans; [exact Htime|].
  eapply checked_lr_phi_dominates; eauto.
Qed.

Definition lr_shift_local delta (input : lr_local_input) : lr_local_input :=
  {| lr_arrival_upper := lr_arrival_upper input + delta;
     lr_previous_upper := lr_previous_upper input + delta;
     lr_size_upper := lr_size_upper input |}.
Theorem checked_lr_common_clock_translation theta rho input upper delta :
  check_lr_obligation theta rho (lr_shift_local delta input) (upper + delta) =
  check_lr_obligation theta rho input upper.
Proof.
  apply Bool.eq_true_iff_eq. rewrite !check_lr_obligation_spec.
  unfold lr_local_finish, lr_shift_local; simpl. rewrite lr_finish_translation.
  split; intros [Ht [Hr [Hs Hupper]]]; repeat split; try assumption; lra.
Qed.

(* Optional proof-only composition.  The checker consumes independent local
   obligations; it never constructs this chain or requires execution unfolding.
   This relation explicitly retains the supplied envelope at each boundary. *)
Inductive lr_envelope_chain : Q -> list lr_local_input -> list Q -> Prop :=
| lr_chain_empty initial : lr_envelope_chain initial [] []
| lr_chain_step initial input upper inputs uppers :
    lr_previous_upper input == initial ->
    lr_envelope_chain upper inputs uppers ->
    lr_envelope_chain initial (input :: inputs) (upper :: uppers).
Fixpoint lr_exact_chain_end theta rho initial inputs :=
  match inputs with
  | [] => initial
  | input :: rest => lr_exact_chain_end theta rho
      (lr_finish theta rho (lr_arrival_upper input) initial (lr_size_upper input)) rest
  end.
Fixpoint lr_supplied_chain_end initial (uppers : list Q) :=
  match uppers with [] => initial | upper :: rest => lr_supplied_chain_end upper rest end.

Theorem checked_lr_chain_dominates theta rho inputs uppers initial supplied_initial :
  check_lr_evidence theta rho inputs uppers = true ->
  lr_envelope_chain supplied_initial inputs uppers -> initial <= supplied_initial ->
  lr_exact_chain_end theta rho initial inputs <= lr_supplied_chain_end supplied_initial uppers.
Proof.
  intros Hcheck Hchain. apply checked_lr_table_rows in Hcheck.
  revert initial Hcheck. induction Hchain; intros current Hcheck Hinitial; simpl.
  - exact Hinitial.
  - inversion Hcheck; subst. apply IHHchain; [assumption|].
    eapply checked_lr_phi_dominates; [eassumption|apply Qle_refl| |apply Qle_refl].
    rewrite H. exact Hinitial.
Qed.

Print Assumptions checked_lr_phi_dominates.
Print Assumptions checked_lr_service_finish.
Print Assumptions checked_lr_pending_completion.
Print Assumptions checked_lr_chain_dominates.
Print Assumptions lr_evidence_accepted_visits.
