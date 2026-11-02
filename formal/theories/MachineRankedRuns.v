(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.

   A constructive, state-level termination adapter. A rank bounds completed
   transitions, not calls which return no transition while awaiting service.
   Progress is an explicit local obligation and is not inferred from rank
   decrease or from invariant stabilization. No choice principle is used. *)
From Stdlib Require Import List Arith Lia.
Import ListNotations.

Section RankedRuns.
  Context {State Event : Type}.
  Variable step : State -> Event -> State -> Prop.

  Inductive machine_ranked_path : State -> list Event -> State -> Prop :=
  | MachineRankedRefl state : machine_ranked_path state [] state
  | MachineRankedStep before event middle events after :
      step before event middle ->
      machine_ranked_path middle events after ->
      machine_ranked_path before (event :: events) after.

  Definition machine_ranked_maximal state :=
    forall event after, ~ step state event after.

  Lemma machine_ranked_path_append before first middle second after :
    machine_ranked_path before first middle ->
    machine_ranked_path middle second after ->
    machine_ranked_path before (first ++ second) after.
  Proof.
    intros Hfirst Hsecond. induction Hfirst; simpl; [exact Hsecond|].
    econstructor; eauto.
  Qed.

  Lemma machine_ranked_path_snoc before events middle event after :
    machine_ranked_path before events middle -> step middle event after ->
    machine_ranked_path before (events ++ [event]) after.
  Proof.
    intros Hpath Hstep. eapply machine_ranked_path_append; [exact Hpath|].
    econstructor; [exact Hstep|constructor].
  Qed.

  Variable valid terminal : State -> Prop.
  Variable rank : State -> nat.
  Hypothesis step_preserves : forall before event after,
    valid before -> step before event after -> valid after.
  Hypothesis step_decreases : forall before event after,
    valid before -> step before event after -> rank after < rank before.

  Theorem machine_ranked_path_valid before events after :
    valid before -> machine_ranked_path before events after -> valid after.
  Proof.
    intros Hvalid Hpath; revert Hvalid. induction Hpath; intros Hvalid; auto.
    apply IHHpath. eapply step_preserves; eauto.
  Qed.

  Theorem machine_ranked_path_bound before events after :
    valid before -> machine_ranked_path before events after ->
    length events + rank after <= rank before.
  Proof.
    intros Hvalid Hpath; revert Hvalid. induction Hpath; intros Hvalid; simpl; [lia|].
    pose proof (step_preserves _ _ _ Hvalid H) as Hmiddle.
    specialize (IHHpath Hmiddle).
    pose proof (step_decreases _ _ _ Hvalid H). lia.
  Qed.

  Theorem machine_ranked_path_length before events after :
    valid before -> machine_ranked_path before events after ->
    length events <= rank before.
  Proof.
    intros Hvalid Hpath.
    pose proof (machine_ranked_path_bound _ _ _ Hvalid Hpath). lia.
  Qed.

  Theorem machine_ranked_no_arbitrarily_long_path before :
    valid before ->
    ~ (forall length, exists events after,
      machine_ranked_path before events after /\ List.length events = length).
  Proof.
    intros Hvalid Hall.
    destruct (Hall (S (rank before))) as [events [after [Hpath Hlength]]].
    pose proof (machine_ranked_path_length _ _ _ Hvalid Hpath). lia.
  Qed.

  Theorem machine_ranked_no_infinite_run (states : nat -> State) (events : nat -> Event) :
    valid (states 0) ->
    ~ (forall index, step (states index) (events index) (states (S index))).
  Proof.
    intros Hinitial Hsteps.
    assert (Hprefix : forall index,
      valid (states index) /\ index + rank (states index) <= rank (states 0)).
    { intro index; induction index as [|index [Hvalid Hbound]]; [split; auto; lia|].
      split.
      - eapply step_preserves; [exact Hvalid|apply Hsteps].
      - pose proof (step_decreases _ _ _ Hvalid (Hsteps index)). lia. }
    destruct (Hprefix (S (rank (states 0)))) as [_ Hbound]. lia.
  Qed.

  (* This disjunction is supplied by executable terminal admission and a
     local successor theorem. It avoids an implicit double-negation axiom. *)
  Hypothesis local_progress : forall state, valid state ->
    terminal state \/ exists event after, step state event after.

  Theorem machine_ranked_maximal_is_terminal before events after :
    valid before -> machine_ranked_path before events after ->
    machine_ranked_maximal after -> terminal after.
  Proof.
    intros Hvalid Hpath Hmaximal.
    pose proof (machine_ranked_path_valid _ _ _ Hvalid Hpath) as Hafter.
    destruct (local_progress _ Hafter) as [Hterminal|[event [next Hstep]]]; auto.
    exfalso; exact (Hmaximal _ _ Hstep).
  Qed.

  Theorem machine_ranked_terminal_path_exists before :
    valid before -> exists events after,
      machine_ranked_path before events after /\ terminal after /\
      length events <= rank before.
  Proof.
    assert (Hbounded : forall bound state, rank state <= bound -> valid state ->
      exists events after, machine_ranked_path state events after /\
        terminal after /\ length events <= rank state).
    { induction bound as [|bound IH]; intros state Hrank Hvalid;
        destruct (local_progress _ Hvalid) as [Hterminal|[event [next Hstep]]].
      - exists [], state; split; [constructor|]; split; auto; simpl; lia.
      - pose proof (step_decreases _ _ _ Hvalid Hstep). lia.
      - exists [], state; split; [constructor|]; split; auto; simpl; lia.
      - pose proof (step_decreases _ _ _ Hvalid Hstep) as Hdecrease.
        pose proof (step_preserves _ _ _ Hvalid Hstep) as Hnext.
        assert (Hnext_rank : rank next <= bound) by lia.
        destruct (IH next Hnext_rank Hnext) as [events [after [Hpath [Hterminal Hlength]]]].
        exists (event :: events), after. split; [econstructor; eauto|].
        split; [exact Hterminal|simpl; lia]. }
    intro Hvalid. eapply Hbounded; [apply Nat.le_refl|exact Hvalid].
  Qed.
End RankedRuns.

Print Assumptions machine_ranked_path_bound.
Print Assumptions machine_ranked_no_infinite_run.
Print Assumptions machine_ranked_maximal_is_terminal.
Print Assumptions machine_ranked_terminal_path_exists.
