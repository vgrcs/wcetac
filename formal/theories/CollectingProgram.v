(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Program-derived source cursor and drained exit for collecting annotations.
   No terminal bit or successor list is accepted from the producer. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import MachineRoundCore MachineProgram CollectingSlots
  CollectingTimedRound LocalRoundTiming.
Import ListNotations.
Local Open Scope Z_scope.

Definition collecting_program_empty core :=
  forallb (fun slot => match slot with CollectingReusable _ => true | CollectingActive _ => false end)
    (collecting_slot_list (collecting_core_slots core)).
Definition collecting_program_terminal program core :=
  Nat.eqb (collecting_next_issue core) (length (machine_program_code program)) &&
  Z.eqb (collecting_fetch_pc core) (machine_program_exit program) && collecting_program_empty core.
Definition collecting_program_cursorb program core :=
  (collecting_next_issue core <=? length (machine_program_code program))%nat &&
  Z.eqb (collecting_fetch_pc core) (machine_program_address program (collecting_next_issue core)).

Lemma collecting_reusable_same abstract concrete : collecting_slot_gamma abstract concrete ->
  (match abstract with CollectingReusable _ => true | CollectingActive _ => false end) =
  (match concrete with RoundReusable _ => true | RoundActive _ => false end).
Proof. intro H; destruct H; reflexivity. Qed.

Theorem collecting_program_empty_same abstract concrete : collecting_core_gamma abstract concrete ->
  collecting_program_empty abstract = machine_program_empty concrete.
Proof.
  intro H; destruct (collecting_core_slots_contain _ _ H) as [H0 H1 H2].
  unfold collecting_program_empty,machine_program_empty; cbn.
  now rewrite (collecting_reusable_same _ _ H0),
    (collecting_reusable_same _ _ H1),(collecting_reusable_same _ _ H2).
Qed.

Theorem collecting_program_terminal_same program abstract concrete :
  collecting_core_gamma abstract concrete ->
  collecting_program_terminal program abstract = machine_program_terminal program concrete.
Proof.
  intro H; unfold collecting_program_terminal,machine_program_terminal.
  now rewrite (collecting_next_issue_same _ _ H),(collecting_fetch_pc_same _ _ H),
    (collecting_program_empty_same _ _ H).
Qed.

Theorem collecting_program_cursor_same program abstract concrete :
  collecting_core_gamma abstract concrete ->
  collecting_program_cursorb program abstract = machine_program_cursorb program concrete.
Proof.
  intro H; unfold collecting_program_cursorb,machine_program_cursorb.
  now rewrite (collecting_next_issue_same _ _ H),(collecting_fetch_pc_same _ _ H).
Qed.

Definition collecting_program_prepare program model delay before :=
  if collecting_program_terminal program (fst before) then RoundCoreSuccess []
  else collecting_timed_prepare (machine_program_model program model) delay before.

(* A structural successful round is a source step only before the independently
   derived drained exit. This prevents an absent image entry from being used
   as an arbitrary terminal, and prevents infinite idle steps after exit. *)
Definition collecting_program_concrete_step program model delay before label after :=
  machine_program_terminal program (fst before) = false /\
  machine_local_timed_step (machine_program_model program model) delay before label after.

Theorem collecting_program_prepare_contains program model delay abstract concrete outputs label after :
  collecting_timed_gamma abstract concrete ->
  collecting_program_prepare program model delay abstract = RoundCoreSuccess outputs ->
  collecting_program_concrete_step program model delay concrete label after ->
  exists output, In output outputs /\
    collecting_timed_output_label output = label /\
    collecting_timed_gamma (collecting_timed_after output) after.
Proof.
  intros Hgamma Houtputs [Hterminal Hstep].
  unfold collecting_program_prepare in Houtputs.
  rewrite (collecting_program_terminal_same _ _ _ (proj1 Hgamma)),Hterminal in Houtputs.
  eapply collecting_timed_prepare_contains; eauto.
Qed.

Theorem collecting_program_derived_terminal program model delay abstract concrete :
  collecting_timed_gamma abstract concrete ->
  collecting_program_prepare program model delay abstract = RoundCoreSuccess [] ->
  (forall label after, ~ collecting_program_concrete_step program model delay concrete label after).
Proof.
  intros Hgamma Houtputs label after Hstep.
  destruct (collecting_program_prepare_contains _ _ _ _ _ _ _ _ Hgamma Houtputs Hstep)
    as [output [Hin _]]. contradiction.
Qed.

Print Assumptions collecting_program_prepare_contains.
Print Assumptions collecting_program_derived_terminal.
