(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Composition of the ordinary numeric structural and operand invariants.
   This excludes stale captured source operands without requiring reachability.
   Snapshot causality, source-sequence correspondence and timing coverage are
   separate obligations; the predicate is not a certificate acceptance result. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import MachineRoundCore MachineBlocking MachineBlockingSoundness MachineBlockingPreservation
  MachineRoundPrefix MachineRoundReservations MachineOperandInvariant
  MachineStructuralInvariant MachineRoundOwnershipTransitions MachineClockNormalization.

Record machine_numeric_wf model core : Prop := {
  machine_numeric_structure : machine_owned_structural_wf model core;
  machine_numeric_reservations : machine_round_reservations_separated model core;
  machine_numeric_operands : machine_round_operands_current model core
}.

Theorem machine_initial_numeric_wf model registers entry :
  machine_round_file_admitted registers = true ->
  machine_numeric_wf model (machine_round_initial model registers entry).
Proof.
  intro Hfile; constructor.
  - apply machine_initial_owned_structural_wf; exact Hfile.
  - apply machine_round_initial_reservations_separated.
  - apply machine_round_initial_operands_current.
Qed.
Theorem machine_prepare_preserves_numeric_wf model core prepared :
  machine_numeric_wf model core ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_numeric_wf model (machine_round_prepared_after prepared).
Proof.
  intros [Hstructure Hseparate Hoperands] Hprepare; constructor.
  - eapply machine_prepare_preserves_owned_structural_wf; eauto.
  - eapply machine_prepare_round_reservations_separated; eauto.
  - eapply machine_prepare_round_preserves_operands_current; eauto.
Qed.
Theorem machine_begin_preserves_operands_current model core state :
  machine_round_reservations_separated model core -> machine_round_operands_current model core ->
  machine_begin_round model core = RoundCoreSuccess state ->
  machine_round_operands_current model (machine_blocking_core state).
Proof.
  intros Hseparate Hoperands Hbegin. destruct state as [after|after].
  - destruct (machine_round_begin_completed_preparation _ _ _ Hbegin)
      as [prepared [service [Hprepare ->]]].
    apply machine_round_set_service_operands_current.
    eapply machine_prepare_round_preserves_operands_current; eauto.
  - unfold machine_begin_round in Hbegin.
    destruct (machine_prepare_round model core) as [prepared|reason]; [|discriminate].
    destruct (machine_round_prepared_request prepared); inversion Hbegin; subst; exact Hoperands.
Qed.
Theorem machine_resume_preserves_operands_current model core departure after :
  machine_round_reservations_separated model core -> machine_round_operands_current model core ->
  machine_resume_round model core departure = Some after -> machine_round_operands_current model after.
Proof.
  intros Hseparate Hoperands Hresume.
  destruct (machine_round_resume_completed_preparation _ _ _ _ Hresume)
    as [prepared [service [Hprepare ->]]].
  apply machine_round_set_service_operands_current.
  eapply machine_prepare_round_preserves_operands_current; eauto.
Qed.
Theorem machine_transition_preserves_operands_current model input before after :
  machine_round_reservations_separated model (machine_blocking_core before) ->
  machine_round_operands_current model (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_round_operands_current model (machine_blocking_core after).
Proof.
  destruct input as [departure|],before as [core|core];
    cbn [machine_transition machine_blocking_core]; intros Hseparate Hoperands; try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intro H; inversion H; subst; eapply machine_resume_preserves_operands_current; eauto.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intro H; inversion H; subst; eapply machine_begin_preserves_operands_current; eauto.
Qed.
Theorem machine_transition_preserves_numeric_wf model input before after :
  machine_numeric_wf model (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_numeric_wf model (machine_blocking_core after).
Proof.
  intros [Hstructure Hseparate Hoperands] Htransition; constructor.
  - eapply machine_transition_preserves_owned_structural_wf; eauto.
  - eapply machine_transition_preserves_reservations_separated; eauto.
  - eapply machine_transition_preserves_operands_current; eauto.
Qed.
Theorem machine_admitted_round_preserves_numeric_wf model departures history core event finalHistory after :
  machine_numeric_wf model core ->
  machine_admitted_round model departures history core event finalHistory after ->
  machine_numeric_wf model after.
Proof.
  intros Hwf Hround.
  destruct (machine_admitted_round_executable _ _ _ _ _ _ _ Hround)
    as [Hbegin|[_ [departure [_ Hresume]]]].
  - eapply machine_transition_preserves_numeric_wf with (input:=None) (before:=MachineBoundary core)
      (after:=MachineBoundary after); [exact Hwf|].
    cbn [machine_transition]. now rewrite Hbegin.
  - eapply machine_transition_preserves_numeric_wf with (input:=Some departure)
      (before:=MachineAwait core) (after:=MachineBoundary after); [exact Hwf|].
    cbn [machine_transition]. now rewrite Hresume.
Qed.
Theorem machine_admitted_run_preserves_numeric_wf model departures history core events finalHistory after :
  machine_numeric_wf model core ->
  machine_admitted_run model departures history core events finalHistory after ->
  machine_numeric_wf model after.
Proof.
  intros Hwf Hrun; revert Hwf. induction Hrun; intro Hwf; [exact Hwf|].
  apply IHHrun; eapply machine_admitted_round_preserves_numeric_wf; eauto.
Qed.
Theorem machine_normalize_preserves_numeric_wf model core :
  machine_numeric_wf model core ->
  machine_numeric_wf model
    (machine_clock_normalize (LRSemantics.lr_service_clock (round_core_service core)) core).
Proof.
  intros [Hstructure Hseparate Hoperands]; constructor.
  - apply machine_normalize_preserves_owned_structural_wf; exact Hstructure.
  - exact Hseparate.
  - exact Hoperands.
Qed.

Print Assumptions machine_transition_preserves_numeric_wf.
Print Assumptions machine_admitted_run_preserves_numeric_wf.
