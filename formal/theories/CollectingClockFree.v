(* SPDX-License-Identifier: BSD-3-Clause
   Clock-free collecting configurations for the completed local-round profile.
   No occurrence, operand, cache, snapshot or pending phase is erased.
   Charges are kept on transitions, independently of invariant clocks. *)
From Stdlib Require Import List QArith Lqa.
From WcetProof Require Import CollectingSlots CollectingRound CollectingTimedRound
 MachineRoundCore LocalRoundTiming CollectingFinite.
Import ListNotations.
Local Open Scope Q_scope.
Set Implicit Arguments.

Definition collecting_clock_free_gamma a (c : machine_local_timed_state) :=
 collecting_core_gamma a (fst c).

(* The origin belongs to the interpretation, not to the pipeline configuration. *)
Definition collecting_relative_gamma origin budget a (c : machine_local_timed_state) :=
 collecting_clock_free_gamma a c /\ snd c - origin <= budget.

Theorem collecting_relative_absolute origin budget a c :
 collecting_relative_gamma origin budget a c <->
 collecting_timed_gamma (a, origin + budget) c.
Proof. unfold collecting_relative_gamma, collecting_clock_free_gamma,
 collecting_timed_gamma; simpl; split; intros [Hc Ht]; split; auto; lra. Qed.

Theorem collecting_relative_translation origin budget a core clock shift :
 collecting_relative_gamma origin budget a (core, clock) <->
 collecting_relative_gamma (origin + shift) budget a (core, clock + shift).
Proof. unfold collecting_relative_gamma, collecting_clock_free_gamma; simpl;
 split; intros [Hc Ht]; split; auto; lra. Qed.

(* Successful preparation enumerates alternatives without consulting the clock.
   Failure is not an empty successor set. *)
Theorem collecting_clock_free_step model delay a outputs before label after :
 collecting_clock_free_gamma a before ->
 collecting_prepare_valid model a = RoundCoreSuccess outputs ->
 machine_local_timed_step model delay before label after ->
 exists output, In output outputs /\ collecting_prepared_label output = label /\
 collecting_clock_free_gamma (collecting_prepared_after output) after /\
 snd after - snd before <= local_round_charge delay label.
Proof.
 intros Hcore Houtputs Hstep.
 pose proof (machine_local_timed_step_charge Hstep) as Hcharge.
 inversion Hstep as [core clock prepared afterClock Hprepare Htime]; subst.
 destruct (collecting_prepare_valid_contains model a core outputs prepared
   Hcore Houtputs Hprepare) as [output [Hin Hgamma]].
 exists output; split; [exact Hin|]. split.
 - apply collecting_prepared_label_contains; exact Hgamma.
 - split; [exact (proj1 Hgamma)|exact Hcharge].
Qed.

Theorem collecting_relative_step model delay a outputs before label after origin budget :
 collecting_relative_gamma origin budget a before ->
 collecting_prepare_valid model a = RoundCoreSuccess outputs ->
 machine_local_timed_step model delay before label after ->
 exists output, In output outputs /\ collecting_prepared_label output = label /\
 collecting_relative_gamma origin (budget + local_round_charge delay label)
   (collecting_prepared_after output) after.
Proof.
 intros [Hcore Hbudget] Hp Hs.
 destruct (collecting_clock_free_step Hcore Hp Hs)
   as [output [Hin [Hl [Hg Hcharge]]]].
 exists output; split; [exact Hin|]. split; [exact Hl|].
 split; [exact Hg|]. lra.
Qed.

(* Local coverage references may now use a clock-free target. This theorem
   quantifies over all represented entries, with arbitrary absolute clocks. *)
Theorem collecting_clock_free_coverage model delay a outputs targets before label after :
 collecting_clock_free_gamma a before ->
 collecting_prepare_valid model a = RoundCoreSuccess outputs ->
 (forall output, In output outputs -> exists target, In target targets /\
   forall core, collecting_core_gamma (collecting_prepared_after output) core ->
                collecting_core_gamma target core) ->
 machine_local_timed_step model delay before label after ->
 exists target, In target targets /\ collecting_clock_free_gamma target after /\
 snd after - snd before <= local_round_charge delay label.
Proof.
 intros Hg Hp Hcover Hstep.
 destruct (collecting_clock_free_step Hg Hp Hstep) as [output [Hin [Hl [Hafter Hcharge]]]].
 destruct (Hcover output Hin) as [target [Ht Hcontains]].
 exists target; split; [exact Ht|]. split; [apply Hcontains; exact Hafter|exact Hcharge].
Qed.

Print Assumptions collecting_clock_free_step.
Print Assumptions collecting_relative_step.
Print Assumptions collecting_clock_free_coverage.

Definition collecting_clock_free_annotation_gamma annotation concrete :=
 collecting_clock_free_gamma (collecting_finite_core_meaning annotation) concrete.

Theorem collecting_clock_free_inclusion lower upper concrete :
 collecting_finite_core_leb lower upper = true ->
 collecting_clock_free_annotation_gamma lower concrete ->
 collecting_clock_free_annotation_gamma upper concrete.
Proof.
 unfold collecting_clock_free_annotation_gamma, collecting_clock_free_gamma.
 intros Hle Hg. eapply collecting_finite_core_leb_contains; eauto.
Qed.

Print Assumptions collecting_clock_free_inclusion.
