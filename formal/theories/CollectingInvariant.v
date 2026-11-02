(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   A concrete one-pass invariant instance for finite numeric collecting
   annotations. All successors and terminal tests are derived from independent
   program/model inputs. Coverage references witness inclusion only. Neither
   the producer's convergence nor leastness of its annotations is assumed.

   This module establishes invariant coverage. Count/flow/LP composition,
   wire decoding, array refinement and the public verified profile are
   separate obligations, not consequences of this instance's definition. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia Lqa.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
  MachineRoundCore MachineProgram Invariant CollectingSlots CollectingFinite
  CollectingReification CollectingTimedRound CollectingProgram LocalMachineProgram.
Import ListNotations.
Local Open Scope Q_scope.

Definition collecting_annotation := (collecting_finite_core * Q)%type.
Definition collecting_annotation_meaning (a : collecting_annotation) : collecting_timed_state :=
  (collecting_finite_core_meaning (fst a),snd a).
Definition collecting_annotation_gamma a concrete :=
  collecting_timed_gamma (collecting_annotation_meaning a) concrete.

Definition collecting_annotation_leb (lower upper : collecting_annotation) :=
  collecting_finite_core_leb (fst lower) (fst upper) && Qle_bool (snd lower) (snd upper).

Theorem collecting_annotation_leb_contains lower upper concrete :
  collecting_annotation_leb lower upper = true ->
  collecting_annotation_gamma lower concrete -> collecting_annotation_gamma upper concrete.
Proof.
  unfold collecting_annotation_leb,collecting_annotation_gamma,collecting_timed_gamma,
    collecting_annotation_meaning; cbn.
  rewrite andb_true_iff,Qle_bool_iff.
  intros [Hcore Hclock] [Hgamma Htime]; split; [|lra].
  eapply collecting_finite_core_leb_contains; eauto.
Qed.

Definition collecting_annotation_admitb program parameters (a : collecting_annotation) :=
  collecting_finite_core_admitb (local_machine_capacity parameters) (fst a) &&
  Qle_bool 0 (snd a) &&
  collecting_program_cursorb program (collecting_finite_core_meaning (fst a)).

Definition collecting_program_addresses program :=
  map (machine_program_address program) (seq 0 (length (machine_program_code program))).

Definition collecting_annotation_reify program (a : collecting_timed_state) : collecting_annotation :=
  (collecting_reify (collecting_program_addresses program) (fst a),snd a).

Theorem collecting_annotation_reify_contains program a concrete :
  collecting_timed_gamma a concrete ->
  collecting_annotation_gamma (collecting_annotation_reify program a) concrete.
Proof.
  intros [Hcore Hclock]; split; cbn; [now apply collecting_reify_contains|exact Hclock].
Qed.

Definition collecting_initial_annotation program registers : collecting_annotation :=
  (CollectingFiniteCore registers (machine_program_entry program)
    (CollectingFiniteSlots (CollectingFiniteReusable RoundReady)
      (CollectingFiniteReusable RoundReady) (CollectingFiniteReusable RoundReady))
    0%nat 0%nat [],0).

Definition collecting_annotation_successors program parameters annotation : option (list (option collecting_annotation)) :=
  match collecting_program_prepare program (local_machine_bridge_parameters parameters)
    (local_machine_delay parameters) (collecting_annotation_meaning annotation) with
  | RoundCoreUnknown _ => None
  | RoundCoreSuccess outputs => Some (map (fun output => Some
      (collecting_annotation_reify program (collecting_timed_after output))) outputs)
  end.

Definition collecting_invariant_operations program parameters registers :
    invariant_interface unit collecting_annotation :=
  {| initial_annotation := fun _ => collecting_initial_annotation program registers;
     annotation_admitted := collecting_annotation_admitb program parameters;
     annotation_included := collecting_annotation_leb;
     derived_successors := fun _ => collecting_annotation_successors program parameters |}.

Definition collecting_initial_states program parameters registers state :=
  exists concreteRegisters,
    machine_registers_gamma (collecting_finite_registers_meaning registers) concreteRegisters /\
    state = local_machine_initial program parameters concreteRegisters 0.

Lemma collecting_initial_annotation_contains program parameters registers state :
  collecting_initial_states program parameters registers state ->
  collecting_annotation_gamma (collecting_initial_annotation program registers) state.
Proof.
  intros [concrete [Hregisters ->]]. split; [|cbn; lra].
  change (collecting_core_gamma
    (collecting_initial (collecting_finite_registers_meaning registers)
      (machine_program_entry program) (fun _ => None))
    (machine_round_initial (local_machine_model program parameters) concrete (machine_program_entry program))).
  now apply collecting_initial_cold_contains.
Qed.

Theorem collecting_annotation_successors_contains program parameters annotation outputs before label after :
  collecting_annotation_successors program parameters annotation = Some outputs ->
  collecting_annotation_gamma annotation before -> local_machine_step program parameters before label after ->
  exists output, In (Some output) outputs /\ collecting_annotation_gamma output after.
Proof.
  unfold collecting_annotation_successors.
  destruct (collecting_program_prepare program (local_machine_bridge_parameters parameters)
    (local_machine_delay parameters) (collecting_annotation_meaning annotation))
    as [prepared|reason] eqn:Hprepared; [|discriminate].
  intros Houtputs Hgamma Hstep; inversion Houtputs; subst outputs.
  destruct (collecting_program_prepare_contains _ _ _ _ _ _ _ _ Hgamma Hprepared Hstep)
    as [output [Hin [_ Hafter]]].
  exists (collecting_annotation_reify program (collecting_timed_after output)); split.
  - apply in_map_iff; exists output; auto.
  - now apply collecting_annotation_reify_contains.
Qed.

Definition collecting_program_reachable program parameters registers state :=
  @reachable unit machine_local_timed_state
    (fun _ => collecting_initial_states program parameters registers)
    (fun _ before after => exists label, local_machine_step program parameters before label after)
    tt state.

Theorem collecting_checked_invariant_sound program parameters registers evidence :
  check_invariant (collecting_invariant_operations program parameters registers) tt evidence = true ->
  forall state, collecting_program_reachable program parameters registers state ->
    covered collecting_annotation_gamma evidence state.
Proof.
  intros Hcheck state Hreachable.
  eapply (@check_invariant_sound unit collecting_annotation machine_local_timed_state
    (collecting_invariant_operations program parameters registers) collecting_annotation_gamma
    (fun _ => collecting_initial_states program parameters registers)
    (fun _ before after => exists label, local_machine_step program parameters before label after)).
  - intros [] concrete Hinitial; eapply collecting_initial_annotation_contains; eauto.
  - intros lower upper Hincluded concrete Hgamma.
    eapply collecting_annotation_leb_contains; eauto.
  - intros [] annotation outputs before after _ Houtputs Hgamma [label Hstep].
    exact (collecting_annotation_successors_contains program parameters annotation
      outputs before label after Houtputs Hgamma Hstep).
  - exact Hcheck.
  - exact Hreachable.
Qed.

Print Assumptions collecting_checked_invariant_sound.
