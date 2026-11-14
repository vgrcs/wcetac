(* SPDX-License-Identifier: BSD-3-Clause
   Fixed-point validation for clock-free collecting pipeline configurations.
   The independent entry region and model are parameters, not certificate rows.
   This instantiates the existing numeric round relation; it does not add ISA
   support, a program exit predicate, count bounds or a convergence theorem. *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import Invariant MachineRoundCore CollectingSlots CollectingRound
 CollectingTimedRound CollectingClockFree CollectingFinite CollectingReification LocalRoundTiming.
Import ListNotations.
Set Implicit Arguments.
Definition pipeline_local_gamma a state :=
 collecting_clock_free_gamma (collecting_finite_core_meaning a) state.
Definition pipeline_local_successors model addresses a :=
 match collecting_prepare_valid model (collecting_finite_core_meaning a) with
 | RoundCoreUnknown _ => None
 | RoundCoreSuccess outputs => Some (map (fun output=>Some
   (collecting_reify addresses (collecting_prepared_after output))) outputs)
 end.
Definition pipeline_local_interface model addresses entry : invariant_interface unit collecting_finite_core :=
 {| initial_annotation := fun _=>entry;
 annotation_admitted := collecting_finite_core_admitb (round_core_model_capacity model);
 annotation_included := collecting_finite_core_leb;
 derived_successors := fun _=>pipeline_local_successors model addresses |}.
Definition pipeline_local_initial entry (_ : unit) state := pipeline_local_gamma entry state.
Definition pipeline_local_step model delay (_ : unit) before after :=
 exists label, machine_local_timed_step model delay before label after.
Definition pipeline_local_covered := @covered collecting_finite_core machine_local_timed_state pipeline_local_gamma.
Definition pipeline_local_reachable model delay entry :=
 @reachable unit machine_local_timed_state (pipeline_local_initial entry) (pipeline_local_step model delay) tt.

Lemma pipeline_local_included a b : collecting_finite_core_leb a b = true ->
 forall state, pipeline_local_gamma a state -> pipeline_local_gamma b state.
Proof. intros H state Hg. eapply collecting_finite_core_leb_contains; eauto. Qed.

Theorem pipeline_local_successors_contains model delay addresses a outputs before after :
 pipeline_local_successors model addresses a = Some outputs ->
 pipeline_local_gamma a before -> pipeline_local_step model delay tt before after ->
 exists output, In (Some output) outputs /\ pipeline_local_gamma output after.
Proof.
 unfold pipeline_local_successors.
 destruct (collecting_prepare_valid model (collecting_finite_core_meaning a)) as [prepared|reason] eqn:Hprepare; try discriminate.
 intros Houtputs Hgamma [label Hstep]. inversion Houtputs; subst outputs.
 destruct (collecting_clock_free_step Hgamma Hprepare Hstep) as [output [Hin [_ [Hg Hcharge]]]].
 exists (collecting_reify addresses (collecting_prepared_after output)). split.
 - apply in_map_iff. exists output. split; [reflexivity | exact Hin].
 - apply collecting_reify_contains. exact Hg.
Qed.

Definition pipeline_local_check model addresses entry :=
 check_invariant (pipeline_local_interface model addresses entry) tt.

Theorem pipeline_local_checked_prefixed model delay addresses entry evidence :
 pipeline_local_check model addresses entry evidence = true ->
 forall state, successor_image (pipeline_local_initial entry) (pipeline_local_step model delay)
 tt (pipeline_local_covered evidence) state -> pipeline_local_covered evidence state.
Proof.
 eapply (@checked_prefixed unit collecting_finite_core machine_local_timed_state
 (pipeline_local_interface model addresses entry) pipeline_local_gamma
 (pipeline_local_initial entry) (pipeline_local_step model delay)).
 - intros [] s H. exact H.
 - apply pipeline_local_included.
 - intros [] a outputs s t _ Ho Hg Hs.
   eapply pipeline_local_successors_contains; [exact Ho | exact Hg | exact Hs].
Qed.

Theorem pipeline_local_checked_reachable model delay addresses entry evidence :
 pipeline_local_check model addresses entry evidence = true ->
 forall state, pipeline_local_reachable model delay entry state -> pipeline_local_covered evidence state.
Proof.
 eapply (@check_invariant_sound unit collecting_finite_core machine_local_timed_state
 (pipeline_local_interface model addresses entry) pipeline_local_gamma
 (pipeline_local_initial entry) (pipeline_local_step model delay)).
 - intros [] s H. exact H.
 - apply pipeline_local_included.
 - intros [] a outputs s t _ Ho Hg Hs.
   eapply pipeline_local_successors_contains; [exact Ho | exact Hg | exact Hs].
Qed.

Theorem pipeline_local_reachability_fixed model delay entry state :
 successor_image (pipeline_local_initial entry) (pipeline_local_step model delay) tt
 (pipeline_local_reachable model delay entry) state <->
 pipeline_local_reachable model delay entry state.
Proof. apply reachable_fixed. Qed.

Theorem pipeline_local_reachability_least model delay entry (X : machine_local_timed_state -> Prop) :
 (forall s, successor_image (pipeline_local_initial entry) (pipeline_local_step model delay) tt X s -> X s) ->
 forall s, pipeline_local_reachable model delay entry s -> X s.
Proof. apply reachable_least_prefixed. Qed.

(* Absolute elapsed clocks are not part of configuration inclusion. This does
   not erase pending phases, operands, snapshots, caches or occurrence names. *)
Theorem pipeline_local_clock_independent a core clock other :
 pipeline_local_gamma a (core,clock) <-> pipeline_local_gamma a (core,other).
Proof. reflexivity. Qed.

Theorem pipeline_local_closure_and_charge model delay addresses entry evidence before label after :
 pipeline_local_check model addresses entry evidence = true ->
 pipeline_local_covered evidence before -> machine_local_timed_step model delay before label after ->
 pipeline_local_covered evidence after /\
 (snd after - snd before <= local_round_charge delay label)%Q.
Proof.
 intros Hcheck Hbefore Hstep. split.
 - apply (@pipeline_local_checked_prefixed model delay addresses entry evidence Hcheck).
   right. exists before. split; auto. exists label. exact Hstep.
 - eapply machine_local_timed_step_charge; eauto.
Qed.
