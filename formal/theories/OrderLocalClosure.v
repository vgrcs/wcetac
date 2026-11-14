(* SPDX-License-Identifier: BSD-3-Clause
   Indexed immutable local closure for the existing calculated value/guard
   domain. Finite evidence denotes a predicate; it need not be a complete
   lattice or the least invariant. No timing or traversal bound is an input. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant AssemblyValues AssemblyOrderValues
 AssemblyOrderSemantics AssemblyOrderInvariant.
Import ListNotations.
Set Implicit Arguments.
Record order_local_problem := OrderLocalProblem {
 order_local_program : order_program;
 order_local_exit : Z;
 order_local_seed : order_value
}.
Definition order_local_initial p s := order_gamma (order_local_seed p) s.
Definition order_local_step p := order_step (order_local_program p).
Definition order_local_successors p a :=
 match order_local_program p (value_pc (order_value_core a)) with
 | None => if Z.eqb (value_pc (order_value_core a)) (order_local_exit p)
           then Some [] else None
 | Some _ => option_map (map (@Some order_value))
     (order_successors (order_local_program p) a)
 end.
Definition order_local_interface : invariant_interface order_local_problem order_value :=
 {| initial_annotation := order_local_seed;
    annotation_admitted := fun _=>true;
    annotation_included := order_included;
    derived_successors := order_local_successors |}.
(* All order_values have a concretization, possibly empty. No reachability
   or producer provenance restriction is imposed by admission. *)
Lemma order_local_initial_contains p s :
 order_local_initial p s -> order_gamma (initial_annotation order_local_interface p) s.
Proof. auto. Qed.
Lemma order_local_inclusion_contains a b :
 annotation_included order_local_interface a b = true ->
 forall s, order_gamma a s -> order_gamma b s.
Proof. intros H s Hg. eapply order_included_sound; eauto. Qed.
Lemma order_local_successors_contains p a outputs s t :
 annotation_admitted order_local_interface a = true ->
 derived_successors order_local_interface p a = Some outputs ->
 order_gamma a s -> order_local_step p s t ->
 exists output, In (Some output) outputs /\ order_gamma output t.
Proof.
 intros _ Houtputs Hgamma Hstep.
 cbn [derived_successors order_local_interface] in Houtputs.
 unfold order_local_successors in Houtputs.
 destruct (order_local_program p (value_pc (order_value_core a))) eqn:Hlookup.
 - destruct (order_successors (order_local_program p) a) as [xs|] eqn:Hxs; try discriminate.
   inversion Houtputs; subst outputs.
   destruct (order_successors_sound _ _ _ _ _ Hgamma Hxs Hstep) as [b [Hin Hb]].
   exists b. split; [apply in_map; exact Hin|exact Hb].
 - unfold order_local_step,order_step,order_next,order_pc in Hstep.
   rewrite (proj1 (proj1 Hgamma)), Hlookup in Hstep. discriminate.
Qed.
Definition order_local_check := check_invariant order_local_interface.
Definition order_local_covered := @covered order_value order_state order_gamma.
Definition order_local_reachable := @reachable order_local_problem order_state order_local_initial order_local_step.

Theorem order_local_checked_prefixed p evidence : order_local_check p evidence = true ->
 forall s, successor_image order_local_initial order_local_step p (order_local_covered evidence) s ->
 order_local_covered evidence s.
Proof.
 apply (@checked_prefixed order_local_problem order_value order_state
 order_local_interface order_gamma order_local_initial order_local_step
 order_local_initial_contains order_local_inclusion_contains order_local_successors_contains).
Qed.
Theorem order_local_checked_reachable p evidence : order_local_check p evidence = true ->
 forall s, order_local_reachable p s -> order_local_covered evidence s.
Proof.
 apply (@check_invariant_sound order_local_problem order_value order_state
 order_local_interface order_gamma order_local_initial order_local_step
 order_local_initial_contains order_local_inclusion_contains order_local_successors_contains).
Qed.

(* Refinement is inclusion of concretizations. Recalculating the guard's
   abstract result does not add a concrete transition or elapsed round. The
   old invariant remains a valid cover even when the new result encoding is
   different; transformer optimality is unnecessary. *)
Theorem order_local_refined_successor p evidence index original refined s t :
 order_local_check p evidence = true ->
 bounded_annotation evidence index = Some original ->
 order_included refined original = true -> order_gamma refined s ->
 order_local_step p s t -> order_local_covered evidence t.
Proof.
 intros Hcheck Hentry Hinclude Hgamma Hstep.
 apply (order_local_checked_prefixed Hcheck). right. exists s. split; auto.
 exists index,original. split; auto. eapply order_included_sound; eauto.
Qed.
Theorem order_local_recalculation_contains p refined outputs s t :
 order_local_successors p refined = Some outputs ->
 order_gamma refined s -> order_local_step p s t ->
 exists output, In (Some output) outputs /\ order_gamma output t.
Proof. intros Houtputs Hgamma Hstep. eapply order_local_successors_contains; eauto. Qed.

(* Expose the least fixed-point characterization from the same generic
   collecting functional, without a producer-convergence hypothesis. *)
Theorem order_local_reachability_fixed p s :
 successor_image order_local_initial order_local_step p (order_local_reachable p) s <->
 order_local_reachable p s.
Proof. apply reachable_fixed. Qed.
Theorem order_local_reachability_least p (X : order_state -> Prop) :
 (forall s, successor_image order_local_initial order_local_step p X s -> X s) ->
 forall s, order_local_reachable p s -> X s.
Proof. apply reachable_least_prefixed. Qed.
