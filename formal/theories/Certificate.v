(* SPDX-License-Identifier: BSD-3-Clause *)
(* Timing accounting for a covering CALCULATED history.  In particular,
   [local_charge_sound] below is not a claim about the elapsed time of each
   actual service response.  LR domination is supplied at the whole-history
   boundary [bound_from_covering_history]. *)
From Stdlib Require Import List ZArith Lia.
Import ListNotations.
Open Scope Z_scope.
Set Implicit Arguments.

Definition check_charge (calculated supplied : Z) : bool :=
  (0 <=? supplied) && (calculated <=? supplied).

Theorem check_charge_sound calculated supplied :
  check_charge calculated supplied = true ->
  0 <= supplied /\ calculated <= supplied.
Proof.
  unfold check_charge. rewrite Bool.andb_true_iff, !Z.leb_le. auto.
Qed.

Fixpoint charge_sum {Label} (charge : Label -> Z) (labels : list Label) : Z :=
  match labels with
  | [] => 0
  | label :: rest => charge label + charge_sum charge rest
  end.

Section CalculatedHistories.
  Context {CalculatedState Label : Type}.
  Variable calculated_step : CalculatedState -> Label -> CalculatedState -> Prop.

  Inductive calculated_path : CalculatedState -> list Label -> CalculatedState -> Prop :=
  | calculated_refl : forall s, calculated_path s [] s
  | calculated_cons : forall s label u labels t,
      calculated_step s label u ->
      calculated_path u labels t ->
      calculated_path s (label :: labels) t.

  Variable clock : CalculatedState -> Z.
  Variable charge : Label -> Z.
  Hypothesis local_charge_sound : forall s label t,
    calculated_step s label t -> clock t - clock s <= charge label.

  Theorem charge_telescoping s labels t : calculated_path s labels t ->
    clock t - clock s <= charge_sum charge labels.
  Proof.
    intro Hpath. induction Hpath; simpl; [lia|].
    pose proof (@local_charge_sound s label u H). lia.
  Qed.

  Lemma charge_sum_app xs ys :
    charge_sum charge (xs ++ ys) = charge_sum charge xs + charge_sum charge ys.
  Proof. induction xs; simpl; lia. Qed.

  Lemma calculated_path_append s xs u ys t :
    calculated_path s xs u -> calculated_path u ys t ->
    calculated_path s (xs ++ ys) t.
  Proof.
    intros Hleft Hright. induction Hleft; simpl; auto.
    eapply calculated_cons; eauto.
  Qed.

  Theorem charge_sequential_composition s xs u ys t :
    calculated_path s xs u -> calculated_path u ys t ->
    clock t - clock s <= charge_sum charge xs + charge_sum charge ys.
  Proof.
    intros Hleft Hright.
    pose proof (charge_telescoping Hleft).
    pose proof (charge_telescoping Hright). lia.
  Qed.

  (* The LR/cache/pipeline correspondence supplies domination of a complete
     actual execution by its covering calculated history.  The count/flow/LP
     components supply the bound on the sum of that history's charges. *)
  Theorem bound_from_covering_history s labels t actual_elapsed B :
    calculated_path s labels t ->
    actual_elapsed <= clock t - clock s ->
    charge_sum charge labels <= B -> actual_elapsed <= B.
  Proof.
    intros Hpath Hdom Hbound. pose proof (charge_telescoping Hpath). lia.
  Qed.
End CalculatedHistories.

(* Common-clock shifts do not alter the charged elapsed difference.  This
   lemma is arithmetic accounting, not a proof that a machine normalization
   preserves pending effects or LR service state. *)
Theorem common_clock_shift start finish shift :
  (finish - shift) - (start - shift) = finish - start.
Proof. lia. Qed.

(* A component-level conjunction is executable but is deliberately not called
   a verified WCET consumer.  Each boolean still needs its concrete semantic
   interpretation before the final machine theorem can be instantiated. *)
Record component_checks := {
  invariant_component : bool;
  count_component : bool;
  timing_component : bool;
  optimization_component : bool
}.

Definition components_accept (c : component_checks) : bool :=
  invariant_component c && count_component c && timing_component c &&
  optimization_component c.

Theorem components_accept_iff c : components_accept c = true <->
  invariant_component c = true /\ count_component c = true /\
  timing_component c = true /\ optimization_component c = true.
Proof. unfold components_accept. rewrite !Bool.andb_true_iff. tauto. Qed.

Print Assumptions charge_telescoping.
Print Assumptions bound_from_covering_history.
