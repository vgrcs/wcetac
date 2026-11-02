(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   A concrete finite countdown instance checks independent model admission
   and a genuinely nonleast annotation. It is a small interface witness,
   not a replacement machine semantics or a producer-correctness premise. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia Lqa.
From WcetProof Require Import Invariant SemanticInterfaces.
Import ListNotations.
Local Open Scope nat_scope.

Definition si_countdown : semantic_machine nat nat nat unit :=
  {| semantic_admitted := fun program model => program <= model;
     semantic_wf := fun _ model state => state <= model;
     semantic_initial := fun program _ state => state = program;
     semantic_step := fun _ _ before _ after => before = S after;
     semantic_terminal := fun _ _ state => state = 0;
     semantic_clock := fun state => (- inject_Z (Z.of_nat state))%Q |}.

Lemma si_countdown_laws : semantic_machine_laws si_countdown.
Proof.
  constructor; cbn.
  - intros program model state Hadmitted ->; exact Hadmitted.
  - intros program model before [] after Hadmitted Hwf ->; lia.
  - intros program model before [] after Hadmitted Hwf ->.
    apply Qopp_le_compat. rewrite <- Zle_Qle. lia.
  - intros program model state Hadmitted Hwf -> [] after Hstep; discriminate.
Qed.

Lemma si_countdown_progress_laws : semantic_progress_laws si_countdown (fun _ _ _ => True).
Proof.
  constructor. intros program model [|state] Hadmitted Hwf Hscope.
  - left; reflexivity.
  - right; exists tt,state; reflexivity.
Qed.

Definition si_operations : invariant_interface (nat * nat) nat :=
  {| initial_annotation := fst;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ upper => Some [Some (Nat.pred upper)] |}.
Definition si_gamma model upper state := state <= upper /\ state <= model.
Definition si_evidence upper : invariant_evidence nat :=
  {| annotation_count := 1;
     entry_reference := 0;
     annotation_at := fun index => if index =? 0 then Some upper else None;
     coverage_at := fun index => if index =? 0 then Some [Some 0] else None |}.

Lemma si_invariant_contract program model :
  semantic_invariant_contract si_countdown program model si_operations (si_gamma model).
Proof.
  constructor; cbn.
  - intros Hadmitted state ->; unfold si_gamma; auto.
  - intros lower upper Hincluded state [Hlower Hwf]. apply Nat.leb_le in Hincluded.
    unfold si_gamma; lia.
  - intros Hadmitted upper outputs before [] after Hadmit Houtputs [Hupper Hwf] Hstep.
    inversion Houtputs; subst outputs. exists (Nat.pred upper). split; [now left|].
    unfold si_gamma; lia.
Qed.

Example si_nonleast_certificate_is_checked :
  check_invariant si_operations (2,7) (si_evidence 5) = true.
Proof. reflexivity. Qed.

Example si_checked_certificate_covers_reachability state :
  semantic_reachable si_countdown 2 7 state -> covered (si_gamma 7) (si_evidence 5) state.
Proof.
  apply (semantic_checked_invariant_sound (si_invariant_contract 2 7));
    [cbn; lia|exact si_nonleast_certificate_is_checked].
Qed.

Lemma si_reachable_never_exceeds_initial program model state :
  semantic_reachable si_countdown program model state -> state <= program.
Proof.
  intros Hreachable; induction Hreachable.
  - cbn in H; subst; lia.
  - destruct H as [[] Hstep]. cbn in Hstep; lia.
Qed.

Example si_annotation_contains_unreachable_well_formed_state :
  si_gamma 7 5 5 /\ ~ semantic_reachable si_countdown 2 7 5.
Proof.
  split; [unfold si_gamma; lia|]. intros H.
  pose proof (si_reachable_never_exceeds_initial _ _ _ H); lia.
Qed.

Example si_inadequate_initial_inclusion_fails :
  check_invariant si_operations (2,7) (si_evidence 1) = false.
Proof. reflexivity. Qed.

Example si_model_admission_is_an_independent_premise :
  check_invariant si_operations (2,1) (si_evidence 5) = true /\
  ~ semantic_admitted si_countdown 2 1.
Proof. split; [reflexivity|cbn; lia]. Qed.

Example si_elapsed_has_no_zero_origin_requirement :
  semantic_elapsed si_countdown 5 2 == 3%Q.
Proof. reflexivity. Qed.
