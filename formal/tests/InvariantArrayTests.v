(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith ZArith Lia PArray Uint63.
From WcetProof Require Import Invariant CountArray InvariantArray.
Import ListNotations.
Open Scope nat_scope.

Definition ia_interval_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 0;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ a => Some [Some a; None] |}.

Example ia_accepts_nonleast :
  check_invariant_indexed ia_interval_ops tt 0 [7] [[Some 0; None]] = true.
Proof. vm_compute; reflexivity. Qed.

Example ia_counts_annotation_and_infeasible_obligation :
  check_invariant_indexed_with_work ia_interval_ops tt 0 [7] [[Some 0; None]] =
    InvariantCheckWork true 1 2.
Proof. vm_compute; reflexivity. Qed.

Example ia_counts_each_row_and_reference_once :
  check_invariant_indexed_with_work ia_interval_ops tt 0 [7; 9]
    [[Some 0; None]; [Some 1; None]] = InvariantCheckWork true 2 4.
Proof. vm_compute; reflexivity. Qed.

Example ia_accepts_noninitial_entry :
  check_invariant_indexed ia_interval_ops tt 1 [7; 9]
    [[Some 0; None]; [Some 1; None]] = true.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_empty_table :
  check_invariant_indexed_with_work ia_interval_ops tt 0 [] [] =
    InvariantCheckWork false 0 0.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_missing_coverage_row :
  check_invariant_indexed_with_work ia_interval_ops tt 0 [7; 9]
    [[Some 0; None]] = InvariantCheckWork false 0 0.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_extra_coverage_row :
  check_invariant_indexed ia_interval_ops tt 0 [7]
    [[Some 0; None]; [Some 0; None]] = false.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_outside_entry :
  check_invariant_indexed_with_work ia_interval_ops tt 1 [7] [[Some 0; None]] =
    InvariantCheckWork false 0 0.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_missing_obligation :
  check_invariant_indexed_with_work ia_interval_ops tt 0 [7] [[Some 0]] =
    InvariantCheckWork false 1 1.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_extra_obligation :
  check_invariant_indexed ia_interval_ops tt 0 [7] [[Some 0; None; None]] = false.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_outside_coverage_reference :
  check_invariant_indexed_with_work ia_interval_ops tt 0 [7] [[Some 1; None]] =
    InvariantCheckWork false 1 1.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_omitted_feasible_transition :
  check_invariant_indexed ia_interval_ops tt 0 [7] [[None; None]] = false.
Proof. vm_compute; reflexivity. Qed.

Example ia_rejects_invented_infeasible_transition :
  check_invariant_indexed ia_interval_ops tt 0 [7] [[Some 0; Some 0]] = false.
Proof. vm_compute; reflexivity. Qed.

Definition ia_increasing_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 0;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ a => Some [Some (S a); None] |}.

Example ia_rejects_insufficient_invariant :
  check_invariant_indexed ia_increasing_ops tt 0 [7] [[Some 0; None]] = false.
Proof. vm_compute; reflexivity. Qed.

Example ia_does_not_ignore_nonentry_annotations :
  check_invariant_indexed ia_interval_ops tt 0 [7; 9]
    [[Some 0; None]; [Some 0; None]] = false.
Proof. vm_compute; reflexivity. Qed.

Definition ia_unsupported_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 0;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ _ => None |}.

Example ia_rejects_unsupported_transfer :
  check_invariant_indexed_with_work ia_unsupported_ops tt 0 [7] [[Some 0; None]] =
    InvariantCheckWork false 1 0.
Proof. vm_compute; reflexivity. Qed.

Definition ia_unadmitted_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 0;
     annotation_admitted := fun _ => false;
     annotation_included := Nat.leb;
     derived_successors := fun _ a => Some [Some a; None] |}.

Example ia_checks_state_admission :
  check_invariant_indexed ia_unadmitted_ops tt 0 [7] [[Some 0; None]] = false.
Proof. vm_compute; reflexivity. Qed.

Definition ia_larger_initial_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 8;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ a => Some [Some a; None] |}.

Example ia_checks_initial_inclusion :
  check_invariant_indexed ia_larger_initial_ops tt 0 [7] [[Some 0; None]] = false.
Proof. vm_compute; reflexivity. Qed.

Example ia_arbitrary_array_hole_is_not_an_annotation :
  check_invariant_array ia_interval_ops tt
    (InvariantArrays 0 (PArray.make (count_array_index 1) None)
      (PArray.make (count_array_index 1) (Some [Some 0; None]))) = false.
Proof. vm_compute; reflexivity. Qed.

Example ia_arbitrary_missing_row_is_not_empty_coverage :
  check_invariant_array ia_interval_ops tt
    (InvariantArrays 0 (PArray.make (count_array_index 1) (Some 7))
      (PArray.make (count_array_index 1) None)) = false.
Proof. vm_compute; reflexivity. Qed.

Example ia_arbitrary_array_shape_mismatch :
  check_invariant_array_with_work ia_interval_ops tt
    (InvariantArrays 0 (PArray.make (count_array_index 1) (Some 7))
      (PArray.make (count_array_index 2) (Some [Some 0; None]))) =
    InvariantCheckWork false 0 0.
Proof. vm_compute; reflexivity. Qed.

Example ia_native_wraparound_index_never_resolves {A}
    (a : PArray.array@{count_array_universe} (option A)) :
  invariant_array_lookup a (Z.to_nat Uint63.wB) = None.
Proof.
  apply invariant_array_lookup_no_wrap.
  rewrite Z2Nat.id by (unfold Uint63.wB; discriminate). lia.
Qed.

Example ia_decoder_preserves_annotation_order :
  match invariant_array_of_lists 1 [7; 9] [[Some 0; None]; [Some 1; None]] with
  | Some a =>
      bounded_annotation (invariant_array_evidence a) 0 = Some 7 /\
      bounded_annotation (invariant_array_evidence a) 1 = Some 9 /\
      bounded_annotation (invariant_array_evidence a) 2 = None /\
      coverage_at (invariant_array_evidence a) 1 = Some [Some 1; None]
  | None => False
  end.
Proof. vm_compute; repeat split; reflexivity. Qed.

Definition ia_gamma (a s : nat) := s <= a.
Definition ia_initial (_ : unit) (s : nat) := s = 0.
Definition ia_step (_ : unit) (s t : nat) := t <= s.

(* Neither this theorem nor the general checker theorem has a hypothesis
   asserting that a particular producer found the supplied annotations. *)
Theorem ia_arbitrary_nonleast_certificate_covers_reachable :
  forall s, reachable ia_initial ia_step tt s ->
    exists i a, nth_error [7] i = Some a /\ ia_gamma a s.
Proof.
  eapply (@check_invariant_indexed_sound unit nat nat ia_interval_ops ia_gamma
    ia_initial ia_step).
  - intros [] s H. unfold ia_initial in H. subst. unfold ia_gamma; simpl; lia.
  - intros a b H s Ha. simpl in H. apply Nat.leb_le in H.
    unfold ia_gamma in *. lia.
  - intros [] a outputs s t _ H Ha Hstep.
    simpl in H. inversion H; subst. exists a. split; [now left|].
    unfold ia_gamma, ia_step in *. lia.
  - exact ia_accepts_nonleast.
Qed.

Theorem ia_accepted_certificate_is_strictly_nonleast :
  (exists i a, nth_error [7] i = Some a /\ ia_gamma a 1) /\
  ~ reachable ia_initial ia_step tt 1.
Proof.
  split; [exists 0, 7; split; [reflexivity|unfold ia_gamma; lia]|].
  intro Hr. assert (forall s, reachable ia_initial ia_step tt s -> s = 0) as Hzero.
  { intros s H; induction H; [exact H|unfold ia_step in H0; lia]. }
  specialize (Hzero 1 Hr). discriminate.
Qed.

Print Assumptions check_invariant_array_refines.
Print Assumptions invariant_array_lookup_no_wrap.
Print Assumptions invariant_array_of_lists_annotation.
Print Assumptions invariant_array_of_lists_coverage.
Print Assumptions check_invariant_array_sound.
Print Assumptions checked_invariant_array_prefixed.
Print Assumptions check_invariant_indexed_sound.
Print Assumptions check_invariant_indexed_work_bound.
Print Assumptions check_invariant_indexed_work_exact.
Print Assumptions ia_arbitrary_nonleast_certificate_covers_reachable.
