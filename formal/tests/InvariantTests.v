(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith ZArith Lia.
From WcetProof Require Import Invariant Certificate.
Import ListNotations.
Open Scope nat_scope.

Definition interval_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 0;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ a => Some [Some a; None] |}.

Definition one_annotation (upper : nat) (refs : list (option nat))
    : invariant_evidence nat :=
  {| annotation_count := 1;
     entry_reference := 0;
     annotation_at := fun i => if Nat.eqb i 0 then Some upper else None;
     coverage_at := fun i => if Nat.eqb i 0 then Some refs else None |}.

Definition nonleast_evidence := one_annotation 7 [Some 0; None].

Example accepts_nonleast_invariant :
  check_invariant interval_ops tt nonleast_evidence = true.
Proof. vm_compute. reflexivity. Qed.

Example instrumented_nonleast_visits_infeasible_slot :
  check_invariant_with_work interval_ops tt nonleast_evidence = InvariantCheckWork true 1 2.
Proof. vm_compute. reflexivity. Qed.

Example instrumented_missing_reference_stops_at_boundary :
  check_invariant_with_work interval_ops tt (one_annotation 7 [Some 0]) = InvariantCheckWork false 1 1.
Proof. vm_compute. reflexivity. Qed.

Example instrumented_invalid_reference_counts_examined_slot :
  check_invariant_with_work interval_ops tt (one_annotation 7 [Some 1; None]) = InvariantCheckWork false 1 1.
Proof. vm_compute. reflexivity. Qed.

Example rejects_missing_obligation :
  check_invariant interval_ops tt (one_annotation 7 [Some 0]) = false.
Proof. vm_compute. reflexivity. Qed.

Example rejects_extra_obligation :
  check_invariant interval_ops tt (one_annotation 7 [Some 0; None; None]) = false.
Proof. vm_compute. reflexivity. Qed.

Example rejects_outside_coverage_reference :
  check_invariant interval_ops tt (one_annotation 7 [Some 1; None]) = false.
Proof. vm_compute. reflexivity. Qed.

Example rejects_omitted_feasible_successor :
  check_invariant interval_ops tt (one_annotation 7 [None; None]) = false.
Proof. vm_compute. reflexivity. Qed.

Example rejects_invented_infeasible_successor :
  check_invariant interval_ops tt (one_annotation 7 [Some 0; Some 0]) = false.
Proof. vm_compute. reflexivity. Qed.

Definition increasing_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 0;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ a => Some [Some (S a); None] |}.

Example rejects_insufficient_invariant :
  check_invariant increasing_ops tt nonleast_evidence = false.
Proof. vm_compute. reflexivity. Qed.

Definition unsupported_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 0;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ _ => None |}.

Example rejects_unsupported_transfer :
  check_invariant unsupported_ops tt nonleast_evidence = false.
Proof. vm_compute. reflexivity. Qed.

Example instrumented_unsupported_transfer :
  check_invariant_with_work unsupported_ops tt nonleast_evidence = InvariantCheckWork false 1 0.
Proof. vm_compute. reflexivity. Qed.

Print Assumptions check_invariant_with_work_refines.
Print Assumptions check_invariant_with_work_exact.

Definition larger_initial_ops : invariant_interface unit nat :=
  {| initial_annotation := fun _ => 8;
     annotation_admitted := fun _ => true;
     annotation_included := Nat.leb;
     derived_successors := fun _ a => Some [Some a; None] |}.

Example rejects_insufficient_initial_invariant :
  check_invariant larger_initial_ops tt nonleast_evidence = false.
Proof. vm_compute. reflexivity. Qed.

Definition natural_gamma (a s : nat) := s <= a.
Definition zero_initial (_ : unit) (s : nat) := s = 0.
Definition nonincreasing_step (_ : unit) (s t : nat) := t <= s.

Theorem interval_instance_is_sound :
  forall s,
    reachable zero_initial nonincreasing_step tt s ->
    covered natural_gamma nonleast_evidence s.
Proof.
  apply (@check_invariant_sound unit nat nat interval_ops natural_gamma
    zero_initial nonincreasing_step).
  - intros [] s H. unfold zero_initial in H. subst. unfold natural_gamma. simpl. lia.
  - intros a b H s Ha. simpl in H. apply Nat.leb_le in H.
    unfold natural_gamma in *. lia.
  - intros [] a outputs s t _ H Ha Hstep.
    simpl in H. inversion H; subst.
    exists a. split; [now left | unfold natural_gamma, nonincreasing_step in *; lia].
  - exact accepts_nonleast_invariant.
Qed.

Theorem accepted_invariant_is_strictly_nonleast :
  covered natural_gamma nonleast_evidence 1 /\
  ~ reachable zero_initial nonincreasing_step tt 1.
Proof.
  split.
  - exists 0, 7. split; [reflexivity | unfold natural_gamma; lia].
  - intro Hreachable.
    assert (forall s, reachable zero_initial nonincreasing_step tt s -> s = 0)
      as Hzero.
    { intros s H. induction H.
      - exact H.
      - unfold nonincreasing_step in H0. lia. }
    specialize (Hzero 1 Hreachable). discriminate.
Qed.

Print Assumptions check_invariant_sound.
Print Assumptions interval_instance_is_sound.

Example accepts_overstated_charge : check_charge 3 4 = true.
Proof. vm_compute. reflexivity. Qed.

Example rejects_understated_charge : check_charge 4 3 = false.
Proof. vm_compute. reflexivity. Qed.

Example rejects_negative_charge : check_charge (-2) (-1) = false.
Proof. vm_compute. reflexivity. Qed.

Definition clock_step (s charge t : Z) := t = (s + charge)%Z.

Lemma clock_step_charge_sound s charge t :
  clock_step s charge t -> (t - s <= charge)%Z.
Proof. unfold clock_step. lia. Qed.

Example calculated_two_step_history :
  calculated_path clock_step 0%Z [12%Z; 1%Z] 13%Z.
Proof.
  eapply calculated_cons with (u := 12%Z); [reflexivity|].
  eapply calculated_cons with (u := 13%Z); [reflexivity|].
  apply calculated_refl.
Qed.

(* No claim about actual per-response differences is used in composition. *)
Example whole_history_charge_bound : (7 <= 13)%Z.
Proof.
  eapply (@bound_from_covering_history Z Z clock_step (fun z => z)
    (fun z => z) clock_step_charge_sound 0%Z [12%Z; 1%Z] 13%Z).
  - exact calculated_two_step_history.
  - lia.
  - simpl. lia.
Qed.
