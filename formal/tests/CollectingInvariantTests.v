(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   These small certificates are produced by an UNTRUSTED test generator.
   Fuel expansion and searches occur only in fixture construction. The
   consumer checks immutable annotations and supplied coverage references;
   its successor generation is the actual collecting machine transformer.
   List lookups here are test adapters, not the production array refinement.
   Acceptance below is invariant coverage, not a full WCET result. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
  MachineRoundCore MachineProgram Invariant CollectingFinite CollectingProgram
  LocalMachineProgram CollectingInvariant.
Import ListNotations.

Definition invariant_test_program :=
  MachineProgram 0 [MachineMove R0 (MachineConstant 7)].
Definition invariant_test_parameters := LocalMachineParameters 2 (3#2).
Definition invariant_test_required_registers := repeat (SignedInterval 0 0) 16.
Definition invariant_test_wide_registers := repeat (SignedInterval (-10) 10) 16.
Definition invariant_test_entry :=
  collecting_initial_annotation invariant_test_program invariant_test_wide_registers.
Definition invariant_test_ops := collecting_invariant_operations invariant_test_program
  invariant_test_parameters invariant_test_required_registers.

Definition invariant_test_children annotation :=
  match collecting_annotation_successors invariant_test_program invariant_test_parameters annotation with
  | None => []
  | Some outputs => flat_map (fun output => match output with
      | None => [] | Some child => [child] end) outputs
  end.

Fixpoint invariant_test_expand (fuel : nat) (frontier : list collecting_annotation) :=
  frontier ++ match fuel with
  | O => []
  | S remaining => invariant_test_expand remaining (flat_map invariant_test_children frontier)
  end.

Definition invariant_test_annotations := invariant_test_expand 5 [invariant_test_entry].

Fixpoint invariant_test_find_reference output annotations (index : nat) : option nat :=
  match annotations with
  | [] => None
  | annotation :: rest =>
      if collecting_annotation_leb output annotation then Some index
      else invariant_test_find_reference output rest (S index)
  end.

Definition invariant_test_references annotation :=
  match collecting_annotation_successors invariant_test_program invariant_test_parameters annotation with
  | None => None
  | Some outputs => Some (map (fun output => match output with
      | None => None
      | Some child => invariant_test_find_reference child invariant_test_annotations 0
      end) outputs)
  end.

Definition invariant_test_evidence : invariant_evidence collecting_annotation :=
  {| annotation_count := length invariant_test_annotations;
     entry_reference := 0;
     annotation_at := nth_error invariant_test_annotations;
     coverage_at := fun index => match nth_error invariant_test_annotations index with
       | None => None | Some annotation => invariant_test_references annotation end |}.

Definition invariant_test_change_row (evidence : invariant_evidence collecting_annotation)
    changed references : invariant_evidence collecting_annotation :=
  {| annotation_count := annotation_count evidence;
     entry_reference := entry_reference evidence;
     annotation_at := annotation_at evidence;
     coverage_at := fun index => if Nat.eqb index changed then Some references
       else coverage_at evidence index |}.

Definition invariant_test_change_annotation (evidence : invariant_evidence collecting_annotation)
    changed replace : invariant_evidence collecting_annotation :=
  {| annotation_count := annotation_count evidence;
     entry_reference := entry_reference evidence;
     annotation_at := fun index => match annotation_at evidence index with
       | None => None
       | Some annotation => Some (if Nat.eqb index changed then replace annotation else annotation)
       end;
     coverage_at := coverage_at evidence |}.

Example invariant_fixture_has_ten_explicit_annotations :
  annotation_count invariant_test_evidence = 10%nat.
Proof. vm_compute. reflexivity. Qed.

Example invariant_fixture_covers_both_first_fetch_outcomes :
  coverage_at invariant_test_evidence 0 = Some [Some 1%nat; Some 2%nat].
Proof. vm_compute. reflexivity. Qed.

Example invariant_accepts_generated_nonleast_annotation :
  check_invariant invariant_test_ops tt invariant_test_evidence = true.
Proof. vm_compute. reflexivity. Qed.

Example invariant_nonleast_entry_is_strictly_wider_than_required :
  collecting_annotation_leb
    (collecting_initial_annotation invariant_test_program invariant_test_required_registers)
    invariant_test_entry = true /\
  collecting_annotation_leb invariant_test_entry
    (collecting_initial_annotation invariant_test_program invariant_test_required_registers) = false.
Proof. split; vm_compute; reflexivity. Qed.

Example invariant_rejects_omitted_fetch_successor :
  check_invariant invariant_test_ops tt
    (invariant_test_change_row invariant_test_evidence 0 [Some 1%nat]) = false.
Proof. vm_compute. reflexivity. Qed.

Example invariant_rejects_out_of_bounds_coverage_reference :
  check_invariant invariant_test_ops tt
    (invariant_test_change_row invariant_test_evidence 0 [Some 999%nat; Some 2%nat]) = false.
Proof. vm_compute. reflexivity. Qed.

Example invariant_rejects_wrong_pipeline_case_reference :
  check_invariant invariant_test_ops tt
    (invariant_test_change_row invariant_test_evidence 0 [Some 2%nat; Some 2%nat]) = false.
Proof. vm_compute. reflexivity. Qed.

Example invariant_rejects_false_infeasibility :
  check_invariant invariant_test_ops tt
    (invariant_test_change_row invariant_test_evidence 0 [None; Some 2%nat]) = false.
Proof. vm_compute. reflexivity. Qed.

Example invariant_live_pipeline_at_source_exit_is_not_terminal :
  match annotation_at invariant_test_evidence 1 with
  | None => False
  | Some annotation =>
      collecting_finite_next_issue (fst annotation) = 1%nat /\
      collecting_finite_fetch_pc (fst annotation) = 4%Z /\
      collecting_program_terminal invariant_test_program
        (collecting_finite_core_meaning (fst annotation)) = false
  end.
Proof. repeat split; vm_compute; reflexivity. Qed.

Example invariant_rejects_false_terminal_coverage_row :
  check_invariant invariant_test_ops tt
    (invariant_test_change_row invariant_test_evidence 1 []) = false.
Proof. vm_compute. reflexivity. Qed.

Example invariant_rejects_understated_successor_clock :
  check_invariant invariant_test_ops tt
    (invariant_test_change_annotation invariant_test_evidence 1
      (fun annotation => (fst annotation, 0%Q))) = false.
Proof. vm_compute. reflexivity. Qed.

Example invariant_rejects_changed_independent_service_delay :
  check_invariant
    (collecting_invariant_operations invariant_test_program (LocalMachineParameters 2 3)
      invariant_test_required_registers) tt invariant_test_evidence = false.
Proof. vm_compute. reflexivity. Qed.

Example invariant_rejects_changed_independent_program_effect :
  check_invariant
    (collecting_invariant_operations
      (MachineProgram 0 [MachineMove R0 (MachineConstant 9)])
      invariant_test_parameters invariant_test_required_registers)
    tt invariant_test_evidence = false.
Proof. vm_compute. reflexivity. Qed.

Example invariant_work_visits_every_annotation_once :
  invariant_annotation_visits
    (check_invariant_with_work invariant_test_ops tt invariant_test_evidence) = 10%nat /\
  invariant_coverage_visits
    (check_invariant_with_work invariant_test_ops tt invariant_test_evidence) = 9%nat.
Proof. split; vm_compute; reflexivity. Qed.

Example invariant_generated_evidence_covers_every_reachable_local_state state :
  collecting_program_reachable invariant_test_program invariant_test_parameters
    invariant_test_required_registers state ->
  covered collecting_annotation_gamma invariant_test_evidence state.
Proof.
  apply collecting_checked_invariant_sound.
  exact invariant_accepts_generated_nonleast_annotation.
Qed.

Print Assumptions invariant_accepts_generated_nonleast_annotation.
Print Assumptions invariant_generated_evidence_covers_every_reachable_local_state.
