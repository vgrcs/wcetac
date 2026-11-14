(* SPDX-License-Identifier: BSD-3-Clause.
   Bounded expansion below constructs test evidence only, never consumer work. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineProgram
 LocalMachineProgram Invariant CollectingFinite CollectingInvariant CollectingLocalClosure.
Import ListNotations.
Definition invariant_test_program := MachineProgram 0 [MachineMove R0 (MachineConstant 7)].
Definition invariant_test_parameters := LocalMachineParameters 2 (3#2).
Definition test_model := local_machine_model invariant_test_program invariant_test_parameters.
Definition test_entry := fst (collecting_initial_annotation invariant_test_program
 (repeat (SignedInterval (-10) 10) 16)).
Definition test_check := pipeline_local_check test_model [0] test_entry.
Definition invariant_test_children annotation :=
  match pipeline_local_successors test_model [0] annotation with
  | None => []
  | Some outputs => flat_map (fun output => match output with
      | None => [] | Some child => [child] end) outputs
  end.

Fixpoint invariant_test_expand (fuel : nat) (frontier : list collecting_finite_core) :=
  frontier ++ match fuel with
  | O => []
  | S remaining => invariant_test_expand remaining (flat_map invariant_test_children frontier)
  end.

Definition invariant_test_annotations := invariant_test_expand 7 [test_entry].

Fixpoint invariant_test_find_reference output annotations (index : nat) : option nat :=
  match annotations with
  | [] => None
  | annotation :: rest =>
      if collecting_finite_core_leb output annotation then Some index
      else invariant_test_find_reference output rest (S index)
  end.

Definition invariant_test_references annotation :=
  match pipeline_local_successors test_model [0] annotation with
  | None => None
  | Some outputs => Some (map (fun output => match output with
      | None => None
      | Some child => invariant_test_find_reference child invariant_test_annotations 0
      end) outputs)
  end.

Definition invariant_test_evidence : invariant_evidence collecting_finite_core :=
  {| annotation_count := length invariant_test_annotations;
     entry_reference := 0;
     annotation_at := nth_error invariant_test_annotations;
     coverage_at := fun index => match nth_error invariant_test_annotations index with
       | None => None | Some annotation => invariant_test_references annotation end |}.

Definition invariant_test_change_row (evidence : invariant_evidence collecting_finite_core)
    changed references : invariant_evidence collecting_finite_core :=
  {| annotation_count := annotation_count evidence;
     entry_reference := entry_reference evidence;
     annotation_at := annotation_at evidence;
     coverage_at := fun index => if Nat.eqb index changed then Some references
       else coverage_at evidence index |}.

Example clock_free_pipeline_accepts : test_check invariant_test_evidence = true.
Proof. vm_compute. reflexivity. Qed.
Example clock_free_pipeline_requires_both_cache_outcomes :
 coverage_at invariant_test_evidence 0 = Some [Some 1%nat; Some 2%nat].
Proof. vm_compute. reflexivity. Qed.
Example clock_free_pipeline_rejects_omission : test_check
 (invariant_test_change_row invariant_test_evidence 0 [Some 1%nat]) = false.
Proof. vm_compute. reflexivity. Qed.
Example clock_free_pipeline_rejects_false_infeasibility : test_check
 (invariant_test_change_row invariant_test_evidence 0 [None; Some 2%nat]) = false.
Proof. vm_compute. reflexivity. Qed.
Example clock_free_pipeline_rejects_invalid_reference : test_check
 (invariant_test_change_row invariant_test_evidence 0 [Some 999%nat; Some 2%nat]) = false.
Proof. vm_compute. reflexivity. Qed.
Example clock_free_pipeline_rejects_false_terminal : test_check
 (invariant_test_change_row invariant_test_evidence 1 []) = false.
Proof. vm_compute. reflexivity. Qed.
Example clock_free_pipeline_covers_reachable delay state :
 pipeline_local_reachable test_model delay test_entry state ->
 pipeline_local_covered invariant_test_evidence state.
Proof. apply (@pipeline_local_checked_reachable test_model delay [0] test_entry).
 exact clock_free_pipeline_accepts. Qed.
Example clock_free_pipeline_acceptance_does_not_bound_clock core clock other :
 pipeline_local_gamma test_entry (core,clock) <-> pipeline_local_gamma test_entry (core,other).
Proof. apply pipeline_local_clock_independent. Qed.

Definition narrower_entry := fst (collecting_initial_annotation invariant_test_program
 (repeat (SignedInterval 0 0) 16)).
Example clock_free_pipeline_accepts_nonleast_initial_annotation :
 pipeline_local_check test_model [0] narrower_entry invariant_test_evidence = true /\
 collecting_finite_core_leb test_entry narrower_entry = false.
Proof. split; vm_compute; reflexivity. Qed.
