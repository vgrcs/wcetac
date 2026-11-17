(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import MemoryCountWork AssemblyMemoryPotentialTests
 AssemblyMemoryCFGTests PotentialLookup.
Import ListNotations.
Open Scope Z_scope.
Definition measured_memory_potential upper :=
 memory_potential_work memory_cfg_test_problem memory_cfg_test_evidence
 (indexed_site [0;4]) [] (indexed_offset memory_test_offsets) upper.
Definition measured_memory_progress cap :=
 memory_progress_work memory_cfg_test_problem memory_cfg_test_evidence
 (indexed_site [0;4]) (indexed_offset []) cap.
Example measured_memory_bound_accepted : fst (measured_memory_potential 2)=true.
Proof. vm_compute. reflexivity. Qed.
Example measured_memory_bound_understated : fst (measured_memory_potential 1)=false.
Proof. vm_compute. reflexivity. Qed.
Example measured_memory_progress_accepted : fst (measured_memory_progress 0)=true.
Proof. vm_compute. reflexivity. Qed.
Example measured_memory_progress_cap_rejected : fst (measured_memory_progress (-1))=false.
Proof. vm_compute. reflexivity. Qed.
