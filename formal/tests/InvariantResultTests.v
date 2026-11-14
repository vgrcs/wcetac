(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Bool Arith.
From WcetProof Require Import Invariant InvariantResult.
Import ListNotations.
Definition diagnostic_ops (supported:bool) : invariant_interface unit nat :=
 {| initial_annotation:=fun _=>0; annotation_admitted:=fun _=>true;
 annotation_included:=Nat.eqb; derived_successors:=fun _ _=>if supported then Some [] else None |}.
Definition diagnostic_evidence : invariant_evidence nat :=
 {| annotation_count:=1; entry_reference:=0; annotation_at:=fun _=>Some 0; coverage_at:=fun _=>Some [] |}.
Example diagnostic_valid : check_invariant_result (diagnostic_ops true) tt diagnostic_evidence=InvariantValid.
Proof. reflexivity. Qed.
Example diagnostic_unsupported : check_invariant_result (diagnostic_ops false) tt diagnostic_evidence=InvariantUnsupported.
Proof. reflexivity. Qed.
Example diagnostic_missing_coverage : check_invariant_result (diagnostic_ops true) tt
 {| annotation_count:=1;entry_reference:=0;annotation_at:=fun _=>Some 0;coverage_at:=fun _=>None |}=InvariantInvalid.
Proof. reflexivity. Qed.
Example diagnostic_bad_initial : check_invariant_result (diagnostic_ops true) tt
 {| annotation_count:=1;entry_reference:=0;annotation_at:=fun _=>Some 1;coverage_at:=fun _=>Some [] |}=InvariantInvalid.
Proof. reflexivity. Qed.
Example diagnostic_unsupported_not_empty :
 invariant_result_bool (check_invariant_result (diagnostic_ops false) tt diagnostic_evidence)=false.
Proof. reflexivity. Qed.
