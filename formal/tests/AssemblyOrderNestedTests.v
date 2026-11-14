(* SPDX-License-Identifier: BSD-3-Clause
   Independent nested-reset evidence. No producer invocation in these proofs. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValues AssemblyOrderValues
  AssemblyOrderTermination AssemblyOrderSourceTermination AssemblyAffinePotential.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition nested_row pc l0 h0 l1 h1 zero sl ul := OrderValue (ValueState pc
  (register_write (register_write (register_write (fun _ => value_top)
    R0 (SignedInterval l0 h0)) R1 (SignedInterval l1 h1)) R2 (SignedInterval 0 0)) zero) sl ul.
Definition nested_initial flag := nested_row 0 3 3 0 0 flag None None.
Definition nested_source := "outer:;add r1,r2,#5;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer".
Definition nested_rows_0 := [
  nested_row 0 3 3 0 0 false None None;
  nested_row 4 3 3 5 5 false None None;
  nested_row 8 3 3 4 4 false None None;
  nested_row 12 1 3 1 2147483647 false (Some false) (Some false);
  nested_row 4 1 3 1 2147483647 false (Some false) (Some false);
  nested_row 8 1 3 0 2147483647 false (Some false) (Some false);
  nested_row 12 1 3 0 0 true (Some false) (Some false);
  nested_row 16 1 3 0 0 true (Some false) (Some false);
  nested_row 20 0 2 0 0 true (Some false) (Some false);
  nested_row 24 1 2 0 0 false (Some false) (Some false);
  nested_row 0 1 2 0 0 false (Some false) (Some false);
  nested_row 24 0 0 0 0 true (Some false) (Some false);
  nested_row 28 0 0 0 0 true (Some false) (Some false)].
Definition nested_rows_1 := [
  nested_row 0 3 3 0 0 true None None;
  nested_row 4 3 3 5 5 true None None;
  nested_row 8 3 3 4 4 true None None;
  nested_row 12 1 3 1 2147483647 false (Some false) (Some false);
  nested_row 4 1 3 1 2147483647 false (Some false) (Some false);
  nested_row 8 1 3 0 2147483647 false (Some false) (Some false);
  nested_row 12 1 3 0 0 true (Some false) (Some false);
  nested_row 16 1 3 0 0 true (Some false) (Some false);
  nested_row 20 0 2 0 0 true (Some false) (Some false);
  nested_row 24 1 2 0 0 false (Some false) (Some false);
  nested_row 0 1 2 0 0 false (Some false) (Some false);
  nested_row 24 0 0 0 0 true (Some false) (Some false);
  nested_row 28 0 0 0 0 true (Some false) (Some false)].
Definition nested_offsets := [(24,0);(0,0);(20,0);(16,-5);(12,-5);(8,-5);(4,-5);(28,0)].
Definition nested_ranks := [(24,2);(0,1);(20,3);(16,4);(12,5);(8,6);(4,0);(28,0)].
Definition nested_witness := AffineWitness [(R0,5);(R1,1)] nested_offsets 15.
Definition nested_evidence (flag : bool) := OrderTotalEvidence
  (if flag then nested_rows_1 else nested_rows_0) nested_witness nested_ranks 6.
Theorem nested_acceptance flag : order_source_total_check nested_source (nested_initial flag) [4] (nested_evidence flag)=true.
Proof. destruct flag; vm_compute; reflexivity. Qed.
Definition nested_source_guarantee flag := order_source_total_sound nested_source
  (nested_initial flag) [4] (nested_evidence flag) (nested_acceptance flag).
Example nested_understated_bound : order_source_total_check nested_source (nested_initial false) [4]
  (OrderTotalEvidence nested_rows_0 (AffineWitness [(R0,5);(R1,1)] nested_offsets 14) nested_ranks 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example nested_wrong_outer_weight : order_source_total_check nested_source (nested_initial false) [4]
  (OrderTotalEvidence nested_rows_0 (AffineWitness [(R0,4);(R1,1)] nested_offsets 15) nested_ranks 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example nested_missing_reset_row : order_source_total_check nested_source (nested_initial false) [4]
  (OrderTotalEvidence (tl nested_rows_0) nested_witness nested_ranks 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example nested_missing_progress : order_source_total_check nested_source (nested_initial false) [4]
  (OrderTotalEvidence nested_rows_0 nested_witness [] 0)=false.
Proof. vm_compute. reflexivity. Qed.
