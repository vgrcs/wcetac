(* SPDX-License-Identifier: BSD-3-Clause
   Assembly input intervals checked independently of product-model proofs. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValues AssemblyOrderValues
  AssemblyLocationPotential AssemblyLocationTermination AssemblyLocationSourceTermination.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition input_row pc l0 h0 l1 h1 l2 h2 zero sl ul := OrderValue (ValueState pc
  (register_write (register_write (register_write (fun _ => value_top)
    R0 (SignedInterval l0 h0)) R1 (SignedInterval l1 h1)) R2 (SignedInterval l2 h2)) zero) sl ul.
Definition input_initial flag := input_row 0 1 3 (-2147483648) 2147483647 1 5 flag None None.
Definition input_source := "outer:;add r1,r2,#0;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer".
Definition input_rows_0 := [
  input_row 0 1 3 (-2147483648) 2147483647 1 5 false None None;
  input_row 4 1 3 1 5 1 5 false None None;
  input_row 8 1 3 0 4 1 5 false None None;
  input_row 12 1 3 0 0 1 5 true (Some false) (Some false);
  input_row 12 1 3 1 4 1 5 false (Some false) (Some false);
  input_row 16 1 3 0 0 1 5 true (Some false) (Some false);
  input_row 4 1 3 1 4 1 5 false (Some false) (Some false);
  input_row 20 0 2 0 0 1 5 true (Some false) (Some false);
  input_row 8 1 3 0 3 1 5 false (Some false) (Some false);
  input_row 24 0 0 0 0 1 5 true (Some false) (Some false);
  input_row 24 1 2 0 0 1 5 false (Some false) (Some false);
  input_row 28 0 0 0 0 1 5 true (Some false) (Some false);
  input_row 0 1 2 0 0 1 5 false (Some false) (Some false)].
Definition input_rows_1 := [
  input_row 0 1 3 (-2147483648) 2147483647 1 5 true None None;
  input_row 4 1 3 1 5 1 5 true None None;
  input_row 8 1 3 0 4 1 5 true None None;
  input_row 12 1 3 0 0 1 5 true (Some false) (Some false);
  input_row 12 1 3 1 2147483647 1 5 false (Some false) (Some false);
  input_row 16 1 3 0 0 1 5 true (Some false) (Some false);
  input_row 4 1 3 1 2147483647 1 5 false (Some false) (Some false);
  input_row 20 0 2 0 0 1 5 true (Some false) (Some false);
  input_row 8 1 3 0 2147483647 1 5 false (Some false) (Some false);
  input_row 24 0 0 0 0 1 5 true (Some false) (Some false);
  input_row 24 1 2 0 0 1 5 false (Some false) (Some false);
  input_row 28 0 0 0 0 1 5 true (Some false) (Some false);
  input_row 0 1 2 0 0 1 5 false (Some false) (Some false)].
Definition input_offsets := [(0,0);(24,0);(8,-5);(20,0);(4,-5);(16,-5);(12,-5);(28,0)].
Definition input_ranks := [(0,1);(24,2);(8,6);(20,3);(16,4);(12,5);(4,0);(28,0)].
Definition input_forms := [(0,[(R0,5)]);(4,[(R1,1);(R0,5)]);(8,[(R1,1);(R0,5)]);(12,[(R1,1);(R0,5)]);(16,[(R1,1);(R0,5)]);(20,[(R1,1);(R0,5)]);(24,[(R1,1);(R0,5)]);(28,[(R1,1);(R0,5)])].
Definition input_witness := LocationWitness input_forms input_offsets 15.
Definition input_evidence (flag : bool) := LocationTotalEvidence
  (if flag then input_rows_1 else input_rows_0) input_witness input_ranks 6.
Theorem input_product_accepted flag : location_source_total_check input_source (input_initial flag) [4] (input_evidence flag)=true.
Proof. destruct flag; vm_compute; reflexivity. Qed.
Definition input_product_source_guarantee flag := location_source_total_sound input_source
  (input_initial flag) [4] (input_evidence flag) (input_product_accepted flag).
Example input_product_understated : location_source_total_check input_source (input_initial false) [4]
  (LocationTotalEvidence input_rows_0 (LocationWitness input_forms input_offsets 14) input_ranks 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example input_product_changed_limit : location_source_total_check input_source
  (input_row 0 1 3 (-2147483648) 2147483647 1 6 false None None) [4] (input_evidence false)=false.
Proof. vm_compute. reflexivity. Qed.
