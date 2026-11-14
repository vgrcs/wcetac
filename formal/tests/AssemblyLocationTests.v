(* SPDX-License-Identifier: BSD-3-Clause
   Location-varying potential for an unknown incoming inner counter. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValues AssemblyOrderValues
  AssemblyLocationPotential AssemblyLocationTermination AssemblyLocationSourceTermination.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition loc_row pc l0 h0 l1 h1 zero sl ul := OrderValue (ValueState pc
  (register_write (register_write (register_write (fun _ => value_top)
    R0 (SignedInterval l0 h0)) R1 (SignedInterval l1 h1)) R2 (SignedInterval 0 0)) zero) sl ul.
Definition loc_initial flag := loc_row 0 3 3 (-2147483648) 2147483647 flag None None.
Definition loc_source := "outer:;add r1,r2,#5;inner:;sub r1,r1,#1;cmp r1,#0;bgt inner;sub r0,r0,#1;cmp r0,#0;bgt outer".
Definition loc_rows_0 := [
  loc_row 0 3 3 (-2147483648) 2147483647 false None None;
  loc_row 4 3 3 5 5 false None None;
  loc_row 8 3 3 4 4 false None None;
  loc_row 12 1 3 1 2147483647 false (Some false) (Some false);
  loc_row 4 1 3 1 2147483647 false (Some false) (Some false);
  loc_row 8 1 3 0 2147483647 false (Some false) (Some false);
  loc_row 12 1 3 0 0 true (Some false) (Some false);
  loc_row 16 1 3 0 0 true (Some false) (Some false);
  loc_row 20 0 2 0 0 true (Some false) (Some false);
  loc_row 24 1 2 0 0 false (Some false) (Some false);
  loc_row 0 1 2 0 0 false (Some false) (Some false);
  loc_row 24 0 0 0 0 true (Some false) (Some false);
  loc_row 28 0 0 0 0 true (Some false) (Some false)].
Definition loc_rows_1 := [
  loc_row 0 3 3 (-2147483648) 2147483647 true None None;
  loc_row 4 3 3 5 5 true None None;
  loc_row 8 3 3 4 4 true None None;
  loc_row 12 1 3 1 2147483647 false (Some false) (Some false);
  loc_row 4 1 3 1 2147483647 false (Some false) (Some false);
  loc_row 8 1 3 0 2147483647 false (Some false) (Some false);
  loc_row 12 1 3 0 0 true (Some false) (Some false);
  loc_row 16 1 3 0 0 true (Some false) (Some false);
  loc_row 20 0 2 0 0 true (Some false) (Some false);
  loc_row 24 1 2 0 0 false (Some false) (Some false);
  loc_row 0 1 2 0 0 false (Some false) (Some false);
  loc_row 24 0 0 0 0 true (Some false) (Some false);
  loc_row 28 0 0 0 0 true (Some false) (Some false)].
Definition loc_offsets := [(24,0);(0,0);(20,0);(16,-5);(12,-5);(8,-5);(4,-5);(28,0)].
Definition loc_ranks := [(24,2);(0,1);(20,3);(16,4);(12,5);(8,6);(4,0);(28,0)].
Definition loc_forms := [(0,[(R0,5)]);(4,[(R1,1);(R0,5)]);(8,[(R1,1);(R0,5)]);(12,[(R1,1);(R0,5)]);(16,[(R1,1);(R0,5)]);(20,[(R1,1);(R0,5)]);(24,[(R1,1);(R0,5)]);(28,[(R1,1);(R0,5)])].
Definition loc_witness := LocationWitness loc_forms loc_offsets 15.
Definition loc_evidence (flag : bool) := LocationTotalEvidence
  (if flag then loc_rows_1 else loc_rows_0) loc_witness loc_ranks 6.
Theorem location_unknown_inner_accepted flag : location_source_total_check loc_source (loc_initial flag) [4] (loc_evidence flag)=true.
Proof. destruct flag; vm_compute; reflexivity. Qed.
Definition location_unknown_inner_guarantee flag := location_source_total_sound loc_source
  (loc_initial flag) [4] (loc_evidence flag) (location_unknown_inner_accepted flag).
Example location_wrong_entry_coefficients : location_source_total_check loc_source (loc_initial false) [4]
  (LocationTotalEvidence loc_rows_0 (LocationWitness ((0,[(R0,5);(R1,1)])::loc_forms) loc_offsets 15) loc_ranks 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example location_bound_too_small : location_source_total_check loc_source (loc_initial false) [4]
  (LocationTotalEvidence loc_rows_0 (LocationWitness loc_forms loc_offsets 14) loc_ranks 6)=false.
Proof. vm_compute. reflexivity. Qed.
Example location_missing_successor : location_source_total_check loc_source (loc_initial false) [4]
  (LocationTotalEvidence (tl loc_rows_0) loc_witness loc_ranks 6)=false.
Proof. vm_compute. reflexivity. Qed.
