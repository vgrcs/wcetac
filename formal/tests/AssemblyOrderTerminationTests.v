(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyOrderValues AssemblyOrderSemantics AssemblyOrderPotential AssemblyOrderProgress
  AssemblyOrderTermination AssemblyOrderSourceCount AssemblyOrderSourceTermination
  AssemblyOrderProgressInference AssemblyOrderSourceTotalInference AssemblyAffinePotential.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition term_row pc lo hi zero sl ul := OrderValue (ValueState pc
  (register_write (fun _ => value_top) R0 (SignedInterval lo hi)) zero) sl ul.
Definition term_source := "loop:;add r0,r0,#1;cmp r0,#5;blt loop".
Definition term_initial := term_row 0 0 0 false None None.
Definition term_rows := [term_row 0 0 4 false None None;term_row 4 1 5 false None None;
  term_row 8 1 4 false (Some true) (Some true);term_row 8 5 5 true (Some false) (Some false);
  term_row 12 5 5 true (Some false) (Some false)].
Definition term_witness := AffineWitness [(R0,-1)] [(0,5);(4,5);(8,5);(12,5)] 5.
Definition term_ranks := [(4,2);(8,1)].
Definition term_evidence := OrderTotalEvidence term_rows term_witness term_ranks 2.
Example ordering_termination_accepted : order_source_total_check term_source term_initial [0] term_evidence=true.
Proof. vm_compute. reflexivity. Qed.
Example ordering_zero_ranks_rejected : order_source_total_check term_source term_initial [0]
  (OrderTotalEvidence term_rows term_witness [] 2)=false.
Proof. vm_compute. reflexivity. Qed.
Example ordering_small_cap_rejected : order_source_total_check term_source term_initial [0]
  (OrderTotalEvidence term_rows term_witness term_ranks 1)=false.
Proof. vm_compute. reflexivity. Qed.
Example ordering_negative_cap_rejected : order_source_total_check term_source term_initial [0]
  (OrderTotalEvidence term_rows term_witness term_ranks (-1))=false.
Proof. vm_compute. reflexivity. Qed.
Example ordering_nonleast_rank_accepted : order_source_total_check term_source term_initial [0]
  (OrderTotalEvidence term_rows term_witness [(0,3);(4,7);(8,5);(12,2)] 7)=true.
Proof. vm_compute. reflexivity. Qed.
Definition uncounted_source := "loop:;cmp r0,#0;bge loop;add r1,r1,#0".
Definition uncounted_rows := [term_initial;term_row 0 0 0 true (Some false) (Some false);
  term_row 4 0 0 true (Some false) (Some false)].
Definition zero_witness := AffineWitness [] [] 0.
Example uncounted_cycle_prefix_accepted : order_source_count_check uncounted_source term_initial [8]
  (OrderCountEvidence uncounted_rows zero_witness)=true.
Proof. vm_compute. reflexivity. Qed.
Example uncounted_cycle_termination_rejected : order_source_total_check uncounted_source term_initial [8]
  (OrderTotalEvidence uncounted_rows zero_witness [(0,1);(4,0)] 1)=false.
Proof. vm_compute. reflexivity. Qed.
Example executable_exit_rejected : order_progress_check
  (fun _ => Some (OrderBranch SignedLT 0)) 0 [] [] [] 0=false.
Proof. reflexivity. Qed.
Example invalid_target_is_not_exit : order_total_check
  (fun pc => if pc =? 0 then Some (OrderBranch SignedLT 100) else None) 4
  (term_row 0 0 0 false (Some true) (Some true))
  [term_row 0 0 0 false (Some true) (Some true);term_row 100 0 0 false (Some true) (Some true)]
  [0] [] [(0,1)] 1 [] 0=false.
Proof. vm_compute. reflexivity. Qed.
