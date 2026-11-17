(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import Word32 AssemblyValues AssemblyOrderValues
 AssemblyOrderSemantics OrderCountWork.
Import ListNotations.
Local Open Scope Z_scope.
Definition work_row := OrderValue (ValueState 0 (fun _ => SignedInterval 0 0) false) None None.
Definition work_branch (_:Z) := Some (OrderBranch SignedLT 8).
Definition work_offset (pc:Z) := if pc =? 0 then 1 else 0.
Example work_uncertain_successors :
 order_potential_row_work work_branch (fun _=>true) [] work_offset work_row = (true,10%nat).
Proof. vm_compute. reflexivity. Qed.
Example work_bad_inequality :
 order_potential_row_work work_branch (fun _=>true) [] (fun _=>0) work_row = (false,3%nat).
Proof. vm_compute. reflexivity. Qed.
Example work_two_rows :
 order_potential_rows_work work_branch (fun _=>true) [] work_offset [work_row;work_row] = (true,23%nat).
Proof. vm_compute. reflexivity. Qed.
Example work_rejected_suffix :
 order_potential_rows_work work_branch (fun _=>true) [] (fun _=>0) [work_row;work_row] = (false,4%nat).
Proof. vm_compute. reflexivity. Qed.
Example work_terminal :
 order_potential_row_work (fun _=>None) (fun _=>true) [] (fun _=>0) work_row = (true,1%nat).
Proof. reflexivity. Qed.

Example progress_counted_site :
 order_progress_row_work work_branch (fun _=>true) work_offset 1 work_row = (true,1%nat).
Proof. vm_compute. reflexivity. Qed.
Example progress_unknown_flags :
 order_progress_row_work work_branch (fun _=>false) work_offset 1 work_row = (true,10%nat).
Proof. vm_compute. reflexivity. Qed.
Example progress_nondecreasing_rejected :
 order_progress_row_work work_branch (fun _=>false) (fun _=>0) 1 work_row = (false,3%nat).
Proof. vm_compute. reflexivity. Qed.
Definition work_exit_program pc := if pc =? 0 then work_branch pc else None.
Example progress_full_success :
 order_progress_work work_exit_program 8 [work_row;work_row]
   (fun _=>false) work_offset 1 = (true,23%nat).
Proof. vm_compute. reflexivity. Qed.
Example progress_false_exit_rejected :
 order_progress_work work_exit_program 0 [work_row]
   (fun _=>false) work_offset 1 = (false,12%nat).
Proof. vm_compute. reflexivity. Qed.
Example progress_negative_cap_rejected :
 order_progress_work work_exit_program 8 [work_row]
   (fun _=>false) work_offset (-1) = (false,11%nat).
Proof. vm_compute. reflexivity. Qed.
Example potential_initial_bound :
 order_potential_work work_branch work_row [work_row;work_row]
   (fun _=>true) [] work_offset 1 = (true,23%nat).
Proof. vm_compute. reflexivity. Qed.
Example potential_understated_initial_bound :
 order_potential_work work_branch work_row [work_row;work_row]
   (fun _=>true) [] work_offset 0 = (false,23%nat).
Proof. vm_compute. reflexivity. Qed.
