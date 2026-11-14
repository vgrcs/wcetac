(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderSource AssemblyOrderSourceCount
  AssemblyOrderSourceInference AssemblyAffinePotential.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition ordered_initial lo hi := OrderValue (ValueState 0
  (register_write (fun _ => value_top) R0 (SignedInterval lo hi)) false) None None.
Definition ordered_bound text lo hi sites := option_map (fun e => affine_witness_upper (order_count_witness e))
  (order_source_count_analyze 30 256 20 text (ordered_initial lo hi) sites).
Example ordered_source_up : ordered_bound "loop:;add r0,r0,#1;cmp r0,#5;blt loop" 0 0 [0]=Some 5.
Proof. vm_compute. reflexivity. Qed.
Example ordered_source_down : ordered_bound "loop:;sub r0,r0,#1;cmp r0,#2;bgt loop" 7 7 [0]=Some 5.
Proof. vm_compute. reflexivity. Qed.
Example ordered_source_negative : ordered_bound "loop:;add r0,r0,#1;cmp r0,#0;blt loop" (-3) (-3) [0]=Some 3.
Proof. vm_compute. reflexivity. Qed.
Example ordered_source_unsigned : ordered_bound "loop:;add r0,r0,#1;cmp r0,#5;blo loop" 0 0 [0]=Some 5.
Proof. vm_compute. reflexivity. Qed.
Example ordered_source_scaled : ordered_bound "loop:;sub r0,r0,#1;cmp r0,#0;bgt loop" 3 3 [0;4]=Some 6.
Proof. vm_compute. reflexivity. Qed.
Example ordered_decode_all : order_load_source "blt done;ble done;bge done;bgt done;blo done;bls done;bhs done;bhi done;done:" =
  Some [(0,OrderBranch SignedLT 32);(4,OrderBranch SignedLE 32);(8,OrderBranch SignedGE 32);
    (12,OrderBranch SignedGT 32);(16,OrderBranch UnsignedLO 32);(20,OrderBranch UnsignedLS 32);
    (24,OrderBranch UnsignedHS 32);(28,OrderBranch UnsignedHI 32)].
Proof. vm_compute. reflexivity. Qed.
Example ordered_duplicate_label : order_load_source "loop:;loop:;blt loop"=None.
Proof. vm_compute. reflexivity. Qed.
Example ordered_missing_target : order_load_source "blt absent"=None.
Proof. vm_compute. reflexivity. Qed.
Example ordered_register_compare_unsupported : order_load_source "cmp r0,r1;blt done;done:"=None.
Proof. vm_compute. reflexivity. Qed.
Example ordered_bad_literal : order_load_source "cmp r0,#4294967296;blt done;done:"=None.
Proof. vm_compute. reflexivity. Qed.
