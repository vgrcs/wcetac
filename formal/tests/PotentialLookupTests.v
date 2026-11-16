(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import PotentialLookup OrderCountLookup MemoryCountLookup
 CfgFiniteCertificateTests AssemblyOrderIndexedTotal AssemblyOrderTests
 CfgProgressAccountingTests RegisterIdentity.
Import ListNotations.
Local Open Scope Z_scope.
Example duplicate_offset_first : indexed_offset [(4,7);(4,99)] 4=7.
Proof. reflexivity. Qed.
Example absent_offset_zero : indexed_offset [(4,7)] 8=0.
Proof. reflexivity. Qed.
Example sparse_negative_offset : indexed_offset [(-4,-7);(4294967292,9)] (-4)= -7.
Proof. reflexivity. Qed.
Example duplicate_sites : indexed_site [4;4;4294967292] 4=true.
Proof. reflexivity. Qed.
Example absent_site : indexed_site [4;4;4294967292] 8=false.
Proof. reflexivity. Qed.
Example indexed_count_preserves_first_offsets :
 order_indexed_total_check order_up_program 12 (order_test_initial 0 0) order_up_rows 0 cfg_fixture_value_refs
 [0;0] [(R0,-1)] (order_up_offsets++[(0,1000000)]) 5 cfg_up_progress_ranks 2=true.
Proof. vm_compute; reflexivity. Qed.
Example indexed_count_wrong_offset_rejected :
 order_indexed_total_check order_up_program 12 (order_test_initial 0 0) order_up_rows 0 cfg_fixture_value_refs
 [0] [(R0,-1)] ((0,-1000000)::order_up_offsets) 5 cfg_up_progress_ranks 2=false.
Proof. vm_compute; reflexivity. Qed.
Example memory_lookup_exact_even_invalid p evidence sites terms offsets upper ranks cap :
 memory_lookup_total_check p evidence sites terms offsets upper ranks cap=
 AssemblyMemoryProgress.memory_total_check p evidence sites terms offsets upper ranks cap.
Proof. apply memory_lookup_total_reference. Qed.
