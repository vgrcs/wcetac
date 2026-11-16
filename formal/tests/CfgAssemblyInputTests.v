(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import NumericInputWire RegisterIdentity AssemblyValueSemantics
 AssemblyOrderSemantics CfgAssemblyInput CfgInputWire.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope Z_scope.
Example cfg_source_backward_branch : cfg_source_code
 "again:
sub r0, r0, #1
cmp r0, #0
bgt again
"=NumericInputDecoded [(0,OrderBase(LoopSub R0 R0 1));
 (4,OrderBase(LoopCompareZero R0));(8,OrderBranch SignedGT 0)].
Proof. vm_compute;reflexivity. Qed.
Example cfg_source_alias_loading : cfg_source_code "add sl, fp, #1"=
 NumericInputDecoded[(0,OrderBase(LoopAdd SL FP 1))].
Proof. vm_compute;reflexivity. Qed.
Example cfg_source_duplicate_labels : cfg_source_code "a:
a:
add r0, r0, #1"=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example cfg_source_trailing_malformed : cfg_source_code "add r0, r0, #1
add r0, r0,"=NumericInputInvalid.
Proof. vm_compute;reflexivity. Qed.
Example cfg_source_unsupported_instruction : cfg_source_code "mul r0, r0, #2"=NumericInputUnsupported.
Proof. vm_compute;reflexivity. Qed.
Example cfg_source_empty_exit : cfg_source_exit []=0.
Proof. reflexivity. Qed.
