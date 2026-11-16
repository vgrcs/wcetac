(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import NumericInputWire AssemblyLex AssemblyParse AssemblySyntax
 RegisterIdentity AssemblyWordMemory AssemblyMemoryCFG MemoryAssemblySource.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope Z_scope.
Example memory_source_adjacent_bracket : assembly_lex "ldr r2,[r0,#4]"=
 NumericInputDecoded[AsmLexName "ldr";AsmLexName "r2";AsmLexComma;AsmLexLeftBracket;
 AsmLexName "r0";AsmLexComma;AsmLexHash;AsmLexInteger 4;AsmLexRightBracket].
Proof. vm_compute;reflexivity. Qed.
Example memory_source_default_offset : memory_source_load "ldr r2, [r0]"=
 Some[(0,MemoryCfgAccess(WordMemoryInstruction R0 0(WordLoad R2)))].
Proof. vm_compute;reflexivity. Qed.
Example memory_source_negative_offset : memory_source_load "str r1, [sp, #-4]"=
 Some[(0,MemoryCfgAccess(WordMemoryInstruction SP (-4)(WordStore R1)))].
Proof. vm_compute;reflexivity. Qed.
Example memory_source_comment_brackets : memory_source_load "str r1, [r0] @ ] ignored [
ldr r2, [r0]"=Some[(0,MemoryCfgAccess(WordMemoryInstruction R0 0(WordStore R1)));
 (4,MemoryCfgAccess(WordMemoryInstruction R0 0(WordLoad R2)))].
Proof. vm_compute;reflexivity. Qed.
Example memory_source_missing_bracket : memory_source_load "ldr r0, [r1"=None.
Proof. vm_compute;reflexivity. Qed.
Example memory_source_no_writeback : memory_source_load "ldr r0, [r1]!"=None.
Proof. vm_compute;reflexivity. Qed.
Example memory_source_no_postindex : memory_source_load "ldr r0, [r1], #4"=None.
Proof. vm_compute;reflexivity. Qed.
Example memory_source_no_nested_address : memory_source_load "ldr r0, [[r1]]"=None.
Proof. vm_compute;reflexivity. Qed.
Example memory_source_no_register_offset : memory_source_load "ldr r0, [r1, r2]"=None.
Proof. vm_compute;reflexivity. Qed.
Example memory_source_no_numeric_suffix : memory_source_load "ldr r0, [r1, #4x]"=None.
Proof. vm_compute;reflexivity. Qed.
Example memory_source_no_extra_tokens : memory_source_load "ldr r0, [r1] rubbish"=None.
Proof. vm_compute;reflexivity. Qed.
