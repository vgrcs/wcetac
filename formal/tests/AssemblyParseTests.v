(* SPDX-License-Identifier: BSD-3-Clause. Verified parser/loader composition. *)
From Stdlib Require Import List String Ascii ZArith.
From WcetProof Require Import NumericInputWire AssemblySyntax AssemblyLex
  AssemblyParse AssemblyLayout MachineInstructions MachineProgram RegisterIdentity WordShifts.
Import ListNotations.
Local Open Scope string_scope.
Local Open Scope Z_scope.

Definition ap_newline := String (ascii_of_nat 10) "".
Definition ap_crlf := String (ascii_of_nat 13) ap_newline.
Definition ap_move := AsmCommand "mov" [AsmName "r0";AsmImmediate 7].
Definition ap_add := AsmCommand "add" [AsmName "r1";AsmName "r0";AsmImmediate 3].
Definition ap_source := ".text;.align 2;.global main;.type main,%function;main:;mov r0,#7;add r1,r0,#3".
Definition ap_statements := [AsmCommand ".text" [];AsmCommand ".align" [AsmInteger 2];
  AsmCommand ".global" [AsmName "main"];
  AsmCommand ".type" [AsmName "main";AsmName "%function"];
  AsmLabel "main";ap_move;ap_add].
Definition ap_load base entry source := match assembly_parse_source source with
| NumericInputDecoded statements=>assembly_load base entry statements
| NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end.

Example ap_empty : assembly_parse_source ""=NumericInputDecoded [].
Proof. vm_compute; reflexivity. Qed.
Example ap_empty_statement_lines : assembly_parse_source ";;;;"=NumericInputDecoded [].
Proof. vm_compute; reflexivity. Qed.
Example ap_no_trailing_newline : assembly_parse_source "mov r0,#7"=NumericInputDecoded [ap_move].
Proof. vm_compute; reflexivity. Qed.
Example ap_trailing_newline : assembly_parse_source ("mov r0,#7"++ap_newline)=NumericInputDecoded [ap_move].
Proof. vm_compute; reflexivity. Qed.
Example ap_carriage_return_newline : assembly_parse_source ("main:"++ap_crlf++"mov r0,#7"++ap_crlf)=
  NumericInputDecoded [AsmLabel "main";ap_move].
Proof. vm_compute; reflexivity. Qed.
Example ap_spaces_tabs : assembly_parse_source (String (ascii_of_nat 9) " mov r0 , #7 ")=NumericInputDecoded [ap_move].
Proof. vm_compute; reflexivity. Qed.
Example ap_comment_at_end : assembly_parse_source "mov r0,#7 @ ignored ; add r1,r0,#3"=NumericInputDecoded [ap_move].
Proof. vm_compute; reflexivity. Qed.
Example ap_comment_followed_by_code : assembly_parse_source
  ("@ ignored ; mov r0,#0"++ap_newline++"mov r0,#7")=NumericInputDecoded [ap_move].
Proof. vm_compute; reflexivity. Qed.
Example ap_comments_do_not_join_statements : assembly_parse_source
  ("mov r0,#7 @comment"++ap_newline++"add r1,r0,#3")=NumericInputDecoded [ap_move;ap_add].
Proof. vm_compute; reflexivity. Qed.
Example ap_semicolon_is_separator : assembly_parse_source "mov r0,#7;add r1,r0,#3"=
  NumericInputDecoded [ap_move;ap_add].
Proof. vm_compute; reflexivity. Qed.
Example ap_label_requires_statement_end : assembly_parse_source "main: mov r0,#7"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_label_semicolon : assembly_parse_source "main:;mov r0,#7"=NumericInputDecoded[AsmLabel "main";ap_move].
Proof. vm_compute; reflexivity. Qed.
Example ap_metadata_and_source : assembly_parse_source ap_source=NumericInputDecoded ap_statements.
Proof. vm_compute; reflexivity. Qed.
Example ap_shift_immediate : assembly_parse_source "mov r0,r1,lsl #2"=
  NumericInputDecoded[AsmCommand "mov" [AsmName "r0";AsmName "r1";AsmShift "lsl" (AsmImmediate 2)]].
Proof. vm_compute; reflexivity. Qed.
Example ap_shift_register : assembly_parse_source "mov r0,r1,asr r2"=
  NumericInputDecoded[AsmCommand "mov" [AsmName "r0";AsmName "r1";AsmShift "asr" (AsmName "r2")]].
Proof. vm_compute; reflexivity. Qed.
Example ap_shift_separate_comma_is_not_shift : assembly_parse_source "mov r0,r1,lsl,#2"=
  NumericInputDecoded[AsmCommand "mov" [AsmName "r0";AsmName "r1";AsmName "lsl";AsmImmediate 2]].
Proof. vm_compute; reflexivity. Qed.
Example ap_shift_separate_comma_invalid_loading : ap_load 0 "main" "main:;mov r0,r1,lsl,#2"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_missing_comma_not_a_move : ap_load 0 "main" "main:;mov r0 r1"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_missing_comma_immediate : ap_load 0 "main" "main:;mov r0 #1"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_missing_comma_binary : ap_load 0 "main" "main:;add r0,r1 r2"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_missing_comma_shift_destination : ap_load 0 "main" "main:;mov r0 r1,lsl #2"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_double_comma : assembly_parse_source "mov r0,,#1"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_trailing_comma : assembly_parse_source "mov r0,#1,"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_leading_comma : assembly_parse_source "mov ,r0,#1"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_missing_immediate : assembly_parse_source "mov r0,#"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_trailing_invalid_byte : assembly_parse_source "mov r0,#7!"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_trailing_nul : assembly_parse_source("mov r0,#7"++String(ascii_of_nat 0)"")=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_literal_eof_is_source_command : assembly_parse_source "mov r0,#7;EOF"=
  NumericInputDecoded[ap_move;AsmCommand "EOF" []].
Proof. vm_compute; reflexivity. Qed.
Example ap_literal_eof_does_not_hide_suffix : ap_load 0 "main" "main:;mov r0,#7;EOF;add r1,r0,#3"=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ap_literal_stop_is_source_command : assembly_parse_source "mov r0,#7;STOP"=
  NumericInputDecoded[ap_move;AsmCommand "STOP" []].
Proof. vm_compute; reflexivity. Qed.
Example ap_stop_word_never_bypasses_loader : ap_load 0 "main" "main:;mov r0,#7;STOP"=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ap_zero_parser_fuel : assembly_parse_source_with_fuel 0 "mov r0,#7"=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ap_zero_fuel_does_not_override_lexical_failure : assembly_parse_source_with_fuel 0 "!"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_loaded_image : ap_load 4096 "main" ap_source=NumericInputDecoded
  (MachineProgram 4096 [MachineMove R0(MachineConstant 7);MachineBinary MachineAdd R1 R0(MachineConstant 3)]).
Proof. vm_compute; reflexivity. Qed.
Example ap_later_entry_not_sliced : ap_load 0 "main" "helper:;mov r0,#7;main:;add r1,r0,#3"=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ap_unknown_directive_not_erased : ap_load 0 "main" "main:;.word 7;mov r0,#7"=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ap_branch_not_erased : ap_load 0 "main" "main:;b main"=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Example ap_same_register_aliases : ap_load 0 "main" "main:;mov sl,r10"=
  NumericInputDecoded(MachineProgram 0 [MachineMove SL(MachineRegister R10)]).
Proof. vm_compute; reflexivity. Qed.
Example ap_register_prefix_preserved : assembly_parse_source "mov r0suffix,#7"=
  NumericInputDecoded[AsmCommand "mov" [AsmName "r0suffix";AsmImmediate 7]].
Proof. vm_compute; reflexivity. Qed.
Example ap_register_prefix_not_admitted : ap_load 0 "main" "main:;mov r0suffix,#7"=NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example ap_no_implicit_lowercasing : ap_load 0 "main" "main:;MOV r0,#7"=NumericInputUnsupported.
Proof. vm_compute; reflexivity. Qed.
Local Opaque assembly_parse_source_with_fuel assembly_grammar_meaning assembly_lex.
Example ap_complete_grammar_correspondence :
  exists lexemes, assembly_lex ap_source=NumericInputDecoded lexemes /\
    assembly_grammar_meaning lexemes ap_statements.
Proof.
  pose proof ap_metadata_and_source as Hparse.
  unfold assembly_parse_source in Hparse.
  exact (assembly_parse_source_checked (assembly_default_parser_fuel ap_source) ap_source ap_statements Hparse).
Qed.

Print Assumptions ap_complete_grammar_correspondence.
