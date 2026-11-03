(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List String Ascii ZArith.
From WcetProof Require Import NumericInputWire AssemblyLex.
Import ListNotations.
Local Open Scope string_scope.

Example assembly_lex_empty : assembly_lex "" = NumericInputDecoded [].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_move : assembly_lex "mov r0, #42" =
  NumericInputDecoded [AsmLexName "mov"; AsmLexName "r0";
    AsmLexComma; AsmLexHash; AsmLexInteger 42].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_negative : assembly_lex "mov r0,#-123" =
  NumericInputDecoded [AsmLexName "mov"; AsmLexName "r0";
    AsmLexComma; AsmLexHash; AsmLexInteger (-123)].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_positive : assembly_lex "#+17" =
  NumericInputDecoded [AsmLexHash; AsmLexInteger 17].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_leading_zero : assembly_lex "#00017" =
  NumericInputDecoded [AsmLexHash; AsmLexInteger 17].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_large_exact_integer :
  assembly_lex "123456789012345678901234567890" =
  NumericInputDecoded [AsmLexInteger 123456789012345678901234567890].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_identifier_maximal : assembly_lex "r0foo" =
  NumericInputDecoded [AsmLexName "r0foo"].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_names_preserve_case : assembly_lex "MOV R0,SP" =
  NumericInputDecoded [AsmLexName "MOV"; AsmLexName "R0";
    AsmLexComma; AsmLexName "SP"].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_directive_label : assembly_lex ".text;_entry: .L0:$x %function" =
  NumericInputDecoded [AsmLexName ".text"; AsmLexEol; AsmLexName "_entry";
    AsmLexColon; AsmLexName ".L0"; AsmLexColon; AsmLexName "$x"; AsmLexName "%function"].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_semicolon_separator : assembly_lex "mov r0,#1;add r1,r0,#2" =
  NumericInputDecoded [AsmLexName "mov"; AsmLexName "r0"; AsmLexComma; AsmLexHash;
    AsmLexInteger 1; AsmLexEol; AsmLexName "add"; AsmLexName "r1"; AsmLexComma;
    AsmLexName "r0"; AsmLexComma; AsmLexHash; AsmLexInteger 2].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_comment_at_eof : assembly_lex "mov r0,#1 @ ignored ; #99" =
  NumericInputDecoded [AsmLexName "mov"; AsmLexName "r0"; AsmLexComma;
    AsmLexHash; AsmLexInteger 1].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_comment_newline :
  assembly_lex ("@ ignored ; #99" ++ String (ascii_of_nat 10) "mov") =
  NumericInputDecoded [AsmLexEol; AsmLexName "mov"].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_crlf :
  assembly_lex ("mov" ++ String (ascii_of_nat 13) (String (ascii_of_nat 10) "r0")) =
  NumericInputDecoded [AsmLexName "mov"; AsmLexEol; AsmLexName "r0"].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_space_tab_cr :
  assembly_lex (String (ascii_of_nat 9) (" mov " ++ String (ascii_of_nat 13) "r0")) =
  NumericInputDecoded [AsmLexName "mov"; AsmLexName "r0"].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_unknown_byte_invalid : assembly_lex "mov r0,#1!" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_numeric_suffix_invalid : assembly_lex "#123abc" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_signed_suffix_invalid : assembly_lex "#-123abc" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_dot_suffix_invalid : assembly_lex "#123.foo" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_adjacent_sign_invalid : assembly_lex "#1-2" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_hex_not_silently_split : assembly_lex "#0x10" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_lone_sign_invalid : assembly_lex "#-" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_signed_name_invalid : assembly_lex "#-r0" = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_nul_invalid :
  assembly_lex ("mov" ++ String (ascii_of_nat 0) "") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_nonascii_invalid :
  assembly_lex (String (ascii_of_nat 233) "") = NumericInputInvalid.
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_no_implicit_eol : assembly_lex "mov" =
  NumericInputDecoded [AsmLexName "mov"].
Proof. vm_compute; reflexivity. Qed.
Example assembly_lex_complete_input_example :
  assembly_lexical_sequence "mov r0,#-123"
    [AsmLexName "mov"; AsmLexName "r0"; AsmLexComma; AsmLexHash; AsmLexInteger (-123)].
Proof. apply assembly_lex_complete_consumption; exact assembly_lex_negative. Qed.
Example assembly_lex_fuel_bound_example :
  assembly_lex "mov r0,#1;mov r1,#2" <> NumericInputUnsupported.
Proof. apply assembly_lex_never_exhausts. Qed.
