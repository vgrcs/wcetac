(* SPDX-License-Identifier: BSD-3-Clause
   Ordering source decoder reusing the verified lexical/parser frontend. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import AssemblySyntax AssemblyParse NumericInputWire AssemblyValueSemantics
  AssemblyValueSource AssemblyOrderSemantics.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Definition order_condition_name c := match c with
  | SignedLT => "blt" | SignedLE => "ble" | SignedGE => "bge" | SignedGT => "bgt"
  | UnsignedLO => "blo" | UnsignedLS => "bls" | UnsignedHS => "bhs" | UnsignedHI => "bhi"
  | Always => "b" end.
Definition order_source_condition name := find (fun c => String.eqb name (order_condition_name c))
  [SignedLT;SignedLE;SignedGE;SignedGT;UnsignedLO;UnsignedLS;UnsignedHS;UnsignedHI;Always].
Definition order_source_instruction symbols mnemonic operands :=
  match loop_source_instruction symbols mnemonic operands with
  | Some ins => Some (OrderBase ins)
  | None => match order_source_condition mnemonic,operands with
    | Some condition,[AsmName target] => option_map (OrderBranch condition) (assembly_lookup target symbols)
    | _,_ => None end end.
Fixpoint order_source_code symbols pc source : option (list (Z*order_instruction)) :=
  match source with
  | [] => Some []
  | AsmLabel _::rest => order_source_code symbols pc rest
  | AsmCommand mnemonic operands::rest =>
    match order_source_instruction symbols mnemonic operands,order_source_code symbols (pc+4) rest with
    | Some ins,Some code => Some ((pc,ins)::code) | _,_ => None end end.
Definition order_load_source text := match assembly_parse_source text with
  | NumericInputDecoded statements => match loop_source_symbols 0 statements with
    | Some symbols => order_source_code symbols 0 statements | None => None end
  | _ => None end.
From WcetProof Require Export AssemblyOrderImage.
