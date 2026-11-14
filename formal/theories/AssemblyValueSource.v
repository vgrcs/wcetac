(* SPDX-License-Identifier: BSD-3-Clause
   Source adapter for sequential value analysis and count checking. Reuses the
   verified parser; AssemblySourceCorrespondence proves accepted-source meaning. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import AssemblySyntax AssemblyParse AssemblyValueSemantics.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.

Fixpoint loop_source_symbols pc (source : list asm_statement) : option (list (string * Z)) :=
  match source with
  | [] => Some []
  | AsmLabel name :: rest =>
      match loop_source_symbols pc rest with
      | Some symbols => match assembly_lookup name symbols with
        | Some _ => None | None => Some ((name,pc)::symbols) end
      | None => None end
  | AsmCommand _ _ :: rest => loop_source_symbols (pc+4) rest end.

Definition loop_source_arithmetic constructor operands : option loop_instruction :=
  match operands with
  | [rd;rn;AsmImmediate k] =>
      match assembly_register rd,assembly_register rn with
      | Some d,Some n => if loop_regular d && loop_regular n && assembly_word_literalb k
          then Some (constructor d n k) else None
      | _,_ => None end
  | _ => None end.
Definition loop_source_compare operands : option loop_instruction :=
  match operands with
  | [rn;AsmImmediate k] => match assembly_register rn with
    | Some n => if loop_regular n && assembly_word_literalb k then Some (loop_compare_instruction n k) else None
    | None => None end
  | _ => None end.
Definition loop_source_branch (constructor : Z -> loop_instruction) symbols operands : option loop_instruction :=
  match operands with
  | [AsmName target] => option_map constructor (assembly_lookup target symbols)
  | _ => None end.
Definition loop_source_instruction symbols mnemonic operands : option loop_instruction :=
  if String.eqb mnemonic "add" then loop_source_arithmetic LoopAdd operands else
  if String.eqb mnemonic "sub" then loop_source_arithmetic LoopSub operands else
  if String.eqb mnemonic "cmp" then loop_source_compare operands else
  if String.eqb mnemonic "bne" then loop_source_branch LoopBranchNE symbols operands else
  if String.eqb mnemonic "beq" then loop_source_branch LoopBranchEQ symbols operands else None.

Fixpoint loop_source_code symbols pc source : option (list (Z * loop_instruction)) :=
  match source with
  | [] => Some []
  | AsmLabel _ :: rest => loop_source_code symbols pc rest
  | AsmCommand mnemonic operands :: rest =>
      match loop_source_instruction symbols mnemonic operands,
            loop_source_code symbols (pc+4) rest with
      | Some instruction,Some code => Some ((pc,instruction)::code)
      | _,_ => None end end.
Definition loop_load_source source :=
  match assembly_parse_source source with
  | NumericInputWire.NumericInputDecoded statements =>
      match loop_source_symbols 0 statements with
      | Some symbols => loop_source_code symbols 0 statements | None => None end
  | _ => None end.
Fixpoint loop_code_image (code : list (Z * loop_instruction)) : loop_program :=
  fun pc => match code with
  | [] => None
  | (address,instruction)::rest => if Z.eqb pc address then Some instruction
      else loop_code_image rest pc end.
