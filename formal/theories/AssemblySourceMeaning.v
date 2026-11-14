(* SPDX-License-Identifier: BSD-3-Clause
   Declarative meaning of the supported source statements: labels take no
   space; instructions occupy four address units; branch names refer to the
   original document. These relations do not call the executable loader. *)
From Stdlib Require Import List String ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblySyntax AssemblyValueSemantics.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.

Fixpoint source_labels pc (statements : list asm_statement) :=
  match statements with
  | [] => []
  | AsmLabel name :: rest => (name,pc)::source_labels pc rest
  | AsmCommand _ _ :: rest => source_labels (pc+4) rest end.
Fixpoint source_addresses pc (statements : list asm_statement) :=
  match statements with
  | [] => []
  | AsmLabel _ :: rest => source_addresses pc rest
  | AsmCommand _ _ :: rest => pc :: source_addresses (pc+4) rest end.
Fixpoint source_end pc (statements : list asm_statement) :=
  match statements with
  | [] => pc
  | AsmLabel _ :: rest => source_end pc rest
  | AsmCommand _ _ :: rest => source_end (pc+4) rest end.

Inductive source_command_at : Z -> list asm_statement -> Z -> string -> list asm_operand -> Prop :=
| SourceCommandHere pc rest mnemonic operands :
    source_command_at pc (AsmCommand mnemonic operands::rest) pc mnemonic operands
| SourceCommandLabel pc rest name address mnemonic operands :
    source_command_at pc rest address mnemonic operands ->
    source_command_at pc (AsmLabel name::rest) address mnemonic operands
| SourceCommandLater pc rest name args address mnemonic operands :
    source_command_at (pc+4) rest address mnemonic operands ->
    source_command_at pc (AsmCommand name args::rest) address mnemonic operands.

Inductive source_instruction_meaning (labels : list (string * Z)) :
    string -> list asm_operand -> loop_instruction -> Prop :=
| SourceAdd rd rn d n k : asm_register_meaning rd d -> asm_register_meaning rn n ->
    (register_key d < 15)%nat -> (register_key n < 15)%nat ->
    -2147483648 <= k <= 4294967295 ->
    source_instruction_meaning labels "add" [rd;rn;AsmImmediate k] (LoopAdd d n k)
| SourceSub rd rn d n k : asm_register_meaning rd d -> asm_register_meaning rn n ->
    (register_key d < 15)%nat -> (register_key n < 15)%nat ->
    -2147483648 <= k <= 4294967295 ->
    source_instruction_meaning labels "sub" [rd;rn;AsmImmediate k] (LoopSub d n k)
| SourceCompare rn n k : asm_register_meaning rn n -> (register_key n < 15)%nat ->
    -2147483648 <= k <= 4294967295 ->
    source_instruction_meaning labels "cmp" [rn;AsmImmediate k] (loop_compare_instruction n k)
| SourceBranch name target : In (name,target) labels ->
    source_instruction_meaning labels "bne" [AsmName name] (LoopBranchNE target)
| SourceBranchEqual name target : In (name,target) labels ->
    source_instruction_meaning labels "beq" [AsmName name] (LoopBranchEQ target).

(* Instruction execution is shared with the proved architectural model. Only
   source location and symbolic operand resolution are supplied here. *)
Definition source_step statements s t :=
  exists mnemonic operands instruction,
    source_command_at 0 statements (loop_pc s) mnemonic operands /\
    source_instruction_meaning (source_labels 0 statements) mnemonic operands instruction /\
    loop_step (fun _ => Some instruction) s t.

Lemma source_addresses_lower statements pc address :
  In address (source_addresses pc statements) -> pc <= address.
Proof.
  revert pc; induction statements as [|[name|name args] rest IH]; intros pc; cbn; try tauto.
  - apply IH.
  - intros [<-|H]; [lia|specialize (IH _ H); lia].
Qed.
Lemma source_addresses_nodup statements pc : NoDup (source_addresses pc statements).
Proof.
  revert pc; induction statements as [|[name|name args] rest IH]; intro pc; cbn.
  - constructor.
  - apply IH.
  - constructor; [intro H; pose proof (source_addresses_lower _ _ _ H); lia|apply IH].
Qed.
Lemma source_end_after statements pc : pc <= source_end pc statements.
Proof.
  revert pc; induction statements as [|[name|name args] rest IH]; intro pc; cbn; try apply IH; try lia.
  specialize (IH (pc+4)); lia.
Qed.
Lemma source_addresses_before_end statements pc address :
  In address (source_addresses pc statements) -> address < source_end pc statements.
Proof.
  revert pc; induction statements as [|[name|name args] rest IH]; intros pc; cbn; try tauto.
  - apply IH.
  - intros [<-|H]; [pose proof (source_end_after rest (pc+4)); lia|eapply IH; exact H].
Qed.
