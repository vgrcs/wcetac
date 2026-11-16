(* SPDX-License-Identifier: BSD-3-Clause
   Declarative ordering source meaning, independent of the executable loader. *)
From Stdlib Require Import List String ZArith Bool.
From WcetProof Require Import AssemblySyntax AssemblyValueSource AssemblySourceMeaning
  AssemblySourceDecode AssemblyOrderSemantics AssemblyOrderSource.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Inductive order_source_meaning labels : string -> list asm_operand -> order_instruction -> Prop :=
| OrderSourceBase name operands ins : source_instruction_meaning labels name operands ins ->
    order_source_meaning labels name operands (OrderBase ins)
| OrderSourceBranch condition name target : In (name,target) labels ->
    order_source_meaning labels (order_condition_name condition) [AsmName name] (OrderBranch condition target).
Definition order_source_step statements s t := exists mnemonic operands instruction,
  source_command_at 0 statements (order_pc s) mnemonic operands /\
  order_source_meaning (source_labels 0 statements) mnemonic operands instruction /\
  order_step (fun _ => Some instruction) s t.
Lemma order_condition_decode_sound name condition : order_source_condition name=Some condition ->
  name=order_condition_name condition.
Proof.
  unfold order_source_condition; intro H; apply find_some in H as [_ H].
  now apply String.eqb_eq in H.
Qed.
Lemma order_condition_decode_complete condition :
  order_source_condition (order_condition_name condition)=Some condition.
Proof. destruct condition; reflexivity. Qed.
Lemma order_condition_base_none labels condition operands :
  loop_source_instruction labels (order_condition_name condition) operands=None.
Proof. destruct condition; reflexivity. Qed.
Theorem order_source_decode_sound labels name operands instruction :
  order_source_instruction labels name operands=Some instruction ->
  order_source_meaning labels name operands instruction.
Proof.
  unfold order_source_instruction.
  destruct (loop_source_instruction labels name operands) as [ins|] eqn:E.
  - intro H; inversion H; subst; constructor; now apply source_decode_sound.
  - destruct (order_source_condition name) as [cond|] eqn:F; [|discriminate].
    destruct operands as [|operand rest]; [discriminate|].
    destruct operand as [target_name|v|v|kind amount|base offset]; try discriminate; destruct rest; try discriminate.
    destruct (assembly_lookup target_name labels) as [target|] eqn:G; [|discriminate].
    intro H; inversion H; subst; apply order_condition_decode_sound in F; subst name.
    constructor; now apply assembly_lookup_sound in G.
Qed.
Theorem order_source_decode_complete labels name operands instruction :
  NoDup (map fst labels) -> order_source_meaning labels name operands instruction ->
  order_source_instruction labels name operands=Some instruction.
Proof.
  intros Hnd H; destruct H.
  - unfold order_source_instruction; rewrite (source_decode_complete _ _ _ _ Hnd H); reflexivity.
  - unfold order_source_instruction; rewrite order_condition_base_none,order_condition_decode_complete.
    rewrite (source_lookup_complete _ _ _ _ Hnd H); reflexivity.
Qed.
