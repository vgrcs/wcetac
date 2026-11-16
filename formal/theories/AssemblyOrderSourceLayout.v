(* SPDX-License-Identifier: BSD-3-Clause
   Ordering adapter of the existing verified source layout proof. *)
From Stdlib Require Import List String ZArith Bool Lia.
From WcetProof Require Import AssemblySyntax AssemblySourceMeaning AssemblySourceLayout
  AssemblyOrderSemantics AssemblyOrderSource AssemblyOrderSourceMeaning.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.
Inductive order_source_layout (labels : list (string*Z)) :
    Z -> list asm_statement -> list (Z*order_instruction) -> Prop :=
| OrderSourceLayoutEmpty pc : order_source_layout labels pc [] []
| OrderSourceLayoutLabel pc name rest code : order_source_layout labels pc rest code ->
    order_source_layout labels pc (AsmLabel name::rest) code
| OrderSourceLayoutCommand pc mnemonic operands instruction rest code :
    order_source_meaning labels mnemonic operands instruction ->
    order_source_layout labels (pc+4) rest code ->
    order_source_layout labels pc (AsmCommand mnemonic operands::rest) ((pc,instruction)::code).

Theorem order_source_code_layout statements labels pc code :
  order_source_code labels pc statements=Some code -> order_source_layout labels pc statements code.
Proof.
  revert pc code; induction statements as [|[name|name args] rest IH]; intros pc code; cbn.
  - intro H; inversion H; constructor.
  - intro H; constructor; eapply IH; exact H.
  - destruct (order_source_instruction labels name args) as [instruction|] eqn:Hd;
      destruct (order_source_code labels (pc+4) rest) as [tail|] eqn:Ht; try discriminate.
    intro H; inversion H; subst; constructor.
    + eapply order_source_decode_sound; exact Hd.
    + eapply IH; exact Ht.
Qed.
Theorem order_source_layout_addresses labels pc statements code :
  order_source_layout labels pc statements code -> map fst code=source_addresses pc statements.
Proof. intro H; induction H; cbn; congruence. Qed.
Theorem order_source_layout_end labels pc statements code :
  order_source_layout labels pc statements code -> source_end pc statements=pc+4*Z.of_nat (List.length code).
Proof.
  intro H; induction H.
  - cbn; lia.
  - exact IHorder_source_layout.
  - change (source_end (pc+4) rest=pc+4*Z.of_nat (S (List.length code))).
    rewrite Nat2Z.inj_succ, IHorder_source_layout; lia.
Qed.

Theorem order_source_layout_entries labels pc statements code :
  NoDup (map fst labels) -> order_source_layout labels pc statements code ->
  forall address instruction, In (address,instruction) code <->
    exists mnemonic operands, source_command_at pc statements address mnemonic operands /\
      order_source_meaning labels mnemonic operands instruction.
Proof.
  intros Hnd Hlayout; induction Hlayout; intros address ins.
  - split; [contradiction|intros [m [args [Hcmd _]]]; inversion Hcmd].
  - rewrite IHHlayout; split.
    + intros [m [args [Hcmd Hmeaning]]]; exists m,args; split; [now constructor|exact Hmeaning].
    + intros [m [args [Hcmd Hmeaning]]]; inversion Hcmd; subst; exists m,args; auto.
  - cbn; split.
    + intros [Heq|Hin].
      * inversion Heq; subst; exists mnemonic,operands; split; [constructor|assumption].
      * apply IHHlayout in Hin as [m [args [Hcmd Hmeaning]]].
        exists m,args; split; [now apply SourceCommandLater|exact Hmeaning].
    + intros [m [args [Hcmd Hmeaning]]]; inversion Hcmd; subst.
      * left; f_equal.
        pose proof (order_source_decode_complete _ _ _ _ Hnd H) as Hd.
        pose proof (order_source_decode_complete _ _ _ _ Hnd Hmeaning) as Hd'; congruence.
      * right; apply IHHlayout; eexists; eexists; split; eassumption.
Qed.

Lemma order_source_image_lookup code address instruction :
  NoDup (map fst code) ->
  (order_code_image code address=Some instruction <-> In (address,instruction) code).
Proof.
  rewrite order_code_image_reference.
  induction code as [|[pc ins] rest IH]; cbn; intro Hnd.
  - split; [discriminate|contradiction].
  - inversion Hnd as [|? ? Hnot Htail]; subst.
    destruct (address =? pc) eqn:E.
    + apply Z.eqb_eq in E; subst address; split.
      * intro H; inversion H; subst; now left.
      * intros [H|H]; [inversion H; reflexivity|].
        exfalso; apply Hnot; apply in_map with (f:=@fst Z order_instruction) in H; exact H.
    + rewrite (IH Htail); split; [now right|].
      intros [H|H]; [inversion H; subst; rewrite Z.eqb_refl in E; discriminate|exact H].
Qed.

Theorem order_source_layout_image labels pc statements code address instruction :
  NoDup (map fst labels) -> order_source_layout labels pc statements code ->
  (order_code_image code address=Some instruction <->
    exists mnemonic operands, source_command_at pc statements address mnemonic operands /\
      order_source_meaning labels mnemonic operands instruction).
Proof.
  intros Hnd Hl; rewrite order_source_image_lookup.
  - eapply order_source_layout_entries; eauto.
  - rewrite (order_source_layout_addresses _ _ _ _ Hl); apply source_addresses_nodup.
Qed.

Theorem order_source_layout_exit labels pc statements code :
  order_source_layout labels pc statements code -> order_code_image code (source_end pc statements)=None.
Proof.
  intro Hl; destruct (order_code_image code (source_end pc statements)) as [i|] eqn:E; [|reflexivity].
  assert (Hnd : NoDup (map fst code)).
  { rewrite (order_source_layout_addresses _ _ _ _ Hl); apply source_addresses_nodup. }
  apply (order_source_image_lookup _ _ _ Hnd) in E.
  apply in_map with (f:=@fst Z order_instruction) in E; cbn in E.
  rewrite (order_source_layout_addresses _ _ _ _ Hl) in E.
  pose proof (source_addresses_before_end _ _ _ E); lia.
Qed.
