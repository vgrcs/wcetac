(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity AssemblySyntax AssemblyValueSemantics
  AssemblyValueSource AssemblySourceMeaning.
Import ListNotations.
Open Scope string_scope.
Open Scope Z_scope.

Lemma source_lookup_complete A name (table : list (string*A)) value :
  NoDup (map fst table) -> In (name,value) table -> assembly_lookup name table=Some value.
Proof.
  induction table as [|[key head] rest IH]; cbn; [tauto|].
  intros Hnd Hin; inversion Hnd as [|? ? Hnot Htail]; subst.
  destruct (String.eqb name key) eqn:E.
  - apply String.eqb_eq in E; subst name.
    destruct Hin as [H|H]; [inversion H; reflexivity|].
    exfalso; apply Hnot; apply in_map with (f:=@fst string A) in H; exact H.
  - destruct Hin as [H|H]; [inversion H; subst; rewrite String.eqb_refl in E; discriminate|].
    apply IH; assumption.
Qed.
Lemma source_register_complete operand r : asm_register_meaning operand r -> assembly_register operand=Some r.
Proof.
  intro H; inversion H; subst; cbn [assembly_register].
  apply source_lookup_complete; [vm_compute; repeat (apply NoDup_cons; [simpl; intuition discriminate|]); apply NoDup_nil|assumption].
Qed.

Lemma source_arithmetic_sound constructor operands instruction :
  loop_source_arithmetic constructor operands = Some instruction ->
  exists rd rn d n k, operands=[rd;rn;AsmImmediate k] /\
    asm_register_meaning rd d /\ asm_register_meaning rn n /\
    (register_key d < 15)%nat /\ (register_key n < 15)%nat /\
    -2147483648 <= k <= 4294967295 /\ instruction=constructor d n k.
Proof.
  destruct operands as [|rd [|rn [|arg [|extra rest]]]]; cbn [loop_source_arithmetic]; try discriminate; try solve [destruct arg as [name|v|k|name arg|base offset]; try discriminate; destruct k; discriminate].
  destruct arg as [name|v|k|name arg|base offset]; try discriminate.
  destruct (assembly_register rd) as [d|] eqn:Hd; [|discriminate].
  destruct (assembly_register rn) as [n|] eqn:Hn; [|discriminate].
  destruct (loop_regular d && loop_regular n && assembly_word_literalb k) eqn:E; [|discriminate].
  intro H; inversion H; subst instruction.
  apply andb_true_iff in E as [E Hk]; apply andb_true_iff in E as [Ed En].
  unfold loop_regular in Ed,En; apply Nat.ltb_lt in Ed; apply Nat.ltb_lt in En.
  unfold assembly_word_literalb in Hk; apply andb_true_iff in Hk as [Hl Hu]; apply Z.leb_le in Hl,Hu.
  exists rd,rn,d,n,k; repeat split; eauto using assembly_register_sound; lia.
Qed.

Lemma source_compare_sound operands instruction :
  loop_source_compare operands=Some instruction ->
  exists rn n k, operands=[rn;AsmImmediate k] /\ asm_register_meaning rn n /\
    (register_key n < 15)%nat /\ -2147483648 <= k <= 4294967295 /\
    instruction=loop_compare_instruction n k.
Proof.
  destruct operands as [|rn [|arg [|extra rest]]]; cbn [loop_source_compare]; try discriminate;
    try solve [destruct arg; discriminate].
  destruct arg as [name|v|k|name arg|base offset]; try discriminate.
  destruct (assembly_register rn) as [n|] eqn:Hn; [|discriminate].
  destruct (loop_regular n && assembly_word_literalb k) eqn:E; [|discriminate].
  intro H; inversion H; subst instruction; apply andb_true_iff in E as [Hr Hk].
  unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
  unfold assembly_word_literalb in Hk; apply andb_true_iff in Hk as [Hl Hu]; apply Z.leb_le in Hl,Hu.
  exists rn,n,k; repeat split; eauto using assembly_register_sound; lia.
Qed.
Lemma source_branch_sound constructor symbols operands instruction :
  loop_source_branch constructor symbols operands=Some instruction ->
  exists name target, operands=[AsmName name] /\ In (name,target) symbols /\ instruction=constructor target.
Proof.
  destruct operands as [|arg [|extra rest]]; cbn [loop_source_branch]; try discriminate;
    try solve [destruct arg; discriminate].
  destruct arg as [name|v|k|name arg|base offset]; try discriminate.
  destruct (assembly_lookup name symbols) as [target|] eqn:E; [|discriminate].
  intro H; inversion H; subst instruction; exists name,target; repeat split; eauto using assembly_lookup_sound.
Qed.

Theorem source_decode_sound symbols mnemonic operands instruction :
  loop_source_instruction symbols mnemonic operands=Some instruction ->
  source_instruction_meaning symbols mnemonic operands instruction.
Proof.
  unfold loop_source_instruction.
  destruct (String.eqb mnemonic "add") eqn:Ha.
  - apply String.eqb_eq in Ha; subst mnemonic; intro H.
    destruct (source_arithmetic_sound _ _ _ H) as [rd [rn [d [n [k [-> [Hd [Hn [Ed [En [Hk ->]]]]]]]]]]].
    constructor; assumption.
  - destruct (String.eqb mnemonic "sub") eqn:Hs.
    + apply String.eqb_eq in Hs; subst mnemonic; intro H.
      destruct (source_arithmetic_sound _ _ _ H) as [rd [rn [d [n [k [-> [Hd [Hn [Ed [En [Hk ->]]]]]]]]]]].
      constructor; assumption.
    + destruct (String.eqb mnemonic "cmp") eqn:Hc.
      * apply String.eqb_eq in Hc; subst mnemonic; intro H.
        destruct (source_compare_sound _ _ H) as [rn [n [k [-> [Hn [Hr [Hk ->]]]]]]].
        constructor; assumption.
      * destruct (String.eqb mnemonic "bne") eqn:Hb.
        -- apply String.eqb_eq in Hb; subst mnemonic; intro H.
           destruct (source_branch_sound _ _ _ _ H) as [name [target [-> [Hin ->]]]].
           constructor; exact Hin.
        -- destruct (String.eqb mnemonic "beq") eqn:Hb'; [|discriminate].
           apply String.eqb_eq in Hb'; subst mnemonic; intro H.
           destruct (source_branch_sound _ _ _ _ H) as [name [target [-> [Hin ->]]]].
           constructor; exact Hin.

Qed.

Theorem source_decode_complete symbols mnemonic operands instruction :
  NoDup (map fst symbols) -> source_instruction_meaning symbols mnemonic operands instruction ->
  loop_source_instruction symbols mnemonic operands=Some instruction.
Proof.
  intros Hnd H; destruct H; unfold loop_source_instruction;
    cbv beta iota zeta delta [String.eqb Ascii.eqb Bool.eqb loop_source_arithmetic loop_source_compare loop_source_branch].
  - rewrite (source_register_complete _ _ H), (source_register_complete _ _ H0).
    assert (loop_regular d=true) by (unfold loop_regular; now apply Nat.ltb_lt).
    assert (loop_regular n=true) by (unfold loop_regular; now apply Nat.ltb_lt).
    assert (assembly_word_literalb k=true) by (unfold assembly_word_literalb; apply andb_true_iff; split; apply Z.leb_le; lia).
    now rewrite H4,H5,H6.
  - rewrite (source_register_complete _ _ H), (source_register_complete _ _ H0).
    assert (loop_regular d=true) by (unfold loop_regular; now apply Nat.ltb_lt).
    assert (loop_regular n=true) by (unfold loop_regular; now apply Nat.ltb_lt).
    assert (assembly_word_literalb k=true) by (unfold assembly_word_literalb; apply andb_true_iff; split; apply Z.leb_le; lia).
    now rewrite H4,H5,H6.
  - rewrite (source_register_complete _ _ H).
    assert (loop_regular n=true) by (unfold loop_regular; now apply Nat.ltb_lt).
    assert (assembly_word_literalb k=true) by (unfold assembly_word_literalb; apply andb_true_iff; split; apply Z.leb_le; lia).
    now rewrite H2,H3.
  - rewrite (source_lookup_complete _ _ _ _ Hnd H); reflexivity.
  - rewrite (source_lookup_complete _ _ _ _ Hnd H); reflexivity.
Qed.
