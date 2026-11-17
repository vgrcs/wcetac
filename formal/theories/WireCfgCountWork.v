(* SPDX-License-Identifier: BSD-3-Clause
   Transport accounting for the affine-evidence fields of current CFG profiles.
   Register-table inspections are counted; integer bit costs remain separate. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 NumericInputWire CfgCertificateWire RegisterIdentity.
Import ListNotations.
Local Open Scope nat_scope.
Fixpoint register_find_work tag names :=
 match names with
 | [] => (None,1)
 | name::rest =>
   if Z.eqb tag (Z.of_nat (register_tag name)) then (Some name,1)
   else let result:=register_find_work tag rest in (fst result,S (snd result))
 end.
Lemma register_find_work_reference tag names :
 fst (register_find_work tag names) =
 find (fun name=>Z.eqb tag (Z.of_nat (register_tag name))) names.
Proof.
 induction names; [reflexivity|]. cbn [register_find_work find].
 destruct (Z.eqb tag (Z.of_nat (register_tag a))); cbn [fst]; auto.
Qed.
Lemma register_find_work_bound tag names :
 snd (register_find_work tag names) <= S (List.length names).
Proof.
 induction names; [reflexivity|]. cbn [register_find_work List.length].
 destruct (Z.eqb tag (Z.of_nat (register_tag a))); cbn [snd]; lia.
Qed.
Definition read_register_work : work_parser register_name := fun input =>
 match input with
 | [] => (None,1)
 | tag::rest => let result:=register_find_work tag numeric_register_table in
   (match fst result with Some name=>Some(name,rest)|None=>None end,S(snd result))
 end.
Theorem read_register_work_reference input :
 fst (read_register_work input) = numeric_read_register input.
Proof.
 destruct input; [reflexivity|]. unfold read_register_work,numeric_read_register,pbind,read_z.
 cbn [fst]; now rewrite register_find_work_reference.
Qed.
Theorem read_register_work_contract input :
 parser_work_contract 0 25 input (read_register_work input).
Proof.
 destruct input as [|tag rest]; [unfold parser_work_contract,read_register_work; simpl; lia|].
 pose proof (register_find_work_bound tag numeric_register_table) as H.
 change (snd (register_find_work tag numeric_register_table) <= 24) in H.
 unfold read_register_work,parser_work_contract.
 destruct (register_find_work tag numeric_register_table) as [[name|] work]; cbn [fst snd List.length] in *; intuition lia.
Qed.
Theorem read_register_work_consumes : parser_consumes read_register_work.
Proof.
 intros input value rest H; destruct input as [|tag tail]; [discriminate|].
 unfold read_register_work in H; destruct (register_find_work tag numeric_register_table) as [[name|] work];
 inversion H; subst; simpl; lia.
Qed.
Definition cfg_read_zpair_work := pbind_work read_z_work (fun a =>
 pbind_work read_z_work (fun b => preturn_work (a,b))).
Definition cfg_read_term_work := pbind_work read_register_work (fun r =>
 pbind_work read_z_work (fun c => preturn_work (r,c))).
Theorem cfg_read_zpair_work_reference input :
 fst (cfg_read_zpair_work input) = cfg_read_zpair input.
Proof.
 unfold cfg_read_zpair_work,cfg_read_zpair.
 apply pbind_work_reference; [apply read_z_work_reference|].
 intros; apply pbind_work_reference; [apply read_z_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Theorem cfg_read_term_work_reference input :
 fst (cfg_read_term_work input) = cfg_read_term input.
Proof.
 unfold cfg_read_term_work,cfg_read_term.
 apply pbind_work_reference; [apply read_register_work_reference|].
 intros; apply pbind_work_reference; [apply read_z_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Theorem cfg_read_zpair_work_contract input :
 parser_work_contract 1 5 input (cfg_read_zpair_work input).
Proof.
 unfold cfg_read_zpair_work.
 apply (pbind_work_contract _ _ _ _ 1 1 3); [apply read_z_work_contract|].
 intros; apply (pbind_work_contract _ _ _ _ 1 1 1); [apply read_z_work_contract|].
 intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem cfg_read_term_work_contract input :
 parser_work_contract 1 29 input (cfg_read_term_work input).
Proof.
 unfold cfg_read_term_work.
 apply (pbind_work_contract _ _ _ _ 1 25 3).
 - eapply parser_work_contract_weaken with (rate:=0) (overhead:=25); try lia; apply read_register_work_contract.
 - intros; apply (pbind_work_contract _ _ _ _ 1 1 1); [apply read_z_work_contract|].
   intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Print Assumptions read_register_work_reference.
Print Assumptions read_register_work_contract.
Print Assumptions cfg_read_zpair_work_reference.
Print Assumptions cfg_read_term_work_reference.
Print Assumptions cfg_read_zpair_work_contract.
Print Assumptions cfg_read_term_work_contract.
Theorem cfg_read_zpair_work_consumes : parser_consumes cfg_read_zpair_work.
Proof.
 intros input value rest H; rewrite cfg_read_zpair_work_reference in H.
 unfold cfg_read_zpair,pbind,read_z,preturn in H.
 destruct input as [|a [|b tail]]; try discriminate.
 inversion H; subst; cbn [List.length]; lia.
Qed.
Theorem cfg_read_term_work_consumes : parser_consumes cfg_read_term_work.
Proof.
 intros input value rest H; rewrite cfg_read_term_work_reference in H.
 unfold cfg_read_term,numeric_read_register,pbind,read_z,preturn in H.
 destruct input as [|tag tail]; [discriminate|].
 destruct (find (fun name=>Z.eqb tag (Z.of_nat(register_tag name))) numeric_register_table); [|discriminate].
 destruct tail; [discriminate|]. inversion H; subst; cbn [List.length]; lia.
Qed.
Theorem cfg_zpair_list_work_contract input :
 parser_work_contract 8 8 input (read_list_work cfg_read_zpair_work input).
Proof.
 change (parser_work_contract (1+5+2) (5+3) input (read_list_work cfg_read_zpair_work input)).
 apply read_list_consumed_contract; [apply cfg_read_zpair_work_contract|apply cfg_read_zpair_work_consumes].
Qed.
Theorem cfg_term_list_work_contract input :
 parser_work_contract 32 32 input (read_list_work cfg_read_term_work input).
Proof.
 change (parser_work_contract (1+29+2) (29+3) input (read_list_work cfg_read_term_work input)).
 apply read_list_consumed_contract; [apply cfg_read_term_work_contract|apply cfg_read_term_work_consumes].
Qed.
Print Assumptions cfg_read_zpair_work_consumes.
Print Assumptions cfg_read_term_work_consumes.
Print Assumptions cfg_zpair_list_work_contract.
Print Assumptions cfg_term_list_work_contract.
