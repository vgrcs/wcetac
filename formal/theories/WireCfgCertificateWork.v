(* SPDX-License-Identifier: BSD-3-Clause
   Complete register CFG certificate-body transport accounting. Semantic
   invariant checking and arithmetic bit costs are separate obligations. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 WireCfgValueWork WireCfgCountWork WireCfgTagsWork WirePipelineCoreWork
 WireScalarWork WireFlowWork CfgCertificateWire CfgFiniteCertificate CollectingCertificateWire.
Local Open Scope nat_scope.
Definition cfg_annotation_tail_work (value:cfg_finite_value) := pbind_work read_core_work (fun core => preturn_work (value,core)).
Definition cfg_read_annotation_work := pbind_work cfg_read_value_work cfg_annotation_tail_work.
Lemma cfg_annotation_tail_work_contract value input :
 parser_work_contract 36 228 input (cfg_annotation_tail_work value input).
Proof.
 unfold cfg_annotation_tail_work; apply (pbind_work_contract _ _ _ _ 36 226 1).
 - apply read_core_work_contract.
 - intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem cfg_read_annotation_work_contract input :
 parser_work_contract 36 247 input (cfg_read_annotation_work input).
Proof.
 unfold cfg_read_annotation_work; apply (pbind_work_contract _ _ _ _ 36 18 228).
 - eapply parser_work_contract_weaken with (rate:=8) (overhead:=18); try lia; apply cfg_read_value_work_contract.
 - apply cfg_annotation_tail_work_contract.
Qed.
Theorem cfg_read_annotation_work_reference input :
 fst (cfg_read_annotation_work input) = cfg_read_annotation input.
Proof.
 unfold cfg_read_annotation_work,cfg_annotation_tail_work,cfg_read_annotation.
 apply pbind_work_reference; [apply cfg_read_value_work_reference|].
 intros; apply pbind_work_reference; [apply read_core_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Theorem cfg_read_annotation_work_consumes : parser_consumes cfg_read_annotation_work.
Proof.
 intros input value rest H; unfold cfg_read_annotation_work,pbind_work in H.
 destruct (cfg_read_value_work input) as [[[v tail]|] work] eqn:E; [|discriminate].
 pose proof (cfg_read_value_work_consumes input v tail ltac:(now rewrite E)) as Hfirst.
 cbn [fst snd] in H.
 pose proof (cfg_annotation_tail_work_contract v tail) as B.
 destruct (cfg_annotation_tail_work v tail) as [[[a last]|] work']; [|discriminate].
 inversion H; subst; unfold parser_work_contract in B; cbn [fst snd] in *; lia.
Qed.
Lemma cfg_annotation_list_work_contract input :
 parser_work_contract 285 250 input (read_list_work cfg_read_annotation_work input).
Proof.
 change (parser_work_contract (36+247+2) (247+3) input (read_list_work cfg_read_annotation_work input)).
 apply read_list_consumed_contract; [apply cfg_read_annotation_work_contract|apply cfg_read_annotation_work_consumes].
Qed.
Lemma cfg_dimensions_work_contract input :
 parser_work_contract 10 7 input (read_list_work (read_list_work read_nat_work) input).
Proof.
 change (parser_work_contract (4+4+2) (4+3) input (read_list_work (read_list_work read_nat_work) input)).
 apply read_list_consumed_contract; [apply read_nat_list_contract|].
 apply read_list_work_consumes; apply read_nat_work_consumes.
Qed.
Lemma cfg_sites_work_contract input :
 parser_work_contract 4 4 input (read_list_work read_z_work input).
Proof.
 change (parser_work_contract (1+1+2) (1+3) input (read_list_work read_z_work input)).
 apply read_list_consumed_contract; [apply read_z_work_contract|apply read_z_work_consumes].
Qed.
Definition cfg_read_certificate_work :=
 pbind_work read_nat_work (fun entry =>
 pbind_work (read_list_work cfg_read_annotation_work) (fun annotations =>
 pbind_work cfg_read_coverage_work (fun coverage =>
 pbind_work (read_list_work (read_list_work read_nat_work)) (fun dimensions =>
 pbind_work (read_list_work read_nat_work) (fun projection =>
 pbind_work cfg_read_value_work (fun value_initial =>
 pbind_work (read_list_work cfg_read_value_work) (fun value_rows =>
 pbind_work read_nat_work (fun value_entry =>
 pbind_work cfg_read_coverage_work (fun value_coverage =>
 pbind_work (read_list_work read_z_work) (fun sites =>
 pbind_work (read_list_work cfg_read_term_work) (fun terms =>
 pbind_work (read_list_work cfg_read_zpair_work) (fun offsets =>
 pbind_work read_z_work (fun upper =>
 pbind_work (read_list_work cfg_read_zpair_work) (fun ranks =>
 pbind_work read_z_work (fun rank_cap =>
 pbind_work read_flow_graph_work (fun flow =>
 pbind_work read_flow_witness_work (fun lp =>
 preturn_work (CfgFiniteCertificate entry annotations coverage dimensions projection value_initial value_rows value_entry value_coverage sites terms offsets upper ranks rank_cap flow lp)))))))))))))))))).
Theorem cfg_read_certificate_work_reference input :
 fst (cfg_read_certificate_work input) = cfg_read_certificate input.
Proof.
 unfold cfg_read_certificate_work,cfg_read_certificate,collecting_read_list.
 apply pbind_work_reference.
 { intros; apply read_nat_work_reference. }
 intros entry tokens0.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply cfg_read_annotation_work_reference. }
 intros annotations tokens1.
 apply pbind_work_reference.
 { intros; apply cfg_read_coverage_work_reference. }
 intros coverage tokens2.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; intros; apply read_list_work_reference; apply read_nat_work_reference. }
 intros dimensions tokens3.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply read_nat_work_reference. }
 intros projection tokens4.
 apply pbind_work_reference.
 { intros; apply cfg_read_value_work_reference. }
 intros value_initial tokens5.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply cfg_read_value_work_reference. }
 intros value_rows tokens6.
 apply pbind_work_reference.
 { intros; apply read_nat_work_reference. }
 intros value_entry tokens7.
 apply pbind_work_reference.
 { intros; apply cfg_read_coverage_work_reference. }
 intros value_coverage tokens8.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply read_z_work_reference. }
 intros sites tokens9.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply cfg_read_term_work_reference. }
 intros terms tokens10.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply cfg_read_zpair_work_reference. }
 intros offsets tokens11.
 apply pbind_work_reference.
 { intros; apply read_z_work_reference. }
 intros upper tokens12.
 apply pbind_work_reference.
 { intros; apply read_list_work_reference; apply cfg_read_zpair_work_reference. }
 intros ranks tokens13.
 apply pbind_work_reference.
 { intros; apply read_z_work_reference. }
 intros rank_cap tokens14.
 apply pbind_work_reference.
 { intros; apply read_flow_graph_work_reference. }
 intros flow tokens15.
 apply pbind_work_reference.
 { intros; apply read_flow_witness_work_reference. }
 intros lp tokens16.
 apply preturn_work_reference.
Qed.
Theorem cfg_read_certificate_work_contract input :
 parser_work_contract 285 436 input (cfg_read_certificate_work input).
Proof.
 unfold cfg_read_certificate_work.
 apply (pbind_work_contract _ _ _ _ 285 1 434).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros entry tokens0.
 apply (pbind_work_contract _ _ _ _ 285 250 183).
 { eapply parser_work_contract_weaken with (rate:=285) (overhead:=250); try lia; apply cfg_annotation_list_work_contract. }
 intros annotations tokens1.
 apply (pbind_work_contract _ _ _ _ 285 7 175).
 { eapply parser_work_contract_weaken with (rate:=10) (overhead:=7); try lia; apply cfg_read_coverage_work_contract. }
 intros coverage tokens2.
 apply (pbind_work_contract _ _ _ _ 285 7 167).
 { eapply parser_work_contract_weaken with (rate:=10) (overhead:=7); try lia; apply cfg_dimensions_work_contract. }
 intros dimensions tokens3.
 apply (pbind_work_contract _ _ _ _ 285 4 162).
 { eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply read_nat_list_contract. }
 intros projection tokens4.
 apply (pbind_work_contract _ _ _ _ 285 18 143).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=18); try lia; apply cfg_read_value_work_contract. }
 intros value_initial tokens5.
 apply (pbind_work_contract _ _ _ _ 285 21 121).
 { eapply parser_work_contract_weaken with (rate:=28) (overhead:=21); try lia; apply cfg_value_list_work_contract. }
 intros value_rows tokens6.
 apply (pbind_work_contract _ _ _ _ 285 1 119).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros value_entry tokens7.
 apply (pbind_work_contract _ _ _ _ 285 7 111).
 { eapply parser_work_contract_weaken with (rate:=10) (overhead:=7); try lia; apply cfg_read_coverage_work_contract. }
 intros value_coverage tokens8.
 apply (pbind_work_contract _ _ _ _ 285 4 106).
 { eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply cfg_sites_work_contract. }
 intros sites tokens9.
 apply (pbind_work_contract _ _ _ _ 285 32 73).
 { eapply parser_work_contract_weaken with (rate:=32) (overhead:=32); try lia; apply cfg_term_list_work_contract. }
 intros terms tokens10.
 apply (pbind_work_contract _ _ _ _ 285 8 64).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=8); try lia; apply cfg_zpair_list_work_contract. }
 intros offsets tokens11.
 apply (pbind_work_contract _ _ _ _ 285 1 62).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros upper tokens12.
 apply (pbind_work_contract _ _ _ _ 285 8 53).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=8); try lia; apply cfg_zpair_list_work_contract. }
 intros ranks tokens13.
 apply (pbind_work_contract _ _ _ _ 285 1 51).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros rank_cap tokens14.
 apply (pbind_work_contract _ _ _ _ 285 20 30).
 { eapply parser_work_contract_weaken with (rate:=12) (overhead:=20); try lia; apply read_flow_graph_work_contract. }
 intros flow tokens15.
 apply (pbind_work_contract _ _ _ _ 285 28 1).
 { eapply parser_work_contract_weaken with (rate:=4) (overhead:=28); try lia; apply read_flow_witness_work_contract. }
 intros lp tokens16.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Theorem cfg_read_certificate_work_linear input :
 snd (cfg_read_certificate_work input) <= 285 * List.length input + 436.
Proof.
 pose proof (cfg_read_certificate_work_contract input) as H.
 destruct (cfg_read_certificate_work input) as [[[value rest]|] work];
 unfold parser_work_contract in H; cbn [fst snd] in *; intuition nia.
Qed.
Print Assumptions cfg_read_certificate_work_reference.
Print Assumptions cfg_read_certificate_work_contract.
Print Assumptions cfg_read_certificate_work_linear.

From WcetProof Require Import NumericInputWire.
Definition cfg_decode_certificate_tokens_work input :=
 match input with
 | magic::version::profile::body =>
   if Z.eqb magic 57434343 then
   if andb (Z.eqb version 3) (Z.eqb profile 2) then
     let parsed := cfg_read_certificate_work body in
     (match fst parsed with
      | Some(c,nil) => NumericInputDecoded c
      | _ => NumericInputInvalid end, 4 + snd parsed)
   else (NumericInputUnsupported,4)
   else (NumericInputInvalid,4)
 | _ => (NumericInputInvalid,4)
 end.
Theorem cfg_decode_certificate_tokens_work_reference input :
 fst (cfg_decode_certificate_tokens_work input) = cfg_decode_certificate_tokens input.
Proof.
 destruct input as [|magic [|version [|profile body]]]; try reflexivity.
 unfold cfg_decode_certificate_tokens_work,cfg_decode_certificate_tokens.
 destruct (Z.eqb magic 57434343); [|reflexivity].
 destruct (andb (Z.eqb version 3) (Z.eqb profile 2)); [|reflexivity].
 cbn [fst]; now rewrite cfg_read_certificate_work_reference.
Qed.
Theorem cfg_decode_certificate_tokens_work_linear input :
 snd (cfg_decode_certificate_tokens_work input) <= 285 * List.length input + 440.
Proof.
 destruct input as [|magic [|version [|profile body]]]; try (cbn; lia).
 unfold cfg_decode_certificate_tokens_work.
 destruct (Z.eqb magic 57434343); [|cbn; lia].
 destruct (andb (Z.eqb version 3) (Z.eqb profile 2)); [|cbn; lia].
 pose proof (cfg_read_certificate_work_linear body).
 cbn [snd List.length]; nia.
Qed.
Print Assumptions cfg_decode_certificate_tokens_work_reference.
Print Assumptions cfg_decode_certificate_tokens_work_linear.

From Stdlib Require Import String.
From WcetProof Require Import WireDecodeWork WireIntegerWork WireWordWork.
Lemma wire_integers_work_length convert words tokens :
 fst (wire_integers_work convert words) = Some tokens ->
 List.length tokens = List.length words.
Proof.
 revert tokens; induction words as [|word words IH]; intros tokens H.
 - inversion H; reflexivity.
 - cbn [wire_integers_work fst] in H.
   destruct (fst (convert word)); [|discriminate].
   destruct (fst (wire_integers_work convert words)) eqn:E; [|discriminate].
   inversion H; subst; cbn [List.length]; f_equal; now apply IH.
Qed.
Definition cfg_decode_certificate_work convert input :=
 let decoded := wire_decode_work convert input in
 match fst decoded with
 | None => (NumericInputInvalid,S (snd decoded))
 | Some tokens => let parsed := cfg_decode_certificate_tokens_work tokens in
   (fst parsed,S (snd decoded + snd parsed))
 end.
Theorem cfg_decode_certificate_work_reference convert input :
 (forall word, fst (convert word) = wire_integer word) ->
 fst (cfg_decode_certificate_work convert input) = cfg_decode_certificate input.
Proof.
 intro H; unfold cfg_decode_certificate_work,cfg_decode_certificate.
 rewrite <- (wire_decode_work_reference convert input H).
 destruct (wire_decode_work convert input) as [[tokens|] work]; cbn [fst snd];
 [apply cfg_decode_certificate_tokens_work_reference|reflexivity].
Qed.
Theorem cfg_decode_certificate_work_linear convert input :
 snd (cfg_decode_certificate_work convert input) <=
 290 * String.length input + 443 + wire_conversion_work convert (wire_words input nil).
Proof.
 pose proof (wire_decode_work_linear convert input) as B.
 pose proof (wire_word_count_bound input nil) as W.
 unfold cfg_decode_certificate_work.
 destruct (wire_decode_work convert input) as [[tokens|] work] eqn:E.
 - assert (L : List.length tokens <= String.length input).
   { assert (H : fst (wire_integers_work convert (wire_words input nil)) = Some tokens).
     { unfold wire_decode_work in E; cbn [fst snd] in E.
       rewrite wire_words_work_reference in E. now inversion E. }
     pose proof (wire_integers_work_length convert _ _ H); cbn in W; lia. }
   pose proof (cfg_decode_certificate_tokens_work_linear tokens).
   cbn [fst snd] in *; nia.
 - cbn [fst snd] in *; nia.
Qed.
Print Assumptions cfg_decode_certificate_work_reference.
Print Assumptions cfg_decode_certificate_work_linear.
