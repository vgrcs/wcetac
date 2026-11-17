(* SPDX-License-Identifier: BSD-3-Clause
   Program/model-bound local CFG certificate envelope. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 WireCfgCertificateWork CfgBoundWire CollectingCertificateWire NumericInputWire.
Local Open Scope nat_scope.
Definition cfg_read_packet_work :=
 pbind_work (read_list_work read_z_work) (fun program =>
 pbind_work (read_list_work read_z_work) (fun model =>
 pbind_work cfg_read_certificate_work (fun certificate =>
 preturn_work (CfgBoundPacket program model certificate)))).
Theorem cfg_read_packet_work_reference input :
 fst (cfg_read_packet_work input) = cfg_read_packet input.
Proof.
 unfold cfg_read_packet_work,cfg_read_packet,collecting_read_list.
 apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_z_work_reference|].
 intros; apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_z_work_reference|].
 intros; apply pbind_work_reference; [apply cfg_read_certificate_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Theorem cfg_read_packet_work_contract input :
 parser_work_contract 285 448 input (cfg_read_packet_work input).
Proof.
 unfold cfg_read_packet_work.
 apply (pbind_work_contract _ _ _ _ 285 4 443).
 - eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply cfg_sites_work_contract.
 - intros; apply (pbind_work_contract _ _ _ _ 285 4 438).
   + eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply cfg_sites_work_contract.
   + intros; apply (pbind_work_contract _ _ _ _ 285 436 1).
     * apply cfg_read_certificate_work_contract.
     * intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Definition cfg_decode_packet_tokens_work input :=
 match input with
 | magic::version::profile::binding::body =>
   if Z.eqb magic 57434343 then
   if andb (andb (Z.eqb version 3) (Z.eqb profile 2)) (Z.eqb binding (-2)) then
     let parsed := cfg_read_packet_work body in
     (match fst parsed with Some(c,nil) => NumericInputDecoded c | _ => NumericInputInvalid end,
      5 + snd parsed)
   else (NumericInputUnsupported,5)
   else (NumericInputInvalid,5)
 | _ => (NumericInputInvalid,5)
 end.
Theorem cfg_decode_packet_tokens_work_reference input :
 fst (cfg_decode_packet_tokens_work input) = cfg_decode_packet_tokens input.
Proof.
 destruct input as [|magic [|version [|profile [|binding body]]]]; try reflexivity.
 unfold cfg_decode_packet_tokens_work,cfg_decode_packet_tokens.
 destruct (Z.eqb magic 57434343); [|reflexivity].
 destruct (andb (andb (Z.eqb version 3) (Z.eqb profile 2)) (Z.eqb binding (-2))); [|reflexivity].
 cbn [fst]; now rewrite cfg_read_packet_work_reference.
Qed.
Theorem cfg_decode_packet_tokens_work_linear input :
 snd (cfg_decode_packet_tokens_work input) <= 285 * List.length input + 453.
Proof.
 destruct input as [|magic [|version [|profile [|binding body]]]]; try (cbn; lia).
 unfold cfg_decode_packet_tokens_work.
 destruct (Z.eqb magic 57434343); [|cbn; lia].
 destruct (andb (andb (Z.eqb version 3) (Z.eqb profile 2)) (Z.eqb binding (-2))); [|cbn; lia].
 pose proof (cfg_read_packet_work_contract body) as H.
 destruct (cfg_read_packet_work body) as [[[packet rest]|] work];
 unfold parser_work_contract in H; cbn [snd fst List.length] in *; intuition nia.
Qed.
Print Assumptions cfg_read_packet_work_reference.
Print Assumptions cfg_read_packet_work_contract.
Print Assumptions cfg_decode_packet_tokens_work_reference.
Print Assumptions cfg_decode_packet_tokens_work_linear.

From WcetProof Require Import LRBoundWire.
Definition cfg_lr_decode_packet_tokens_work input :=
 match input with
 | magic::version::profile::binding::body =>
   if Z.eqb magic 57434343 then
   if andb (andb (Z.eqb version 3) (Z.eqb profile 4)) (Z.eqb binding (-2)) then
     let parsed := cfg_read_packet_work body in
     (match fst parsed with Some(c,nil) => NumericInputDecoded c | _ => NumericInputInvalid end,
      5 + snd parsed)
   else (NumericInputUnsupported,5)
   else (NumericInputInvalid,5)
 | _ => (NumericInputInvalid,5)
 end.
Theorem cfg_lr_decode_packet_tokens_work_reference input :
 fst (cfg_lr_decode_packet_tokens_work input) = cfg_lr_decode_packet_tokens input.
Proof.
 destruct input as [|magic [|version [|profile [|binding body]]]]; try reflexivity.
 unfold cfg_lr_decode_packet_tokens_work,cfg_lr_decode_packet_tokens.
 destruct (Z.eqb magic 57434343); [|reflexivity].
 destruct (andb (andb (Z.eqb version 3) (Z.eqb profile 4)) (Z.eqb binding (-2))); [|reflexivity].
 cbn [fst]; now rewrite cfg_read_packet_work_reference.
Qed.
Theorem cfg_lr_decode_packet_tokens_work_linear input :
 snd (cfg_lr_decode_packet_tokens_work input) <= 285 * List.length input + 453.
Proof.
 destruct input as [|magic [|version [|profile [|binding body]]]]; try (cbn; lia).
 unfold cfg_lr_decode_packet_tokens_work.
 destruct (Z.eqb magic 57434343); [|cbn; lia].
 destruct (andb (andb (Z.eqb version 3) (Z.eqb profile 4)) (Z.eqb binding (-2))); [|cbn; lia].
 pose proof (cfg_read_packet_work_contract body) as H.
 destruct (cfg_read_packet_work body) as [[[packet rest]|] work];
 unfold parser_work_contract in H; cbn [snd fst List.length] in *; intuition nia.
Qed.

Print Assumptions cfg_lr_decode_packet_tokens_work_reference.
Print Assumptions cfg_lr_decode_packet_tokens_work_linear.
