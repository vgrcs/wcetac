(* SPDX-License-Identifier: BSD-3-Clause
   Program/model-bound local CFG certificate envelope. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 WireMemoryCertificateWork WireCfgCertificateWork MemoryPipelineBoundWire CollectingCertificateWire NumericInputWire.
Local Open Scope nat_scope.
Definition memory_read_packet_work :=
 pbind_work (read_list_work read_z_work) (fun program =>
 pbind_work (read_list_work read_z_work) (fun model =>
 pbind_work memory_read_certificate_work (fun certificate =>
 preturn_work (MemoryBoundPacket program model certificate)))).
Theorem memory_read_packet_work_reference input :
 fst (memory_read_packet_work input) = memory_read_packet input.
Proof.
 unfold memory_read_packet_work,memory_read_packet,collecting_read_list.
 apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_z_work_reference|].
 intros; apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_z_work_reference|].
 intros; apply pbind_work_reference; [apply memory_read_certificate_work_reference|].
 intros; apply preturn_work_reference.
Qed.
Theorem memory_read_packet_work_contract input :
 parser_work_contract 298 455 input (memory_read_packet_work input).
Proof.
 unfold memory_read_packet_work.
 apply (pbind_work_contract _ _ _ _ 298 4 450).
 - eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply cfg_sites_work_contract.
 - intros; apply (pbind_work_contract _ _ _ _ 298 4 445).
   + eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply cfg_sites_work_contract.
   + intros; apply (pbind_work_contract _ _ _ _ 298 443 1).
     * apply memory_read_certificate_work_contract.
     * intros; eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Definition memory_decode_packet_tokens_work input :=
 match input with
 | magic::version::profile::binding::body =>
   if Z.eqb magic 57434343 then
   if andb (andb (Z.eqb version 3) (Z.eqb profile 3)) (Z.eqb binding (-2)) then
     let parsed := memory_read_packet_work body in
     (match fst parsed with Some(c,nil) => NumericInputDecoded c | _ => NumericInputInvalid end,
      5 + snd parsed)
   else (NumericInputUnsupported,5)
   else (NumericInputInvalid,5)
 | _ => (NumericInputInvalid,5)
 end.
Theorem memory_decode_packet_tokens_work_reference input :
 fst (memory_decode_packet_tokens_work input) = memory_decode_packet_tokens input.
Proof.
 destruct input as [|magic [|version [|profile [|binding body]]]]; try reflexivity.
 unfold memory_decode_packet_tokens_work,memory_decode_packet_tokens.
 destruct (Z.eqb magic 57434343); [|reflexivity].
 destruct (andb (andb (Z.eqb version 3) (Z.eqb profile 3)) (Z.eqb binding (-2))); [|reflexivity].
 cbn [fst]; now rewrite memory_read_packet_work_reference.
Qed.
Theorem memory_decode_packet_tokens_work_linear input :
 snd (memory_decode_packet_tokens_work input) <= 298 * List.length input + 460.
Proof.
 destruct input as [|magic [|version [|profile [|binding body]]]]; try (cbn; lia).
 unfold memory_decode_packet_tokens_work.
 destruct (Z.eqb magic 57434343); [|cbn; lia].
 destruct (andb (andb (Z.eqb version 3) (Z.eqb profile 3)) (Z.eqb binding (-2))); [|cbn; lia].
 pose proof (memory_read_packet_work_contract body) as H.
 destruct (memory_read_packet_work body) as [[[packet rest]|] work];
 unfold parser_work_contract in H; cbn [snd fst List.length] in *; intuition nia.
Qed.
Print Assumptions memory_read_packet_work_reference.
Print Assumptions memory_read_packet_work_contract.
Print Assumptions memory_decode_packet_tokens_work_reference.
Print Assumptions memory_decode_packet_tokens_work_linear.

From WcetProof Require Import LRBoundWire.
Definition memory_lr_decode_packet_tokens_work input :=
 match input with
 | magic::version::profile::binding::body =>
   if Z.eqb magic 57434343 then
   if andb (andb (Z.eqb version 3) (Z.eqb profile 5)) (Z.eqb binding (-2)) then
     let parsed := memory_read_packet_work body in
     (match fst parsed with Some(c,nil) => NumericInputDecoded c | _ => NumericInputInvalid end,
      5 + snd parsed)
   else (NumericInputUnsupported,5)
   else (NumericInputInvalid,5)
 | _ => (NumericInputInvalid,5)
 end.
Theorem memory_lr_decode_packet_tokens_work_reference input :
 fst (memory_lr_decode_packet_tokens_work input) = memory_lr_decode_packet_tokens input.
Proof.
 destruct input as [|magic [|version [|profile [|binding body]]]]; try reflexivity.
 unfold memory_lr_decode_packet_tokens_work,memory_lr_decode_packet_tokens.
 destruct (Z.eqb magic 57434343); [|reflexivity].
 destruct (andb (andb (Z.eqb version 3) (Z.eqb profile 5)) (Z.eqb binding (-2))); [|reflexivity].
 cbn [fst]; now rewrite memory_read_packet_work_reference.
Qed.
Theorem memory_lr_decode_packet_tokens_work_linear input :
 snd (memory_lr_decode_packet_tokens_work input) <= 298 * List.length input + 460.
Proof.
 destruct input as [|magic [|version [|profile [|binding body]]]]; try (cbn; lia).
 unfold memory_lr_decode_packet_tokens_work.
 destruct (Z.eqb magic 57434343); [|cbn; lia].
 destruct (andb (andb (Z.eqb version 3) (Z.eqb profile 5)) (Z.eqb binding (-2))); [|cbn; lia].
 pose proof (memory_read_packet_work_contract body) as H.
 destruct (memory_read_packet_work body) as [[[packet rest]|] work];
 unfold parser_work_contract in H; cbn [snd fst List.length] in *; intuition nia.
Qed.

Print Assumptions memory_lr_decode_packet_tokens_work_reference.
Print Assumptions memory_lr_decode_packet_tokens_work_linear.
