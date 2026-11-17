(* SPDX-License-Identifier: BSD-3-Clause
   Executable measured packet decoding for all supported consumer profiles. *)
From Stdlib Require Import List String Arith Lia.
From WcetProof Require Import Wire WirePacketDecodeWork WireIntegerWork WireInputWork
 WireCfgPacketWork WireMemoryPacketWork CfgBoundWire MemoryPipelineBoundWire LRBoundWire.
Local Open Scope nat_scope.
Definition cfg_decode_packet_work convert := packet_decode_work cfg_decode_packet_tokens_work convert.
Theorem cfg_decode_packet_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_decode_packet_work convert input)=cfg_decode_packet input.
Proof. intro H; apply packet_decode_work_reference; [apply cfg_decode_packet_tokens_work_reference|exact H]. Qed.
Theorem cfg_decode_packet_work_bound convert input :
 snd(cfg_decode_packet_work convert input)<=291*String.length input+456+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (packet_decode_work_bound _ cfg_decode_packet_tokens_work 285 453 convert input cfg_decode_packet_tokens_work_linear) as H.
 unfold cfg_decode_packet_work; lia.
Qed.
Definition cfg_decode_packet_measured input := fst(cfg_decode_packet_work input_conversion_invocation input).
Theorem cfg_decode_packet_measured_reference input :
 cfg_decode_packet_measured input=cfg_decode_packet input.
Proof. apply cfg_decode_packet_work_reference; reflexivity. Qed.
Print Assumptions cfg_decode_packet_work_bound.
Definition memory_decode_packet_work convert := packet_decode_work memory_decode_packet_tokens_work convert.
Theorem memory_decode_packet_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_decode_packet_work convert input)=memory_decode_packet input.
Proof. intro H; apply packet_decode_work_reference; [apply memory_decode_packet_tokens_work_reference|exact H]. Qed.
Theorem memory_decode_packet_work_bound convert input :
 snd(memory_decode_packet_work convert input)<=304*String.length input+463+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (packet_decode_work_bound _ memory_decode_packet_tokens_work 298 460 convert input memory_decode_packet_tokens_work_linear) as H.
 unfold memory_decode_packet_work; lia.
Qed.
Definition memory_decode_packet_measured input := fst(memory_decode_packet_work input_conversion_invocation input).
Theorem memory_decode_packet_measured_reference input :
 memory_decode_packet_measured input=memory_decode_packet input.
Proof. apply memory_decode_packet_work_reference; reflexivity. Qed.
Print Assumptions memory_decode_packet_work_bound.
Definition cfg_lr_decode_packet_work convert := packet_decode_work cfg_lr_decode_packet_tokens_work convert.
Theorem cfg_lr_decode_packet_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_lr_decode_packet_work convert input)=cfg_lr_decode_packet input.
Proof. intro H; apply packet_decode_work_reference; [apply cfg_lr_decode_packet_tokens_work_reference|exact H]. Qed.
Theorem cfg_lr_decode_packet_work_bound convert input :
 snd(cfg_lr_decode_packet_work convert input)<=291*String.length input+456+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (packet_decode_work_bound _ cfg_lr_decode_packet_tokens_work 285 453 convert input cfg_lr_decode_packet_tokens_work_linear) as H.
 unfold cfg_lr_decode_packet_work; lia.
Qed.
Definition cfg_lr_decode_packet_measured input := fst(cfg_lr_decode_packet_work input_conversion_invocation input).
Theorem cfg_lr_decode_packet_measured_reference input :
 cfg_lr_decode_packet_measured input=cfg_lr_decode_packet input.
Proof. apply cfg_lr_decode_packet_work_reference; reflexivity. Qed.
Print Assumptions cfg_lr_decode_packet_work_bound.
Definition memory_lr_decode_packet_work convert := packet_decode_work memory_lr_decode_packet_tokens_work convert.
Theorem memory_lr_decode_packet_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_lr_decode_packet_work convert input)=memory_lr_decode_packet input.
Proof. intro H; apply packet_decode_work_reference; [apply memory_lr_decode_packet_tokens_work_reference|exact H]. Qed.
Theorem memory_lr_decode_packet_work_bound convert input :
 snd(memory_lr_decode_packet_work convert input)<=304*String.length input+463+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (packet_decode_work_bound _ memory_lr_decode_packet_tokens_work 298 460 convert input memory_lr_decode_packet_tokens_work_linear) as H.
 unfold memory_lr_decode_packet_work; lia.
Qed.
Definition memory_lr_decode_packet_measured input := fst(memory_lr_decode_packet_work input_conversion_invocation input).
Theorem memory_lr_decode_packet_measured_reference input :
 memory_lr_decode_packet_measured input=memory_lr_decode_packet input.
Proof. apply memory_lr_decode_packet_work_reference; reflexivity. Qed.
Print Assumptions memory_lr_decode_packet_work_bound.
