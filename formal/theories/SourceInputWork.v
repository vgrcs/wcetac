(* SPDX-License-Identifier: BSD-3-Clause
   Assembly adapters retain model decoding and admission invocation costs.
   Parsing, layout and source-code reconstruction retain their separate
   F(source) cost; admission internals remain explicit domain costs. *)
From Stdlib Require Import List Arith Lia.
From WcetProof Require Import Wire WireInputWork CfgAssemblyInput MemoryAssemblyInput
 NumericInputWire CfgInputWire MemoryPipelineInputWire LRInputWire.
Definition cfg_source_inputs_work convert source model :=
 let code:=cfg_source_code source in
 let decoded:=cfg_decode_model_work convert model in
 (match code,fst decoded with
 |NumericInputDecoded loaded,NumericInputDecoded parameters=>cfg_admit_input(cfg_source_raw loaded)parameters
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end,S(snd decoded)).
Theorem cfg_source_inputs_work_reference convert source model :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_source_inputs_work convert source model)=cfg_source_decode_inputs source model.
Proof.
 intro H;unfold cfg_source_inputs_work,cfg_source_decode_inputs;cbn [fst].
 rewrite cfg_decode_model_work_reference by exact H;reflexivity.
Qed.
Definition cfg_source_inputs_work_measured source model :=fst(cfg_source_inputs_work input_conversion_invocation source model).
Theorem cfg_source_inputs_work_measured_reference source model :
 cfg_source_inputs_work_measured source model=cfg_source_decode_inputs source model.
Proof. apply cfg_source_inputs_work_reference;reflexivity. Qed.
Definition cfg_source_lr_inputs_work convert source model :=
 let code:=cfg_source_code source in
 let decoded:=cfg_lr_decode_model_work convert model in
 (match code,fst decoded with
 |NumericInputDecoded loaded,NumericInputDecoded parameters=>cfg_lr_admit_input(cfg_source_raw loaded)parameters
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end,S(snd decoded)).
Theorem cfg_source_lr_inputs_work_reference convert source model :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_source_lr_inputs_work convert source model)=cfg_source_lr_decode_inputs source model.
Proof.
 intro H;unfold cfg_source_lr_inputs_work,cfg_source_lr_decode_inputs;cbn [fst].
 rewrite cfg_lr_decode_model_work_reference by exact H;reflexivity.
Qed.
Definition cfg_source_lr_inputs_work_measured source model :=fst(cfg_source_lr_inputs_work input_conversion_invocation source model).
Theorem cfg_source_lr_inputs_work_measured_reference source model :
 cfg_source_lr_inputs_work_measured source model=cfg_source_lr_decode_inputs source model.
Proof. apply cfg_source_lr_inputs_work_reference;reflexivity. Qed.
Definition memory_source_inputs_work convert source model :=
 let code:=memory_source_decode_code source in
 let decoded:=memory_decode_model_work convert model in
 (match code,fst decoded with
 |NumericInputDecoded loaded,NumericInputDecoded parameters=>memory_admit_input(memory_source_raw loaded)parameters
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end,S(snd decoded)).
Theorem memory_source_inputs_work_reference convert source model :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_source_inputs_work convert source model)=memory_source_decode_inputs source model.
Proof.
 intro H;unfold memory_source_inputs_work,memory_source_decode_inputs;cbn [fst].
 rewrite memory_decode_model_work_reference by exact H;reflexivity.
Qed.
Definition memory_source_inputs_work_measured source model :=fst(memory_source_inputs_work input_conversion_invocation source model).
Theorem memory_source_inputs_work_measured_reference source model :
 memory_source_inputs_work_measured source model=memory_source_decode_inputs source model.
Proof. apply memory_source_inputs_work_reference;reflexivity. Qed.
Definition memory_source_lr_inputs_work convert source model :=
 let code:=memory_source_decode_code source in
 let decoded:=memory_lr_decode_model_work convert model in
 (match code,fst decoded with
 |NumericInputDecoded loaded,NumericInputDecoded parameters=>memory_lr_admit_input(memory_source_raw loaded)parameters
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end,S(snd decoded)).
Theorem memory_source_lr_inputs_work_reference convert source model :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_source_lr_inputs_work convert source model)=memory_source_lr_decode_inputs source model.
Proof.
 intro H;unfold memory_source_lr_inputs_work,memory_source_lr_decode_inputs;cbn [fst].
 rewrite memory_lr_decode_model_work_reference by exact H;reflexivity.
Qed.
Definition memory_source_lr_inputs_work_measured source model :=fst(memory_source_lr_inputs_work input_conversion_invocation source model).
Theorem memory_source_lr_inputs_work_measured_reference source model :
 memory_source_lr_inputs_work_measured source model=memory_source_lr_decode_inputs source model.
Proof. apply memory_source_lr_inputs_work_reference;reflexivity. Qed.

From Stdlib Require Import String.
From WcetProof Require Import WireIntegerWork.
Local Open Scope nat_scope.
Theorem cfg_source_inputs_work_bound convert source model :
 snd(cfg_source_inputs_work convert source model)<= 13*String.length model+31+
 wire_conversion_work convert(wire_words model nil).
Proof.
 unfold cfg_source_inputs_work;cbn [snd].
 pose proof(cfg_decode_model_work_bound convert model);lia.
Qed.
Print Assumptions cfg_source_inputs_work_bound.
Theorem cfg_source_lr_inputs_work_bound convert source model :
 snd(cfg_source_lr_inputs_work convert source model)<= 13*String.length model+33+
 wire_conversion_work convert(wire_words model nil).
Proof.
 unfold cfg_source_lr_inputs_work;cbn [snd].
 pose proof(cfg_lr_decode_model_work_bound convert model);lia.
Qed.
Print Assumptions cfg_source_lr_inputs_work_bound.
Theorem memory_source_inputs_work_bound convert source model :
 snd(memory_source_inputs_work convert source model)<= 15*String.length model+46+
 wire_conversion_work convert(wire_words model nil).
Proof.
 unfold memory_source_inputs_work;cbn [snd].
 pose proof(memory_decode_model_work_bound convert model);lia.
Qed.
Print Assumptions memory_source_inputs_work_bound.
Theorem memory_source_lr_inputs_work_bound convert source model :
 snd(memory_source_lr_inputs_work convert source model)<= 15*String.length model+48+
 wire_conversion_work convert(wire_words model nil).
Proof.
 unfold memory_source_lr_inputs_work;cbn [snd].
 pose proof(memory_lr_decode_model_work_bound convert model);lia.
Qed.
Print Assumptions memory_source_lr_inputs_work_bound.
