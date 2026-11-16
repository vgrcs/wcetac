(* SPDX-License-Identifier: BSD-3-Clause
   Independent fetch-only LR models. Programs reuse the existing code transport;
   models use distinct document magic and contain no local-delay parameter.
   One instruction-fetch request has size one in the current finite profile. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingCertificateWire
 CfgCertificateWire CfgInputWire CfgFiniteCertificate LocalMachineProgram
 MemoryPipelineCertificateWire MemoryPipelineInputWire MemoryPipelineFinite
 CfgLRBound CfgLRFinite.
Import ListNotations.
Local Open Scope Z_scope.
Record cfg_lr_wire_model := CfgLRWireModel {
 cfg_lr_capacity:nat; cfg_lr_theta:Q; cfg_lr_rho:Q; cfg_lr_region:cfg_finite_value
}.
Record memory_lr_wire_model := MemoryLRWireModel {
 memory_lr_capacity:nat; memory_lr_theta:Q; memory_lr_rho:Q;
 memory_lr_region:memory_finite_value; memory_lr_budget:nat
}.
Definition cfg_lr_read_model : parser cfg_lr_wire_model :=
 letp capacity:=read_nat in letp theta:=read_q in letp rho:=read_q in
 letp region:=cfg_read_value in preturn(CfgLRWireModel capacity theta rho region).
Definition memory_lr_read_model : parser memory_lr_wire_model :=
 letp capacity:=read_nat in letp theta:=read_q in letp rho:=read_q in
 letp region:=memory_read_value in letp budget:=read_nat in
 preturn(MemoryLRWireModel capacity theta rho region budget).
Definition cfg_lr_decode_model := numeric_decode_document 57435081 cfg_lr_read_model.
Definition memory_lr_decode_model := numeric_decode_document 57435091 memory_lr_read_model.
Definition cfg_lr_model_body model :=
 [Z.of_nat(cfg_lr_capacity model)]++collecting_q_tokens(cfg_lr_theta model)++
 collecting_q_tokens(cfg_lr_rho model)++cfg_value_tokens(cfg_lr_region model).
Definition memory_lr_model_body model :=
 [Z.of_nat(memory_lr_capacity model)]++collecting_q_tokens(memory_lr_theta model)++
 collecting_q_tokens(memory_lr_rho model)++memory_value_tokens(memory_lr_region model)++
 [Z.of_nat(memory_lr_budget model)].
Definition cfg_lr_model_tokens model := [57435081;1]++cfg_lr_model_body model.
Definition memory_lr_model_tokens model := [57435091;1]++memory_lr_model_body model.
Definition cfg_lr_admit_input program model :=
 if lr_parameters_validb (cfg_lr_theta model) (cfg_lr_rho model) 1 then
 match cfg_admit_input program
 (LocalMachineParameters (cfg_lr_capacity model) 0,cfg_lr_region model) with
 |NumericInputDecoded input=>NumericInputDecoded(input,(cfg_lr_theta model,cfg_lr_rho model))
 |NumericInputInvalid=>NumericInputInvalid |NumericInputUnsupported=>NumericInputUnsupported end
 else NumericInputInvalid.
Definition memory_lr_admit_input program model :=
 if lr_parameters_validb (memory_lr_theta model) (memory_lr_rho model) 1 then
 match memory_admit_input program
 (LocalMachineParameters (memory_lr_capacity model) 0,memory_lr_region model,memory_lr_budget model) with
 |NumericInputDecoded input=>NumericInputDecoded(input,(memory_lr_theta model,memory_lr_rho model))
 |NumericInputInvalid=>NumericInputInvalid |NumericInputUnsupported=>NumericInputUnsupported end
 else NumericInputInvalid.
Definition cfg_lr_decode_inputs program_bytes model_bytes :=
 match cfg_decode_program program_bytes,cfg_lr_decode_model model_bytes with
 |NumericInputDecoded program,NumericInputDecoded model=>cfg_lr_admit_input program model
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end.
Definition memory_lr_decode_inputs program_bytes model_bytes :=
 match memory_decode_program program_bytes,memory_lr_decode_model model_bytes with
 |NumericInputDecoded program,NumericInputDecoded model=>memory_lr_admit_input program model
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end.

Theorem cfg_lr_model_parse_literal model rest :
 cfg_lr_read_model(cfg_lr_model_body model++rest)=Some(model,rest).
Proof.
 destruct model; unfold cfg_lr_read_model,cfg_lr_model_body; cbn [cfg_lr_capacity cfg_lr_theta cfg_lr_rho cfg_lr_region app].
 repeat rewrite <-app_assoc.
 unfold pbind at 1; rewrite collecting_read_nat_cons_literal.
 unfold pbind at 1; rewrite collecting_read_q_literal.
 unfold pbind at 1; rewrite collecting_read_q_literal.
 unfold pbind at 1; rewrite cfg_value_literal; reflexivity.
Qed.
Theorem memory_lr_model_parse_literal model rest :
 memory_lr_read_model(memory_lr_model_body model++rest)=Some(model,rest).
Proof.
 destruct model; unfold memory_lr_read_model,memory_lr_model_body; cbn [memory_lr_capacity memory_lr_theta memory_lr_rho memory_lr_region memory_lr_budget app].
 repeat rewrite <-app_assoc.
 unfold pbind at 1; rewrite collecting_read_nat_cons_literal.
 unfold pbind at 1; rewrite collecting_read_q_literal.
 unfold pbind at 1; rewrite collecting_read_q_literal.
 unfold pbind at 1; rewrite memory_value_literal.
 unfold pbind at 1; cbn [app]; rewrite collecting_read_nat_cons_literal; reflexivity.
Qed.
Theorem cfg_lr_model_consumes_all bytes model :
 cfg_lr_decode_model bytes=NumericInputDecoded model ->
 exists body,wire_integers(wire_words bytes [])=Some(57435081::1::body) /\
 cfg_lr_read_model body=Some(model,[]).
Proof. apply numeric_document_consumes_all. Qed.
Theorem memory_lr_model_consumes_all bytes model :
 memory_lr_decode_model bytes=NumericInputDecoded model ->
 exists body,wire_integers(wire_words bytes [])=Some(57435091::1::body) /\
 memory_lr_read_model body=Some(model,[]).
Proof. apply numeric_document_consumes_all. Qed.
