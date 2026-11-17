(* SPDX-License-Identifier: BSD-3-Clause
   Independent program/model record transport. Instruction interpretation and
   input admission remain separate from successful parsing. *)
From Stdlib Require Import List ZArith Arith Lia.
From WcetProof Require Import Wire WireParserWork WireParserComposition
 WireCfgValueWork WireCfgCertificateWork WireMemoryCertificateWork WireScalarWork
 CfgInputWire MemoryPipelineInputWire LRInputWire LocalMachineProgram CollectingCertificateWire.
Local Open Scope nat_scope.
Definition cfg_read_code_frame_work :=
 pbind_work read_z_work (fun address =>
 pbind_work (read_list_work read_z_work) (fun tokens =>
 preturn_work (address,tokens))).
Theorem cfg_read_code_frame_work_reference input : fst (cfg_read_code_frame_work input) = cfg_read_code_frame input.
Proof.
 unfold cfg_read_code_frame_work,cfg_read_code_frame,collecting_read_list.
 apply pbind_work_reference; [intros; apply read_z_work_reference|].
 intros address tokens0.
 apply pbind_work_reference; [intros; apply read_list_work_reference; apply read_z_work_reference|].
 intros tokens tokens1.
 apply preturn_work_reference.
Qed.
Theorem cfg_read_code_frame_work_contract input : parser_work_contract 4 8 input (cfg_read_code_frame_work input).
Proof.
 unfold cfg_read_code_frame_work.
 apply (pbind_work_contract _ _ _ _ 4 1 6).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros address tokens0.
 apply (pbind_work_contract _ _ _ _ 4 4 1).
 { eapply parser_work_contract_weaken with (rate:=4) (overhead:=4); try lia; apply cfg_sites_work_contract. }
 intros tokens tokens1.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Print Assumptions cfg_read_code_frame_work_reference.
Print Assumptions cfg_read_code_frame_work_contract.
Theorem cfg_read_code_frame_work_consumes : parser_consumes cfg_read_code_frame_work.
Proof.
 intros input value rest H; rewrite cfg_read_code_frame_work_reference in H.
 destruct input as [|address tail]; [discriminate|].
 change (match collecting_read_list read_z tail with Some (tokens,last)=>Some((address,tokens),last) | None=>None end = Some(value,rest)) in H.
 unfold collecting_read_list in H.
 pose proof (cfg_sites_work_contract tail) as B.
 rewrite <- (read_list_work_reference _ read_z_work read_z tail read_z_work_reference) in H.
 destruct (read_list_work read_z_work tail) as [[[tokens last]|] work]; [|discriminate].
 inversion H; subst; unfold parser_work_contract in B; cbn [fst snd List.length] in *; lia.
Qed.
Lemma cfg_code_frames_work_contract input :
 parser_work_contract 14 11 input (read_list_work cfg_read_code_frame_work input).
Proof.
 change (parser_work_contract (4+8+2) (8+3) input (read_list_work cfg_read_code_frame_work input)).
 apply read_list_consumed_contract; [apply cfg_read_code_frame_work_contract|apply cfg_read_code_frame_work_consumes].
Qed.
Definition cfg_read_program_work :=
 pbind_work read_z_work (fun exit =>
 pbind_work (read_list_work cfg_read_code_frame_work) (fun code =>
 preturn_work (CfgRawProgram exit code))).
Theorem cfg_read_program_work_reference input : fst (cfg_read_program_work input) = cfg_read_program input.
Proof.
 unfold cfg_read_program_work,cfg_read_program,collecting_read_list.
 apply pbind_work_reference; [intros; apply read_z_work_reference|].
 intros exit tokens0.
 apply pbind_work_reference; [intros; apply read_list_work_reference; apply cfg_read_code_frame_work_reference|].
 intros code tokens1.
 apply preturn_work_reference.
Qed.
Theorem cfg_read_program_work_contract input : parser_work_contract 14 15 input (cfg_read_program_work input).
Proof.
 unfold cfg_read_program_work.
 apply (pbind_work_contract _ _ _ _ 14 1 13).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_z_work_contract. }
 intros exit tokens0.
 apply (pbind_work_contract _ _ _ _ 14 11 1).
 { eapply parser_work_contract_weaken with (rate:=14) (overhead:=11); try lia; apply cfg_code_frames_work_contract. }
 intros code tokens1.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Print Assumptions cfg_read_program_work_reference.
Print Assumptions cfg_read_program_work_contract.
Definition cfg_read_model_work :=
 pbind_work read_nat_work (fun capacity =>
 pbind_work read_q_work (fun delay =>
 pbind_work cfg_read_value_work (fun region =>
 preturn_work (LocalMachineParameters capacity delay,region)))).
Theorem cfg_read_model_work_reference input : fst (cfg_read_model_work input) = cfg_read_model input.
Proof.
 unfold cfg_read_model_work,cfg_read_model,collecting_read_list.
 apply pbind_work_reference; [intros; apply read_nat_work_reference|].
 intros capacity tokens0.
 apply pbind_work_reference; [intros; apply read_q_work_reference|].
 intros delay tokens1.
 apply pbind_work_reference; [intros; apply cfg_read_value_work_reference|].
 intros region tokens2.
 apply preturn_work_reference.
Qed.
Theorem cfg_read_model_work_contract input : parser_work_contract 8 24 input (cfg_read_model_work input).
Proof.
 unfold cfg_read_model_work.
 apply (pbind_work_contract _ _ _ _ 8 1 22).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros capacity tokens0.
 apply (pbind_work_contract _ _ _ _ 8 1 20).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_q_work_contract. }
 intros delay tokens1.
 apply (pbind_work_contract _ _ _ _ 8 18 1).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=18); try lia; apply cfg_read_value_work_contract. }
 intros region tokens2.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Print Assumptions cfg_read_model_work_reference.
Print Assumptions cfg_read_model_work_contract.
Definition memory_read_model_work :=
 pbind_work read_nat_work (fun capacity =>
 pbind_work read_q_work (fun delay =>
 pbind_work memory_read_value_work (fun region =>
 pbind_work read_nat_work (fun budget =>
 preturn_work (LocalMachineParameters capacity delay,region,budget))))).
Theorem memory_read_model_work_reference input : fst (memory_read_model_work input) = memory_read_model input.
Proof.
 unfold memory_read_model_work,memory_read_model,collecting_read_list.
 apply pbind_work_reference; [intros; apply read_nat_work_reference|].
 intros capacity tokens0.
 apply pbind_work_reference; [intros; apply read_q_work_reference|].
 intros delay tokens1.
 apply pbind_work_reference; [intros; apply memory_read_value_work_reference|].
 intros region tokens2.
 apply pbind_work_reference; [intros; apply read_nat_work_reference|].
 intros budget tokens3.
 apply preturn_work_reference.
Qed.
Theorem memory_read_model_work_contract input : parser_work_contract 10 39 input (memory_read_model_work input).
Proof.
 unfold memory_read_model_work.
 apply (pbind_work_contract _ _ _ _ 10 1 37).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros capacity tokens0.
 apply (pbind_work_contract _ _ _ _ 10 1 35).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_q_work_contract. }
 intros delay tokens1.
 apply (pbind_work_contract _ _ _ _ 10 31 3).
 { eapply parser_work_contract_weaken with (rate:=10) (overhead:=31); try lia; apply memory_read_value_work_contract. }
 intros region tokens2.
 apply (pbind_work_contract _ _ _ _ 10 1 1).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros budget tokens3.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Print Assumptions memory_read_model_work_reference.
Print Assumptions memory_read_model_work_contract.
Definition cfg_lr_read_model_work :=
 pbind_work read_nat_work (fun capacity =>
 pbind_work read_q_work (fun theta =>
 pbind_work read_q_work (fun rho =>
 pbind_work cfg_read_value_work (fun region =>
 preturn_work (CfgLRWireModel capacity theta rho region))))).
Theorem cfg_lr_read_model_work_reference input : fst (cfg_lr_read_model_work input) = cfg_lr_read_model input.
Proof.
 unfold cfg_lr_read_model_work,cfg_lr_read_model,collecting_read_list.
 apply pbind_work_reference; [intros; apply read_nat_work_reference|].
 intros capacity tokens0.
 apply pbind_work_reference; [intros; apply read_q_work_reference|].
 intros theta tokens1.
 apply pbind_work_reference; [intros; apply read_q_work_reference|].
 intros rho tokens2.
 apply pbind_work_reference; [intros; apply cfg_read_value_work_reference|].
 intros region tokens3.
 apply preturn_work_reference.
Qed.
Theorem cfg_lr_read_model_work_contract input : parser_work_contract 8 26 input (cfg_lr_read_model_work input).
Proof.
 unfold cfg_lr_read_model_work.
 apply (pbind_work_contract _ _ _ _ 8 1 24).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros capacity tokens0.
 apply (pbind_work_contract _ _ _ _ 8 1 22).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_q_work_contract. }
 intros theta tokens1.
 apply (pbind_work_contract _ _ _ _ 8 1 20).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_q_work_contract. }
 intros rho tokens2.
 apply (pbind_work_contract _ _ _ _ 8 18 1).
 { eapply parser_work_contract_weaken with (rate:=8) (overhead:=18); try lia; apply cfg_read_value_work_contract. }
 intros region tokens3.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Print Assumptions cfg_lr_read_model_work_reference.
Print Assumptions cfg_lr_read_model_work_contract.
Definition memory_lr_read_model_work :=
 pbind_work read_nat_work (fun capacity =>
 pbind_work read_q_work (fun theta =>
 pbind_work read_q_work (fun rho =>
 pbind_work memory_read_value_work (fun region =>
 pbind_work read_nat_work (fun budget =>
 preturn_work (MemoryLRWireModel capacity theta rho region budget)))))).
Theorem memory_lr_read_model_work_reference input : fst (memory_lr_read_model_work input) = memory_lr_read_model input.
Proof.
 unfold memory_lr_read_model_work,memory_lr_read_model,collecting_read_list.
 apply pbind_work_reference; [intros; apply read_nat_work_reference|].
 intros capacity tokens0.
 apply pbind_work_reference; [intros; apply read_q_work_reference|].
 intros theta tokens1.
 apply pbind_work_reference; [intros; apply read_q_work_reference|].
 intros rho tokens2.
 apply pbind_work_reference; [intros; apply memory_read_value_work_reference|].
 intros region tokens3.
 apply pbind_work_reference; [intros; apply read_nat_work_reference|].
 intros budget tokens4.
 apply preturn_work_reference.
Qed.
Theorem memory_lr_read_model_work_contract input : parser_work_contract 10 41 input (memory_lr_read_model_work input).
Proof.
 unfold memory_lr_read_model_work.
 apply (pbind_work_contract _ _ _ _ 10 1 39).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros capacity tokens0.
 apply (pbind_work_contract _ _ _ _ 10 1 37).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_q_work_contract. }
 intros theta tokens1.
 apply (pbind_work_contract _ _ _ _ 10 1 35).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_q_work_contract. }
 intros rho tokens2.
 apply (pbind_work_contract _ _ _ _ 10 31 3).
 { eapply parser_work_contract_weaken with (rate:=10) (overhead:=31); try lia; apply memory_read_value_work_contract. }
 intros region tokens3.
 apply (pbind_work_contract _ _ _ _ 10 1 1).
 { eapply parser_work_contract_weaken with (rate:=1) (overhead:=1); try lia; apply read_nat_work_contract. }
 intros budget tokens4.
 eapply parser_work_contract_weaken with (rate:=0) (overhead:=1); try lia; apply preturn_work_contract.
Qed.
Print Assumptions memory_lr_read_model_work_reference.
Print Assumptions memory_lr_read_model_work_contract.

From WcetProof Require Import WireDocumentWork WireIntegerWork.
From Stdlib Require Import String.
Definition cfg_decode_program_work convert := document_decode_work 57435060%Z cfg_read_program_work convert.
Theorem cfg_decode_program_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_decode_program_work convert input)=cfg_decode_program input.
Proof. intro H; apply document_decode_work_reference; [apply cfg_read_program_work_reference|exact H]. Qed.
Theorem cfg_decode_program_work_bound convert input :
 snd(cfg_decode_program_work convert input) <= 19*String.length input+21+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (document_decode_work_bound _ 57435060%Z cfg_read_program_work 14 15 convert input cfg_read_program_work_contract) as H.
 cbn zeta in H; unfold cfg_decode_program_work; lia. Qed.
Print Assumptions cfg_decode_program_work_bound.
Definition memory_decode_program_work convert := document_decode_work 57435070%Z cfg_read_program_work convert.
Theorem memory_decode_program_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_decode_program_work convert input)=memory_decode_program input.
Proof. intro H; apply document_decode_work_reference; [apply cfg_read_program_work_reference|exact H]. Qed.
Theorem memory_decode_program_work_bound convert input :
 snd(memory_decode_program_work convert input) <= 19*String.length input+21+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (document_decode_work_bound _ 57435070%Z cfg_read_program_work 14 15 convert input cfg_read_program_work_contract) as H.
 cbn zeta in H; unfold memory_decode_program_work; lia. Qed.
Print Assumptions memory_decode_program_work_bound.
Definition cfg_decode_model_work convert := document_decode_work 57435061%Z cfg_read_model_work convert.
Theorem cfg_decode_model_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_decode_model_work convert input)=cfg_decode_model input.
Proof. intro H; apply document_decode_work_reference; [apply cfg_read_model_work_reference|exact H]. Qed.
Theorem cfg_decode_model_work_bound convert input :
 snd(cfg_decode_model_work convert input) <= 13*String.length input+30+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (document_decode_work_bound _ 57435061%Z cfg_read_model_work 8 24 convert input cfg_read_model_work_contract) as H.
 cbn zeta in H; unfold cfg_decode_model_work; lia. Qed.
Print Assumptions cfg_decode_model_work_bound.
Definition memory_decode_model_work convert := document_decode_work 57435071%Z memory_read_model_work convert.
Theorem memory_decode_model_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_decode_model_work convert input)=memory_decode_model input.
Proof. intro H; apply document_decode_work_reference; [apply memory_read_model_work_reference|exact H]. Qed.
Theorem memory_decode_model_work_bound convert input :
 snd(memory_decode_model_work convert input) <= 15*String.length input+45+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (document_decode_work_bound _ 57435071%Z memory_read_model_work 10 39 convert input memory_read_model_work_contract) as H.
 cbn zeta in H; unfold memory_decode_model_work; lia. Qed.
Print Assumptions memory_decode_model_work_bound.
Definition cfg_lr_decode_model_work convert := document_decode_work 57435081%Z cfg_lr_read_model_work convert.
Theorem cfg_lr_decode_model_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_lr_decode_model_work convert input)=cfg_lr_decode_model input.
Proof. intro H; apply document_decode_work_reference; [apply cfg_lr_read_model_work_reference|exact H]. Qed.
Theorem cfg_lr_decode_model_work_bound convert input :
 snd(cfg_lr_decode_model_work convert input) <= 13*String.length input+32+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (document_decode_work_bound _ 57435081%Z cfg_lr_read_model_work 8 26 convert input cfg_lr_read_model_work_contract) as H.
 cbn zeta in H; unfold cfg_lr_decode_model_work; lia. Qed.
Print Assumptions cfg_lr_decode_model_work_bound.
Definition memory_lr_decode_model_work convert := document_decode_work 57435091%Z memory_lr_read_model_work convert.
Theorem memory_lr_decode_model_work_reference convert input :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_lr_decode_model_work convert input)=memory_lr_decode_model input.
Proof. intro H; apply document_decode_work_reference; [apply memory_lr_read_model_work_reference|exact H]. Qed.
Theorem memory_lr_decode_model_work_bound convert input :
 snd(memory_lr_decode_model_work convert input) <= 15*String.length input+47+
 wire_conversion_work convert(wire_words input nil).
Proof.
 pose proof (document_decode_work_bound _ 57435091%Z memory_lr_read_model_work 10 41 convert input memory_lr_read_model_work_contract) as H.
 cbn zeta in H; unfold memory_lr_decode_model_work; lia. Qed.
Print Assumptions memory_lr_decode_model_work_bound.

From WcetProof Require Import NumericInputWire.
Definition cfg_decode_inputs_work convert program_bytes model_bytes :=
 let program:=cfg_decode_program_work convert program_bytes in
 let model:=cfg_decode_model_work convert model_bytes in
 (match fst program,fst model with
 |NumericInputDecoded p,NumericInputDecoded m=>cfg_admit_input p m
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end,S(snd program+snd model)).
Theorem cfg_decode_inputs_work_reference convert program_bytes model_bytes :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_decode_inputs_work convert program_bytes model_bytes) =
 cfg_decode_inputs program_bytes model_bytes.
Proof.
 intro H; unfold cfg_decode_inputs_work,cfg_decode_inputs; cbn [fst].
 rewrite cfg_decode_program_work_reference,cfg_decode_model_work_reference by exact H; reflexivity.
Qed.
Definition memory_decode_inputs_work convert program_bytes model_bytes :=
 let program:=memory_decode_program_work convert program_bytes in
 let model:=memory_decode_model_work convert model_bytes in
 (match fst program,fst model with
 |NumericInputDecoded p,NumericInputDecoded m=>memory_admit_input p m
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end,S(snd program+snd model)).
Theorem memory_decode_inputs_work_reference convert program_bytes model_bytes :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_decode_inputs_work convert program_bytes model_bytes) =
 memory_decode_inputs program_bytes model_bytes.
Proof.
 intro H; unfold memory_decode_inputs_work,memory_decode_inputs; cbn [fst].
 rewrite memory_decode_program_work_reference,memory_decode_model_work_reference by exact H; reflexivity.
Qed.
Definition cfg_lr_decode_inputs_work convert program_bytes model_bytes :=
 let program:=cfg_decode_program_work convert program_bytes in
 let model:=cfg_lr_decode_model_work convert model_bytes in
 (match fst program,fst model with
 |NumericInputDecoded p,NumericInputDecoded m=>cfg_lr_admit_input p m
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end,S(snd program+snd model)).
Theorem cfg_lr_decode_inputs_work_reference convert program_bytes model_bytes :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(cfg_lr_decode_inputs_work convert program_bytes model_bytes) =
 cfg_lr_decode_inputs program_bytes model_bytes.
Proof.
 intro H; unfold cfg_lr_decode_inputs_work,cfg_lr_decode_inputs; cbn [fst].
 rewrite cfg_decode_program_work_reference,cfg_lr_decode_model_work_reference by exact H; reflexivity.
Qed.
Definition memory_lr_decode_inputs_work convert program_bytes model_bytes :=
 let program:=memory_decode_program_work convert program_bytes in
 let model:=memory_lr_decode_model_work convert model_bytes in
 (match fst program,fst model with
 |NumericInputDecoded p,NumericInputDecoded m=>memory_lr_admit_input p m
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end,S(snd program+snd model)).
Theorem memory_lr_decode_inputs_work_reference convert program_bytes model_bytes :
 (forall word,fst(convert word)=wire_integer word) ->
 fst(memory_lr_decode_inputs_work convert program_bytes model_bytes) =
 memory_lr_decode_inputs program_bytes model_bytes.
Proof.
 intro H; unfold memory_lr_decode_inputs_work,memory_lr_decode_inputs; cbn [fst].
 rewrite memory_decode_program_work_reference,memory_lr_decode_model_work_reference by exact H; reflexivity.
Qed.

Definition input_conversion_invocation word := (wire_integer word,1%nat).
Definition cfg_decode_inputs_measured program model :=
 fst(cfg_decode_inputs_work input_conversion_invocation program model).
Definition memory_decode_inputs_measured program model :=
 fst(memory_decode_inputs_work input_conversion_invocation program model).
Definition cfg_lr_decode_inputs_measured program model :=
 fst(cfg_lr_decode_inputs_work input_conversion_invocation program model).
Definition memory_lr_decode_inputs_measured program model :=
 fst(memory_lr_decode_inputs_work input_conversion_invocation program model).
Lemma cfg_decode_inputs_measured_reference program model :
 cfg_decode_inputs_measured program model=cfg_decode_inputs program model.
Proof. apply cfg_decode_inputs_work_reference; reflexivity. Qed.
Lemma memory_decode_inputs_measured_reference program model :
 memory_decode_inputs_measured program model=memory_decode_inputs program model.
Proof. apply memory_decode_inputs_work_reference; reflexivity. Qed.
Lemma cfg_lr_decode_inputs_measured_reference program model :
 cfg_lr_decode_inputs_measured program model=cfg_lr_decode_inputs program model.
Proof. apply cfg_lr_decode_inputs_work_reference; reflexivity. Qed.
Lemma memory_lr_decode_inputs_measured_reference program model :
 memory_lr_decode_inputs_measured program model=memory_lr_decode_inputs program model.
Proof. apply memory_lr_decode_inputs_work_reference; reflexivity. Qed.
