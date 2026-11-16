(* SPDX-License-Identifier: BSD-3-Clause
   Verified assembly-to-CFG input adapter. Image base is zero; the independent
   model retains the entry PC. The exit is derived from the source layout. *)
From Stdlib Require Import List String Bool ZArith Lia.
From WcetProof Require Import AssemblySyntax AssemblyParse AssemblyValueSource
 AssemblyOrderSource AssemblyOrderSourceLayout AssemblyOrderSourceCorrespondence
 AssemblySourceMeaning AssemblySourceLayout AssemblySourceCorrespondence NumericInputWire CfgInputWire
 CfgFiniteCertificate LRInputWire.
Import ListNotations.
Local Open Scope Z_scope.
Definition cfg_source_code source :=
 match assembly_parse_source source with
 | NumericInputDecoded statements=>match loop_source_symbols 0 statements with
   | Some labels=>match order_source_code labels 0 statements with
     |Some code=>NumericInputDecoded code|None=>NumericInputUnsupported end
   | None=>NumericInputInvalid end
 | NumericInputInvalid=>NumericInputInvalid
 | NumericInputUnsupported=>NumericInputUnsupported end.
Definition cfg_source_exit (code:list(Z*AssemblyOrderSemantics.order_instruction)) := 4*Z.of_nat(List.length code).
Definition cfg_source_raw code := CfgRawProgram (cfg_source_exit code)
 (map(fun item=>(fst item,cfg_instruction_tokens(snd item)))code).
Definition cfg_source_decode_inputs source model :=
 match cfg_source_code source,cfg_decode_model model with
 |NumericInputDecoded code,NumericInputDecoded parameters=>cfg_admit_input(cfg_source_raw code)parameters
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end.
Definition cfg_source_lr_decode_inputs source model :=
 match cfg_source_code source,cfg_lr_decode_model model with
 |NumericInputDecoded code,NumericInputDecoded parameters=>cfg_lr_admit_input(cfg_source_raw code)parameters
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end.
Definition cfg_source_input_meaning source input := exists statements,
 source_document_meaning source statements /\
 NoDup(map fst(source_labels 0 statements)) /\
 order_source_layout(source_labels 0 statements)0 statements(cfg_input_code input) /\
 cfg_input_exit input=source_end 0 statements.
Lemma cfg_source_code_load source code :
 cfg_source_code source=NumericInputDecoded code -> order_load_source source=Some code.
Proof.
 unfold cfg_source_code,order_load_source.
 destruct(assembly_parse_source source); try discriminate.
 destruct(loop_source_symbols 0 value); try discriminate.
 destruct(order_source_code l 0 value); try discriminate.
 intro H; inversion H; reflexivity.
Qed.
Lemma cfg_source_admit_shape code model input :
 cfg_admit_input(cfg_source_raw code)model=NumericInputDecoded input ->
 cfg_input_code input=code /\ cfg_input_exit input=cfg_source_exit code.
Proof.
 unfold cfg_admit_input,cfg_source_raw; cbn [cfg_raw_frames cfg_raw_exit].
 rewrite cfg_code_roundtrip.
 destruct(LocalMachineProgram.local_machine_parameters_admitted(fst model) && cfg_finite_value_admitted(snd model)); try discriminate.
 destruct(CfgInputAdmission.cfg_code_supported code); try discriminate.
 intro H; inversion H; auto.
Qed.
Lemma cfg_source_shape_meaning source code input :
 cfg_source_code source=NumericInputDecoded code ->
 cfg_input_code input=code -> cfg_input_exit input=cfg_source_exit code ->
 cfg_source_input_meaning source input.
Proof.
 intros Hload Hcode Hexit; apply cfg_source_code_load in Hload.
 destruct(order_source_load_sound _ _ Hload)as[statements[Hp[Hd[Hnd Hl]]]].
 exists statements; split;[exact Hd|];split;[exact Hnd|];split.
 - now rewrite Hcode.
 - rewrite Hexit; unfold cfg_source_exit.
   rewrite(order_source_layout_end _ _ _ _ Hl); lia.
Qed.
Theorem cfg_source_decode_meaning source model input :
 cfg_source_decode_inputs source model=NumericInputDecoded input ->
 cfg_source_input_meaning source input.
Proof.
 unfold cfg_source_decode_inputs.
 destruct(cfg_source_code source)as[code| |]eqn:Hcode;
 destruct(cfg_decode_model model)as[parameters| |];try discriminate.
 intro H;apply cfg_source_admit_shape in H as[Hi He].
 eapply cfg_source_shape_meaning;eauto.
Qed.
Theorem cfg_source_lr_decode_meaning source model input theta rho :
 cfg_source_lr_decode_inputs source model=NumericInputDecoded(input,(theta,rho)) ->
 cfg_source_input_meaning source input.
Proof.
 unfold cfg_source_lr_decode_inputs.
 destruct(cfg_source_code source)as[code| |]eqn:Hcode;
 destruct(cfg_lr_decode_model model)as[parameters| |];try discriminate.
 unfold cfg_lr_admit_input.
 destruct(CfgLRBound.lr_parameters_validb _ _ _);try discriminate.
 destruct(cfg_admit_input _ _)as[decoded| |]eqn:Hi;try discriminate.
 intro H;inversion H;subst.
 apply cfg_source_admit_shape in Hi as[Hc He].
 eapply cfg_source_shape_meaning;eauto.
Qed.
Theorem cfg_source_meaning_steps source input : cfg_source_input_meaning source input ->
 exists statements,source_document_meaning source statements /\
 (forall s t,AssemblyOrderSourceMeaning.order_source_step statements s t <->
 AssemblyOrderSemantics.order_step(AssemblyOrderImage.order_code_image(cfg_input_code input))s t) /\
 AssemblyOrderImage.order_code_image(cfg_input_code input)(cfg_input_exit input)=None.
Proof.
 intros[statements[Hd[Hnd[Hl He]]]]. exists statements;split;[exact Hd|];split.
 - intros;eapply order_source_layout_step;eauto.
 - rewrite He;eapply order_source_layout_exit;exact Hl.
Qed.
