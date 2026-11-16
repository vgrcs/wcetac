(* SPDX-License-Identifier: BSD-3-Clause; independent assembly memory inputs. *)
From Stdlib Require Import List String Bool ZArith Lia.
From WcetProof Require Import AssemblySyntax AssemblyParse AssemblyValueSource
 AssemblySourceMeaning AssemblySourceLayout AssemblySourceCorrespondence
 MemoryAssemblySource NumericInputWire CfgInputWire MemoryPipelineInputWire
 MemoryPipelineFinite MemoryPipelineInput LRInputWire.
Import ListNotations.
Local Open Scope Z_scope.
Definition memory_source_decode_code source :=
 match assembly_parse_source source with
 | NumericInputDecoded statements=>match loop_source_symbols 0 statements with
   | Some labels=>match memory_source_code labels 0 statements with
     |Some code=>NumericInputDecoded code|None=>NumericInputUnsupported end
   | None=>NumericInputInvalid end
 | NumericInputInvalid=>NumericInputInvalid
 | NumericInputUnsupported=>NumericInputUnsupported end.
Definition memory_source_exit (code:list(Z*AssemblyMemoryCFG.memory_cfg_instruction)) := 4*Z.of_nat(List.length code).
Definition memory_source_raw code := CfgRawProgram (memory_source_exit code)
 (map(fun item=>(fst item,memory_instruction_tokens(snd item)))code).
Definition memory_source_decode_inputs source model :=
 match memory_source_decode_code source,memory_decode_model model with
 |NumericInputDecoded code,NumericInputDecoded parameters=>memory_admit_input(memory_source_raw code)parameters
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end.
Definition memory_source_lr_decode_inputs source model :=
 match memory_source_decode_code source,memory_lr_decode_model model with
 |NumericInputDecoded code,NumericInputDecoded parameters=>memory_lr_admit_input(memory_source_raw code)parameters
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end.
Definition memory_source_input_meaning source input := exists statements,
 source_document_meaning source statements /\
 NoDup(map fst(source_labels 0 statements)) /\
 memory_source_layout(source_labels 0 statements)0 statements(memory_input_code input) /\
 memory_input_exit input=source_end 0 statements.
Lemma memory_source_decoded_load source code :
 memory_source_decode_code source=NumericInputDecoded code -> memory_source_load source=Some code.
Proof.
 unfold memory_source_decode_code,memory_source_load.
 destruct(assembly_parse_source source); try discriminate.
 destruct(loop_source_symbols 0 value); try discriminate.
 destruct(memory_source_code l 0 value); try discriminate.
 intro H; inversion H; reflexivity.
Qed.
Lemma memory_source_admit_shape code model input :
 memory_admit_input(memory_source_raw code)model=NumericInputDecoded input ->
 memory_input_code input=code /\ memory_input_exit input=memory_source_exit code.
Proof.
 destruct model as[[parameters region] budget].
 unfold memory_admit_input,memory_source_raw; cbn [cfg_raw_frames cfg_raw_exit].
 rewrite memory_code_roundtrip.
 destruct(LocalMachineProgram.local_machine_parameters_admitted parameters && memory_finite_value_admitted region); try discriminate.
 destruct(MemoryPipelineInput.memory_code_supported code); try discriminate.
 intro H; inversion H; auto.
Qed.
Lemma memory_source_shape_meaning source code input :
 memory_source_decode_code source=NumericInputDecoded code ->
 memory_input_code input=code -> memory_input_exit input=memory_source_exit code ->
 memory_source_input_meaning source input.
Proof.
 intros Hload Hcode Hexit; apply memory_source_decoded_load in Hload.
 destruct(memory_source_load_sound _ _ Hload)as[statements[Hp[Hd[Hnd Hl]]]].
 exists statements; split;[exact Hd|];split;[exact Hnd|];split.
 - now rewrite Hcode.
 - rewrite Hexit; unfold memory_source_exit.
   rewrite(memory_source_layout_end _ _ _ _ Hl); lia.
Qed.
Theorem memory_source_decode_meaning source model input :
 memory_source_decode_inputs source model=NumericInputDecoded input ->
 memory_source_input_meaning source input.
Proof.
 unfold memory_source_decode_inputs.
 destruct(memory_source_decode_code source)as[code| |]eqn:Hcode;
 destruct(memory_decode_model model)as[parameters| |];try discriminate.
 intro H;apply memory_source_admit_shape in H as[Hi He].
 eapply memory_source_shape_meaning;eauto.
Qed.
Theorem memory_source_lr_decode_meaning source model input theta rho :
 memory_source_lr_decode_inputs source model=NumericInputDecoded(input,(theta,rho)) ->
 memory_source_input_meaning source input.
Proof.
 unfold memory_source_lr_decode_inputs.
 destruct(memory_source_decode_code source)as[code| |]eqn:Hcode;
 destruct(memory_lr_decode_model model)as[parameters| |];try discriminate.
 unfold memory_lr_admit_input.
 destruct(CfgLRBound.lr_parameters_validb _ _ _);try discriminate.
 destruct(memory_admit_input _ _)as[decoded| |]eqn:Hi;try discriminate.
 intro H;inversion H;subst.
 apply memory_source_admit_shape in Hi as[Hc He].
 eapply memory_source_shape_meaning;eauto.
Qed.
