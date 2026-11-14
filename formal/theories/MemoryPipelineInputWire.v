(* SPDX-License-Identifier: BSD-3-Clause
   Independent memory program/model transport. The certificate is a third file. *)
From Stdlib Require Import List String Bool ZArith QArith.
From WcetProof Require Import Wire NumericInputWire CollectingCertificateWire CfgCertificateWire CfgInputWire
 RegisterIdentity AssemblyWordMemory AssemblyMemoryCFG LocalMachineProgram MemoryPipelineInput
 MemoryPipelineFinite MemoryPipelineCertificateWire.
Import ListNotations.
Local Open Scope Z_scope.
Definition memory_instruction_tokens instruction := match instruction with
 | MemoryCfgOrder ins=>[0]++cfg_instruction_tokens ins
 | MemoryCfgAccess ins=>
 [match word_memory_effect_of ins with WordLoad _=>1 | WordStore _=>2 end;
 numeric_register_token (word_memory_base ins);word_memory_offset ins;
 numeric_register_token (match word_memory_effect_of ins with WordLoad r|WordStore r=>r end)] end.
Definition memory_read_instruction : parser memory_cfg_instruction :=
 letp tag:=read_z in match tag with
 |0=>letp ins:=cfg_read_instruction in preturn(MemoryCfgOrder ins)
 |1=>letp base:=numeric_read_register in letp offset:=read_z in letp rd:=numeric_read_register in
 preturn(MemoryCfgAccess(WordMemoryInstruction base offset (WordLoad rd)))
 |2=>letp base:=numeric_read_register in letp offset:=read_z in letp rs:=numeric_read_register in
 preturn(MemoryCfgAccess(WordMemoryInstruction base offset (WordStore rs)))
 |_=>fun _=>None end.
Definition memory_decode_instruction tokens := match tokens with
 |[]=>NumericInputInvalid
 |tag::_=>if existsb (Z.eqb tag) [0;1;2] then
 match memory_read_instruction tokens with Some(ins,[])=>NumericInputDecoded ins|_=>NumericInputInvalid end
 else NumericInputUnsupported end.
Fixpoint memory_decode_code frames : numeric_input_result (list(Z*memory_cfg_instruction)) :=
 match frames with []=>NumericInputDecoded [] | (address,tokens)::rest=>
 match memory_decode_instruction tokens,memory_decode_code rest with
 |NumericInputDecoded ins,NumericInputDecoded code=>NumericInputDecoded((address,ins)::code)
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end end.
Definition memory_read_model : parser (local_machine_parameters*memory_finite_value*nat) :=
 letp capacity:=read_nat in letp delay:=read_q in letp region:=memory_read_value in letp budget:=read_nat in
 preturn(LocalMachineParameters capacity delay,region,budget).
Definition memory_decode_program := numeric_decode_document 57435070 cfg_read_program.
Definition memory_decode_model := numeric_decode_document 57435071 memory_read_model.
Definition memory_admit_input program model :=
 let '(parameters,region,budget):=model in
 if local_machine_parameters_admitted parameters && memory_finite_value_admitted region then
 match memory_decode_code (cfg_raw_frames program) with
 |NumericInputDecoded code=>if memory_code_supported code then
 NumericInputDecoded(MemoryFiniteInput code parameters (cfg_raw_exit program) region budget) else NumericInputUnsupported
 |NumericInputInvalid=>NumericInputInvalid |NumericInputUnsupported=>NumericInputUnsupported end
 else NumericInputInvalid.
Definition memory_decode_inputs programBytes modelBytes :=
 match memory_decode_program programBytes,memory_decode_model modelBytes with
 |NumericInputDecoded program,NumericInputDecoded model=>memory_admit_input program model
 |NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
 |_,_=>NumericInputUnsupported end.
Definition memory_program_tokens exit code := [57435070;1;exit]++
 collecting_list_tokens cfg_code_frame_tokens (map(fun item=>(fst item,memory_instruction_tokens(snd item)))code).
Definition memory_model_tokens parameters region budget := [57435071;1;Z.of_nat(local_machine_capacity parameters)]++
 collecting_q_tokens(local_machine_delay parameters)++memory_value_tokens region++collecting_nat_tokens budget.
Lemma memory_instruction_literal instruction rest :
 memory_read_instruction(memory_instruction_tokens instruction++rest)=Some(instruction,rest).
Proof.
 destruct instruction as [ordinary|[base offset effect]].
 - change ((letp ins:=cfg_read_instruction in preturn(MemoryCfgOrder ins)) (cfg_instruction_tokens ordinary++rest)=Some(MemoryCfgOrder ordinary,rest)).
   unfold pbind; rewrite cfg_instruction_literal; reflexivity.
 - destruct effect; unfold memory_read_instruction,memory_instruction_tokens;
   cbn [word_memory_effect_of word_memory_base word_memory_offset app pbind read_z];
   repeat (progress (unfold pbind at 1; rewrite ?numeric_register_parse_literal; cbn [preturn read_z])); reflexivity.
Qed.
Theorem memory_instruction_roundtrip instruction :
 memory_decode_instruction(memory_instruction_tokens instruction)=NumericInputDecoded instruction.
Proof.
 pose proof(memory_instruction_literal instruction []) as H; rewrite app_nil_r in H.
 assert(Hknown:exists tag rest,memory_instruction_tokens instruction=tag::rest /\ existsb(Z.eqb tag)[0;1;2]=true).
 { destruct instruction as [ordinary|[base offset effect]]; [|destruct effect]; eexists; eexists; split; reflexivity. }
 destruct Hknown as [tag [rest [Ht Hk]]]. unfold memory_decode_instruction; rewrite Ht,Hk,<-Ht,H; reflexivity.
Qed.
Theorem memory_code_roundtrip code :
 memory_decode_code(map(fun item=>(fst item,memory_instruction_tokens(snd item)))code)=NumericInputDecoded code.
Proof. induction code as [|[address ins] rest IH]; [reflexivity|]. cbn [map fst snd memory_decode_code]; rewrite memory_instruction_roundtrip,IH; reflexivity. Qed.
Theorem memory_program_consumes_all bytes program :
 memory_decode_program bytes=NumericInputDecoded program ->
 exists body,wire_integers(wire_words bytes [])=Some(57435070::1::body) /\ cfg_read_program body=Some(program,[]).
Proof. apply numeric_document_consumes_all. Qed.
Theorem memory_model_consumes_all bytes model :
 memory_decode_model bytes=NumericInputDecoded model ->
 exists body,wire_integers(wire_words bytes [])=Some(57435071::1::body) /\ memory_read_model body=Some(model,[]).
Proof. apply numeric_document_consumes_all. Qed.
Definition memory_check_input_bytes programBytes modelBytes certificateBytes : option Q :=
 match memory_decode_inputs programBytes modelBytes with
 |NumericInputDecoded input=>memory_check_certificate_bytes input certificateBytes | _=>None end.
Theorem memory_input_bytes_refines programBytes modelBytes certificateBytes bound :
 memory_check_input_bytes programBytes modelBytes certificateBytes=Some bound ->
 exists input certificate,memory_decode_inputs programBytes modelBytes=NumericInputDecoded input /\
 memory_decode_certificate certificateBytes=NumericInputDecoded certificate /\ memory_check_finite input certificate=Some bound.
Proof.
 unfold memory_check_input_bytes; destruct(memory_decode_inputs programBytes modelBytes) as [input| |] eqn:Hi; try discriminate.
 intro H; destruct(memory_certificate_bytes_refines _ _ _ H) as [certificate [Hc Hcheck]]. exists input,certificate; auto.
Qed.

From WcetProof Require Import MachineInstructions CollectingFinite AssemblyOrderValues CfgFiniteCertificate WordMemoryFinite
 MemoryPipelineTiming MemoryPipelineService MemoryPipelineMaximal LocalRoundTiming.
Theorem memory_input_bytes_maximal_bound input programBytes modelBytes certificateBytes bound file actualSigned actualUnsigned memory
 start departure labels events after finish :
 memory_decode_inputs programBytes modelBytes=NumericInputDecoded input ->
 memory_check_input_bytes programBytes modelBytes certificateBytes=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (fst (memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed (fst (memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (fst (memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd (memory_input_region input)) memory ->
 local_pending_service (memory_emitted_pending (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (memory_finite_initial input file actualSigned actualUnsigned memory) start)
 departure (local_machine_delay (memory_input_parameters input)) ->
 memory_running_trace (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (memory_finite_initial input file actualSigned actualUnsigned memory)
 start labels events after finish ->
 memory_finite_maximal (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) after finish ->
 memory_finished_at (memory_finite_program input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Hinput Hcheck Hr Hs Hu Hm Hservice Htrace Hmaximal.
 destruct(memory_input_bytes_refines _ _ _ _ Hcheck) as [decoded [certificate [Hi [_ Haccepted]]]].
 rewrite Hinput in Hi; inversion Hi; subst decoded.
 eapply memory_finite_maximal_bound; eassumption.
Qed.
Theorem memory_input_bytes_no_infinite input programBytes modelBytes certificateBytes bound file actualSigned actualUnsigned memory states clocks labels events :
 memory_decode_inputs programBytes modelBytes=NumericInputDecoded input ->
 memory_check_input_bytes programBytes modelBytes certificateBytes=Some bound ->
 states 0%nat=memory_finite_initial input file actualSigned actualUnsigned memory ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (fst (memory_input_region input)))) file ->
 order_flag_gamma (cfg_value_signed (fst (memory_input_region input))) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (fst (memory_input_region input))) actualUnsigned ->
 finite_memory_gamma (snd (memory_input_region input)) memory ->
 ~(forall n,memory_running_update (memory_finite_program input) (memory_finite_model input)
 (local_machine_delay (memory_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hinput Hcheck Hstart Hr Hs Hu Hm Hrun.
 destruct(memory_input_bytes_refines _ _ _ _ Hcheck) as [decoded [certificate [Hi [_ Haccepted]]]].
 rewrite Hinput in Hi; inversion Hi; subst decoded.
 eapply memory_finite_no_infinite; eassumption.
Qed.
