(* SPDX-License-Identifier: BSD-3-Clause
   Independent typed CFG program/model transport. Program addresses are explicit;
   list order and first-match image semantics are preserved. No certificate can
   choose the independent model or initial region through this interface. *)
From Stdlib Require Import List String Bool ZArith QArith Lia.
From WcetProof Require Import Wire NumericInputWire CollectingCertificateWire CfgCertificateWire
 RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics CfgFiniteCertificate
 CfgInputAdmission LocalMachineProgram.
Import ListNotations.
Local Open Scope Z_scope.
Definition cfg_condition_tokens condition : list Z :=
 [match condition with SignedLT=>0 | SignedLE=>1 | SignedGE=>2 | SignedGT=>3 |
 UnsignedLO=>4 | UnsignedLS=>5 | UnsignedHS=>6 | UnsignedHI=>7 | Always=>8 end].
Definition cfg_read_condition : parser order_condition :=
 letp tag:=read_z in fun rest=>match tag with
 | 0=>Some(SignedLT,rest) | 1=>Some(SignedLE,rest) | 2=>Some(SignedGE,rest)
 | 3=>Some(SignedGT,rest) | 4=>Some(UnsignedLO,rest) | 5=>Some(UnsignedLS,rest)
 | 6=>Some(UnsignedHS,rest) | 7=>Some(UnsignedHI,rest) | 8=>Some(Always,rest) | _=>None end.
Definition cfg_instruction_tokens instruction := match instruction with
 | OrderBase (LoopAdd rd rn k)=>[0;numeric_register_token rd;numeric_register_token rn;k]
 | OrderBase (LoopSub rd rn k)=>[1;numeric_register_token rd;numeric_register_token rn;k]
 | OrderBase (LoopCompareZero rn)=>[2;numeric_register_token rn]
 | OrderBase (LoopBranchNE target)=>[3;target]
 | OrderBase (LoopCompareImmediate rn k)=>[4;numeric_register_token rn;k]
 | OrderBase (LoopBranchEQ target)=>[5;target]
 | OrderBranch condition target=>[6]++cfg_condition_tokens condition++[target] end.
Definition cfg_read_instruction : parser order_instruction :=
 letp tag:=read_z in
 match tag with
 | 0=>letp rd:=numeric_read_register in letp rn:=numeric_read_register in letp k:=read_z in preturn(OrderBase(LoopAdd rd rn k))
 | 1=>letp rd:=numeric_read_register in letp rn:=numeric_read_register in letp k:=read_z in preturn(OrderBase(LoopSub rd rn k))
 | 2=>letp rn:=numeric_read_register in preturn(OrderBase(LoopCompareZero rn))
 | 3=>letp target:=read_z in preturn(OrderBase(LoopBranchNE target))
 | 4=>letp rn:=numeric_read_register in letp k:=read_z in preturn(OrderBase(LoopCompareImmediate rn k))
 | 5=>letp target:=read_z in preturn(OrderBase(LoopBranchEQ target))
 | 6=>letp condition:=cfg_read_condition in letp target:=read_z in preturn(OrderBranch condition target)
 | _=>fun _=>None end.
Definition cfg_decode_instruction tokens := match tokens with
 | []=>NumericInputInvalid
 | tag::_=>if existsb (Z.eqb tag) [0;1;2;3;4;5;6] then
 match cfg_read_instruction tokens with Some(ins,[])=>NumericInputDecoded ins | _=>NumericInputInvalid end
 else NumericInputUnsupported end.
Definition cfg_read_code_frame : parser (Z*list Z) :=
 letp address:=read_z in letp tokens:=collecting_read_list read_z in preturn(address,tokens).
Record cfg_raw_program := CfgRawProgram { cfg_raw_exit:Z; cfg_raw_frames:list(Z*list Z) }.
Definition cfg_read_program : parser cfg_raw_program :=
 letp exit:=read_z in letp code:=collecting_read_list cfg_read_code_frame in preturn(CfgRawProgram exit code).
Definition cfg_read_model : parser (local_machine_parameters*cfg_finite_value) :=
 letp capacity:=read_nat in letp delay:=read_q in letp region:=cfg_read_value in
 preturn(LocalMachineParameters capacity delay,region).
Definition cfg_decode_program := numeric_decode_document 57435060 cfg_read_program.
Definition cfg_decode_model := numeric_decode_document 57435061 cfg_read_model.
Fixpoint cfg_decode_code frames : numeric_input_result (list(Z*order_instruction)) :=
 match frames with []=>NumericInputDecoded [] | (address,tokens)::rest=>
 match cfg_decode_instruction tokens,cfg_decode_code rest with
 | NumericInputDecoded ins,NumericInputDecoded code=>NumericInputDecoded ((address,ins)::code)
 | NumericInputInvalid,_ | _,NumericInputInvalid=>NumericInputInvalid
 | _,_=>NumericInputUnsupported end end.
Definition cfg_admit_input program model :=
 if local_machine_parameters_admitted (fst model) && cfg_finite_value_admitted (snd model) then
 match cfg_decode_code (cfg_raw_frames program) with
 | NumericInputDecoded code=>if cfg_code_supported code then
 NumericInputDecoded (CfgFiniteInput code (fst model) (cfg_raw_exit program) (snd model))
 else NumericInputUnsupported
 | NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end
 else NumericInputInvalid.
Definition cfg_decode_inputs program_bytes model_bytes :=
 match cfg_decode_program program_bytes,cfg_decode_model model_bytes with
 | NumericInputDecoded program,NumericInputDecoded model=>cfg_admit_input program model
 | NumericInputInvalid,_ | _,NumericInputInvalid=>NumericInputInvalid
 | _,_=>NumericInputUnsupported end.
Definition cfg_code_frame_tokens frame := [fst frame]++collecting_list_tokens collecting_z_tokens (snd frame).
Definition cfg_program_tokens exit code := [57435060;1;exit]++
 collecting_list_tokens cfg_code_frame_tokens (map (fun item=>(fst item,cfg_instruction_tokens (snd item))) code).
Definition cfg_model_tokens parameters region := [57435061;1;Z.of_nat(local_machine_capacity parameters)]++
 collecting_q_tokens (local_machine_delay parameters)++cfg_value_tokens region.
Lemma cfg_condition_literal condition rest : cfg_read_condition (cfg_condition_tokens condition++rest)=Some(condition,rest).
Proof. destruct condition; reflexivity. Qed.
Lemma cfg_instruction_literal instruction rest : cfg_read_instruction (cfg_instruction_tokens instruction++rest)=Some(instruction,rest).
Proof.
 destruct instruction as [base|condition target]; [destruct base|];
 cbn [cfg_read_instruction cfg_instruction_tokens app pbind read_z];
 repeat rewrite <-app_assoc;
 repeat (progress (unfold pbind at 1; rewrite ?numeric_register_parse_literal,?cfg_condition_literal; cbn [preturn read_z])); reflexivity.
Qed.
Theorem cfg_instruction_roundtrip instruction : cfg_decode_instruction (cfg_instruction_tokens instruction)=NumericInputDecoded instruction.
Proof.
 pose proof (cfg_instruction_literal instruction []) as H; rewrite app_nil_r in H.
 assert (Hknown:exists tag rest,cfg_instruction_tokens instruction=tag::rest /\ existsb (Z.eqb tag) [0;1;2;3;4;5;6]=true).
 { destruct instruction as [base|condition target]; [destruct base|]; eexists; eexists; split; reflexivity. }
 destruct Hknown as [tag [rest [Ht Hk]]].
 unfold cfg_decode_instruction; rewrite Ht,Hk,<-Ht,H; reflexivity.
Qed.
Theorem cfg_code_roundtrip code :
 cfg_decode_code (map (fun item=>(fst item,cfg_instruction_tokens (snd item))) code)=NumericInputDecoded code.
Proof.
 induction code as [|[address ins] rest IH]; [reflexivity|].
 cbn [map fst snd cfg_decode_code]. rewrite cfg_instruction_roundtrip,IH; reflexivity.
Qed.
Lemma cfg_code_frame_literal frame rest :
 cfg_read_code_frame (cfg_code_frame_tokens frame++rest)=Some(frame,rest).
Proof.
 destruct frame as [address tokens]. unfold cfg_read_code_frame,cfg_code_frame_tokens; cbn [fst snd app].
 unfold pbind at 1; cbn [read_z]; unfold pbind at 1.
 rewrite collecting_read_z_list_literal; reflexivity.
Qed.
Lemma cfg_code_frame_list_literal frames rest :
 collecting_read_list cfg_read_code_frame (collecting_list_tokens cfg_code_frame_tokens frames++rest)=Some(frames,rest).
Proof. apply collecting_read_list_literal; [apply cfg_code_frame_literal|intro; unfold cfg_code_frame_tokens; simpl; lia]. Qed.
Theorem cfg_program_parse_literal exit code rest :
 cfg_read_program (([exit]++collecting_list_tokens cfg_code_frame_tokens
 (map (fun item=>(fst item,cfg_instruction_tokens (snd item))) code))++rest)=
 Some(CfgRawProgram exit (map (fun item=>(fst item,cfg_instruction_tokens (snd item))) code),rest).
Proof.
 unfold cfg_read_program; cbn [app pbind read_z]. unfold pbind at 1; rewrite cfg_code_frame_list_literal; reflexivity.
Qed.
Theorem cfg_model_parse_literal parameters region rest :
 cfg_read_model (([Z.of_nat(local_machine_capacity parameters)]++
 collecting_q_tokens (local_machine_delay parameters)++cfg_value_tokens region)++rest)=Some((parameters,region),rest).
Proof.
 destruct parameters as [capacity delay]. unfold cfg_read_model; cbn [local_machine_capacity local_machine_delay app].
 unfold pbind at 1; rewrite collecting_read_nat_cons_literal.
 unfold pbind at 1; rewrite <-app_assoc,collecting_read_q_literal.
 unfold pbind at 1; rewrite cfg_value_literal; reflexivity.
Qed.
Theorem cfg_admit_input_roundtrip input :
 local_machine_parameters_admitted (cfg_input_parameters input)=true ->
 cfg_finite_value_admitted (cfg_input_region input)=true -> cfg_code_supported (cfg_input_code input)=true ->
 cfg_admit_input (CfgRawProgram (cfg_input_exit input)
 (map (fun item=>(fst item,cfg_instruction_tokens (snd item))) (cfg_input_code input)))
 (cfg_input_parameters input,cfg_input_region input)=NumericInputDecoded input.
Proof.
 destruct input as [code parameters exit region]; cbn [cfg_input_code cfg_input_parameters cfg_input_exit cfg_input_region].
 intros Hp Hr Hc. unfold cfg_admit_input; cbn [fst snd cfg_raw_frames cfg_raw_exit].
 rewrite Hp,Hr,cfg_code_roundtrip,Hc; reflexivity.
Qed.
Theorem cfg_decoded_inputs_origin program_bytes model_bytes input :
 cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
 exists program model, cfg_decode_program program_bytes=NumericInputDecoded program /\
 cfg_decode_model model_bytes=NumericInputDecoded model /\ cfg_admit_input program model=NumericInputDecoded input.
Proof.
 unfold cfg_decode_inputs.
 destruct (cfg_decode_program program_bytes) as [program| |] eqn:Hp;
 destruct (cfg_decode_model model_bytes) as [model| |] eqn:Hm; try discriminate.
 intro H; exists program,model; auto.
Qed.
Definition cfg_check_input_bytes program_bytes model_bytes certificate_bytes : option Q :=
 match cfg_decode_inputs program_bytes model_bytes with
 | NumericInputDecoded input=>cfg_check_certificate_bytes input certificate_bytes
 | _=>None end.
Theorem cfg_input_bytes_refines program_bytes model_bytes certificate_bytes bound :
 cfg_check_input_bytes program_bytes model_bytes certificate_bytes=Some bound ->
 exists input,cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input /\
 cfg_check_certificate_bytes input certificate_bytes=Some bound.
Proof.
 unfold cfg_check_input_bytes. destruct (cfg_decode_inputs program_bytes model_bytes) as [input| |] eqn:H; try discriminate.
 intro Ha; exists input; auto.
Qed.
Theorem cfg_input_bytes_checked program_bytes model_bytes certificate_bytes input bound :
 cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
 cfg_check_input_bytes program_bytes model_bytes certificate_bytes=Some bound ->
 cfg_check_certificate_bytes input certificate_bytes=Some bound.
Proof. intro H; unfold cfg_check_input_bytes; rewrite H; auto. Qed.
Theorem cfg_program_consumes_all bytes program :
 cfg_decode_program bytes=NumericInputDecoded program ->
 exists body,wire_integers (wire_words bytes [])=Some(57435060::1::body) /\
 cfg_read_program body=Some(program,[]).
Proof. apply numeric_document_consumes_all. Qed.
Theorem cfg_model_consumes_all bytes model :
 cfg_decode_model bytes=NumericInputDecoded model ->
 exists body,wire_integers (wire_words bytes [])=Some(57435061::1::body) /\
 cfg_read_model body=Some(model,[]).
Proof. apply numeric_document_consumes_all. Qed.

From WcetProof Require Import MachineInstructions CfgLocalTiming CfgServiceRealization CfgMaximalExecution LocalRoundTiming AssemblyOrderValues AssemblyOrderImage CollectingFinite.
Theorem cfg_input_bytes_maximal_bound input program_bytes model_bytes bytes bound file actualSigned actualUnsigned
 start departure labels events after finish :
 cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
 cfg_check_input_bytes program_bytes model_bytes bytes=Some bound ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned) start)
 departure (local_machine_delay (cfg_input_parameters input)) ->
 cfg_running_trace (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (cfg_finite_initial input file actualSigned actualUnsigned)
 start labels events after finish ->
 cfg_finite_maximal (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) after finish ->
 cfg_finished_at (order_code_image (cfg_input_code input)) (cfg_input_exit input) after /\ (finish-start<=bound)%Q.
Proof.
 intros Hd Ha. pose proof (cfg_input_bytes_checked _ _ _ _ _ Hd Ha) as Hchecked.
 eapply cfg_certificate_bytes_maximal_bound; exact Hchecked.
Qed.
Theorem cfg_input_bytes_no_infinite input program_bytes model_bytes bytes bound file actualSigned actualUnsigned states clocks labels events departure :
 cfg_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
 cfg_check_input_bytes program_bytes model_bytes bytes=Some bound ->
 states 0%nat=cfg_finite_initial input file actualSigned actualUnsigned ->
 machine_registers_gamma (collecting_finite_registers_meaning (cfg_value_registers (cfg_input_region input))) file ->
 order_flag_gamma (cfg_value_signed (cfg_input_region input)) actualSigned ->
 order_flag_gamma (cfg_value_unsigned (cfg_input_region input)) actualUnsigned ->
 local_pending_service (cfg_emitted_pending (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states 0%nat) (clocks 0%nat))
 departure (local_machine_delay (cfg_input_parameters input)) ->
 ~(forall n,cfg_running_update (order_code_image (cfg_input_code input)) (cfg_finite_model input)
 (local_machine_delay (cfg_input_parameters input)) (states n) (clocks n) (labels n) (events n) (states (S n)) (clocks (S n))).
Proof.
 intros Hd Ha. pose proof (cfg_input_bytes_checked _ _ _ _ _ Hd Ha) as Hchecked.
 eapply cfg_certificate_bytes_no_infinite; exact Hchecked.
Qed.
