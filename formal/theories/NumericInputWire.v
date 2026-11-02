(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Independent typed numeric program/model inputs, not assembly or certificate
   evidence. Integer tokenization and exact rational parsing reuse Wire.
   A successful result admits only the existing ordinary numeric profile.
   It is neither a certificate check nor an Accepted WCET result.
   Program layout, exact model parameters and representation errors are Invalid;
   well-formed unsupported versions/opcodes/profile operations are Unsupported.
   Unknown instruction frames do not suppress malformed known frames elsewhere.
   Resource limits are not implemented by this transport. Wire.read_size scans
   the remaining token list at each frame, so no linear decoder cost is claimed:
   it belongs to the separately stated decode term. The extracted capacity and
   semantic integers retain arbitrary precision; no machine-int truncation. *)
From Stdlib Require Import List String Ascii Bool Arith ZArith QArith Lia.
From WcetProof Require Import Wire RegisterIdentity WordShifts MachineInstructions
  MachineRetirement MachineRoundCore MachineProgram.
Import ListNotations.
Local Open Scope Z_scope.

Inductive numeric_input_result (A : Type) :=
| NumericInputDecoded (value : A)
| NumericInputInvalid
| NumericInputUnsupported.
Arguments NumericInputDecoded {A}.
Arguments NumericInputInvalid {A}.
Arguments NumericInputUnsupported {A}.

Definition numeric_register_table :=
  [R0;R1;R2;R3;R4;R5;R6;R7;R8;R9;R10;R11;R12;R13;R14;R15;CPSR;FP;IP;SP;LR;PC;SL].
Definition numeric_read_register : parser register_name :=
  letp tag := read_z in fun rest =>
    match find (fun name=>Z.eqb tag (Z.of_nat(register_tag name))) numeric_register_table with
    | Some name=>Some(name,rest) | None=>None end.
Definition numeric_read_binary : parser machine_binary :=
  letp tag := read_z in fun rest => match tag with
  | 0=>Some(MachineAdd,rest) | 1=>Some(MachineSub,rest) | 2=>Some(MachineRsb,rest)
  | 3=>Some(MachineMul,rest) | 4=>Some(MachineAnd,rest) | 5=>Some(MachineOr,rest)
  | 6=>Some(MachineXor,rest) | 7=>Some(MachineBic,rest) | _=>None end.
Definition numeric_read_shift : parser shift_operation :=
  letp tag := read_z in fun rest => match tag with
  | 0=>Some(ShiftLSL,rest) | 1=>Some(ShiftLSR,rest) | 2=>Some(ShiftASR,rest) | _=>None end.
Definition numeric_read_operand : parser machine_word_operand :=
  letp tag := read_z in
  if Z.eqb tag 0 then letp name := numeric_read_register in preturn(MachineRegister name)
  else if Z.eqb tag 1 then letp value := read_z in preturn(MachineConstant value)
  else fun _=>None.
Definition numeric_read_instruction : parser machine_numeric_instruction :=
  letp tag := read_z in
  if Z.eqb tag 0 then
    letp operation := numeric_read_binary in letp destination := numeric_read_register in
    letp lhs := numeric_read_register in letp rhs := numeric_read_operand in
    preturn(MachineBinary operation destination lhs rhs)
  else if Z.eqb tag 1 then
    letp destination := numeric_read_register in letp source := numeric_read_operand in
    preturn(MachineMove destination source)
  else if Z.eqb tag 2 then
    letp destination := numeric_read_register in letp source := numeric_read_operand in
    preturn(MachineComplement destination source)
  else if Z.eqb tag 3 then
    letp operation := numeric_read_shift in letp destination := numeric_read_register in
    letp source := numeric_read_register in letp amount := read_z in
    preturn(MachineImmediateShift operation destination source amount)
  else if Z.eqb tag 4 then
    letp operation := numeric_read_shift in letp destination := numeric_read_register in
    letp source := numeric_read_register in letp amount := numeric_read_register in
    preturn(MachineRegisterShift operation destination source amount)
  else if Z.eqb tag 5 then
    letp low := numeric_read_register in letp high := numeric_read_register in
    letp lhs := numeric_read_register in letp rhs := numeric_read_register in
    preturn(MachineMultiplyLong low high lhs rhs)
  else fun _=>None.
Definition numeric_decode_instruction input := match input with
| []=>NumericInputInvalid
| tag::_=>if existsb(Z.eqb tag)[0;1;2;3;4;5] then
    match numeric_read_instruction input with
    | Some(instruction,[])=>NumericInputDecoded instruction | _=>NumericInputInvalid end
  else NumericInputUnsupported end.

Definition numeric_register_token name := Z.of_nat(register_tag name).
Definition numeric_binary_token operation := match operation with
| MachineAdd=>0 | MachineSub=>1 | MachineRsb=>2 | MachineMul=>3
| MachineAnd=>4 | MachineOr=>5 | MachineXor=>6 | MachineBic=>7 end.
Definition numeric_shift_token operation := match operation with ShiftLSL=>0 | ShiftLSR=>1 | ShiftASR=>2 end.
Definition numeric_operand_tokens operand := match operand with
| MachineRegister name=>[0;numeric_register_token name] | MachineConstant value=>[1;value] end.
Definition numeric_instruction_tokens instruction := match instruction with
| MachineBinary operation destination lhs rhs=>
    [0;numeric_binary_token operation;numeric_register_token destination;numeric_register_token lhs]++numeric_operand_tokens rhs
| MachineMove destination source=>[1;numeric_register_token destination]++numeric_operand_tokens source
| MachineComplement destination source=>[2;numeric_register_token destination]++numeric_operand_tokens source
| MachineImmediateShift operation destination source amount=>
    [3;numeric_shift_token operation;numeric_register_token destination;numeric_register_token source;amount]
| MachineRegisterShift operation destination source amount=>
    [4;numeric_shift_token operation;numeric_register_token destination;numeric_register_token source;numeric_register_token amount]
| MachineMultiplyLong low high lhs rhs=>
    [5;numeric_register_token low;numeric_register_token high;numeric_register_token lhs;numeric_register_token rhs] end.

Lemma numeric_register_parse_literal name rest :
  numeric_read_register(numeric_register_token name::rest)=Some(name,rest).
Proof. destruct name; reflexivity. Qed.
Lemma numeric_binary_parse_literal operation rest :
  numeric_read_binary(numeric_binary_token operation::rest)=Some(operation,rest).
Proof. destruct operation; reflexivity. Qed.
Lemma numeric_shift_parse_literal operation rest :
  numeric_read_shift(numeric_shift_token operation::rest)=Some(operation,rest).
Proof. destruct operation; reflexivity. Qed.
Lemma numeric_operand_parse_literal operand rest :
  numeric_read_operand(numeric_operand_tokens operand++rest)=Some(operand,rest).
Proof.
  destruct operand; [|reflexivity].
  change (match numeric_read_register(numeric_register_token name::rest) with
    | Some(r,tail)=>Some(MachineRegister r,tail) | None=>None end=Some(MachineRegister name,rest)).
  rewrite numeric_register_parse_literal; reflexivity.
Qed.
Lemma numeric_instruction_parse_literal instruction rest :
  numeric_read_instruction(numeric_instruction_tokens instruction++rest)=Some(instruction,rest).
Proof.
  destruct instruction; cbn [numeric_instruction_tokens app numeric_read_instruction read_z pbind Z.eqb Pos.eqb];
    repeat (unfold pbind at 1; rewrite ?numeric_binary_parse_literal,?numeric_shift_parse_literal,
      ?numeric_register_parse_literal,?numeric_operand_parse_literal; cbn [preturn]); reflexivity.
Qed.
Lemma numeric_instruction_opcode_known instruction :
  exists tag rest, numeric_instruction_tokens instruction=tag::rest /\
    existsb(Z.eqb tag)[0;1;2;3;4;5]=true.
Proof. destruct instruction; eexists;eexists;split;reflexivity. Qed.
Theorem numeric_instruction_roundtrip instruction :
  numeric_decode_instruction(numeric_instruction_tokens instruction)=NumericInputDecoded instruction.
Proof.
  pose proof(numeric_instruction_parse_literal instruction [])as Hparse.
  rewrite app_nil_r in Hparse.
  destruct(numeric_instruction_opcode_known instruction)as[tag[rest[Htokens Hknown]]].
  unfold numeric_decode_instruction;rewrite Htokens,Hknown,<-Htokens,Hparse;reflexivity.
Qed.

Definition numeric_read_frame : parser(list Z) :=
  letp size := read_size in read_many size read_z.
Record numeric_raw_program := NumericRawProgram {
  numeric_raw_entry : Z; numeric_raw_instructions : list(list Z)
}.
Definition numeric_read_program : parser numeric_raw_program :=
  letp entry := read_z in letp count := read_size in
  letp instructions := read_many count numeric_read_frame in
  preturn(NumericRawProgram entry instructions).
Record numeric_raw_model := NumericRawModel {
  numeric_raw_capacity : nat;
  numeric_raw_theta : Q; numeric_raw_rho : Q; numeric_raw_request_size : Q;
  numeric_raw_registers : list Z
}.
Definition numeric_read_model : parser numeric_raw_model :=
  letp capacity := read_nat in letp theta := read_q in letp rho := read_q in
  letp size := read_q in letp registers := read_many 16 read_z in
  preturn(NumericRawModel capacity theta rho size registers).
Definition numeric_decode_document {A} magic (read_body:parser A) input : numeric_input_result A :=
  match wire_integers(wire_words input []) with
  | Some(actual::version::body)=>if Z.eqb actual magic then
      if Z.eqb version 1 then match read_body body with
      | Some(value,[])=>NumericInputDecoded value | _=>NumericInputInvalid end
      else NumericInputUnsupported
    else NumericInputInvalid
  | _=>NumericInputInvalid end.
Definition numeric_decode_program := numeric_decode_document 57435050 numeric_read_program.
Definition numeric_decode_model := numeric_decode_document 57435051 numeric_read_model.

Fixpoint numeric_decode_instructions frames : numeric_input_result(list machine_numeric_instruction) :=
  match frames with
  | []=>NumericInputDecoded []
  | frame::rest=>match numeric_decode_instruction frame,numeric_decode_instructions rest with
    | NumericInputDecoded instruction,NumericInputDecoded instructions=>
        NumericInputDecoded(instruction::instructions)
    | NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
    | _,_=>NumericInputUnsupported end end.

Record numeric_independent_input := NumericIndependentInput {
  numeric_input_program : machine_program;
  numeric_input_parameters : machine_round_model;
  numeric_input_initial_words : list Z
}.
Definition numeric_input_registers input : register_file Z := fun key=>nth key(numeric_input_initial_words input)0.
Definition numeric_parameters_from_raw raw := MachineRoundModel(fun _=>None)
  (numeric_raw_capacity raw)(numeric_raw_theta raw)(numeric_raw_rho raw)(numeric_raw_request_size raw).
Definition numeric_input_from_raw program model instructions :=
  NumericIndependentInput(MachineProgram(numeric_raw_entry program)instructions)
    (numeric_parameters_from_raw model)(numeric_raw_registers model).
Definition numeric_input_representation_valid input :=
  Nat.eqb(List.length(numeric_input_initial_words input))16 &&
  machine_round_model_admitted(machine_program_model(numeric_input_program input)(numeric_input_parameters input)) &&
  machine_round_file_admitted(numeric_input_registers input).
Definition numeric_input_admitted input :=
  numeric_input_representation_valid input && machine_program_admitted(numeric_input_program input).
(* Layout and model representation are independent of instruction support.
   Checking them first preserves Invalid priority even when code is unsupported. *)
Definition numeric_raw_layout_valid program :=
  (0 <=? numeric_raw_entry program) &&
  (numeric_raw_entry program+4*Z.of_nat(List.length(numeric_raw_instructions program)) <=? 4294967291) &&
  Z.eqb(numeric_raw_entry program mod 4)0.
Definition numeric_raw_model_valid model :=
  Nat.eqb(List.length(numeric_raw_registers model))16 &&
  machine_round_model_admitted(numeric_parameters_from_raw model) &&
  machine_round_file_admitted(fun key=>nth key(numeric_raw_registers model)0).
Definition numeric_admit_raw program model :=
  if numeric_raw_layout_valid program && numeric_raw_model_valid model then match numeric_decode_instructions(numeric_raw_instructions program) with
  | NumericInputDecoded instructions=>
      let input:=numeric_input_from_raw program model instructions in
      if numeric_input_representation_valid input then
        if machine_program_admitted(numeric_input_program input)
        then NumericInputDecoded input else NumericInputUnsupported
      else NumericInputInvalid
  | NumericInputInvalid=>NumericInputInvalid | NumericInputUnsupported=>NumericInputUnsupported end
  else NumericInputInvalid.
Definition numeric_decode_inputs program_bytes model_bytes :=
  match numeric_decode_program program_bytes,numeric_decode_model model_bytes with
  | NumericInputDecoded program,NumericInputDecoded model=>numeric_admit_raw program model
  | NumericInputInvalid,_|_,NumericInputInvalid=>NumericInputInvalid
  | _,_=>NumericInputUnsupported end.

Theorem numeric_document_consumes_all {A} magic (read_body:parser A) bytes value :
  numeric_decode_document magic read_body bytes=NumericInputDecoded value ->
  exists body,wire_integers(wire_words bytes [])=Some(magic::1::body) /\ read_body body=Some(value,[]).
Proof.
  unfold numeric_decode_document.
  destruct(wire_integers(wire_words bytes []))as [[|actual[|version body]]|]eqn:Hlex; try discriminate.
  destruct(Z.eqb actual magic)eqn:Hmagic;[|discriminate].
  destruct(Z.eqb version 1)eqn:Hversion;[|discriminate].
  destruct(read_body body)as [[parsed rest]|]eqn:Hbody;[|discriminate].
  destruct rest;[|discriminate]. intros H;inversion H;subst parsed.
  apply Z.eqb_eq in Hmagic,Hversion;subst actual version. exists body;auto.
Qed.

Theorem numeric_admit_raw_preserves_literal_fields program model input :
  numeric_admit_raw program model=NumericInputDecoded input ->
  exists instructions,
    numeric_decode_instructions(numeric_raw_instructions program)=NumericInputDecoded instructions /\
    numeric_input_program input=MachineProgram(numeric_raw_entry program)instructions /\
    numeric_input_parameters input=numeric_parameters_from_raw model /\
    numeric_input_initial_words input=numeric_raw_registers model /\ numeric_input_admitted input=true.
Proof.
  unfold numeric_admit_raw.
  destruct(numeric_raw_layout_valid program && numeric_raw_model_valid model)eqn:Hraw;[|discriminate].
  destruct(numeric_decode_instructions(numeric_raw_instructions program))as[instructions| |]eqn:Hcode;
    try discriminate.
  destruct(numeric_input_representation_valid(numeric_input_from_raw program model instructions))eqn:Hrepresentation;
    [|discriminate].
  destruct(machine_program_admitted(numeric_input_program(numeric_input_from_raw program model instructions)))eqn:Hprogram;
    [|discriminate].
  intros H;inversion H;subst input. exists instructions.
  split;[reflexivity| ]. split;[reflexivity| ]. split;[reflexivity| ]. split;[reflexivity|].
  unfold numeric_input_admitted;rewrite Hrepresentation,Hprogram;reflexivity.
Qed.
Theorem numeric_success_admitted bytes model_bytes input :
  numeric_decode_inputs bytes model_bytes=NumericInputDecoded input ->
  numeric_input_admitted input=true.
Proof.
  unfold numeric_decode_inputs.
  destruct(numeric_decode_program bytes)as[program| |];destruct(numeric_decode_model model_bytes)as[model| |];
    try discriminate. intros H. apply numeric_admit_raw_preserves_literal_fields in H as[instructions[_[_[_[_ Hadmit]]]]];exact Hadmit.
Qed.
Theorem numeric_admission_components input : numeric_input_admitted input=true ->
  List.length(numeric_input_initial_words input)=16%nat /\
  machine_program_admitted(numeric_input_program input)=true /\
  machine_round_model_admitted(machine_program_model(numeric_input_program input)(numeric_input_parameters input))=true /\
  machine_round_file_admitted(numeric_input_registers input)=true.
Proof. unfold numeric_input_admitted,numeric_input_representation_valid;rewrite !andb_true_iff,Nat.eqb_eq;tauto. Qed.

Print Assumptions numeric_instruction_roundtrip.
Print Assumptions numeric_document_consumes_all.
Print Assumptions numeric_success_admitted.

Lemma numeric_register_preserves_literal input name rest :
  numeric_read_register input=Some(name,rest) -> input=numeric_register_token name::rest.
Proof.
  destruct input as[|tag tail];[discriminate|]. unfold numeric_read_register,pbind,read_z.
  destruct(find(fun name=>Z.eqb tag(Z.of_nat(register_tag name)))numeric_register_table)as[found|]eqn:Hfind;
    [|discriminate]. intros H;inversion H;subst found tail.
  apply find_some in Hfind as[Hin Htag]. apply Z.eqb_eq in Htag. unfold numeric_register_token;now rewrite Htag.
Qed.

Lemma numeric_instructions_preserve_frames frames instructions :
  numeric_decode_instructions frames=NumericInputDecoded instructions ->
  Forall2(fun frame instruction=>numeric_decode_instruction frame=NumericInputDecoded instruction)frames instructions.
Proof.
  revert instructions;induction frames as[|frame frames IH];intros instructions;cbn[numeric_decode_instructions].
  - intros H;inversion H;constructor.
  - destruct(numeric_decode_instruction frame)as[instruction| |]eqn:Hhead;
      destruct(numeric_decode_instructions frames)as[tail| |]eqn:Htail;try discriminate.
    intros H;inversion H;subst instructions;constructor;[exact Hhead|]. now apply IH.
Qed.

Theorem numeric_success_independent_literals program_bytes model_bytes input :
  numeric_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
  exists program model instructions program_body model_body,
    wire_integers(wire_words program_bytes [])=Some(57435050::1::program_body) /\
    numeric_read_program program_body=Some(program,[]) /\
    wire_integers(wire_words model_bytes [])=Some(57435051::1::model_body) /\
    numeric_read_model model_body=Some(model,[]) /\
    numeric_input_program input=MachineProgram(numeric_raw_entry program)instructions /\
    Forall2(fun frame instruction=>numeric_decode_instruction frame=NumericInputDecoded instruction)
      (numeric_raw_instructions program)instructions /\
    round_core_model_capacity(numeric_input_parameters input)=numeric_raw_capacity model /\
    round_core_model_theta(numeric_input_parameters input)=numeric_raw_theta model /\
    round_core_model_rho(numeric_input_parameters input)=numeric_raw_rho model /\
    round_core_model_request_size(numeric_input_parameters input)=numeric_raw_request_size model /\
    numeric_input_initial_words input=numeric_raw_registers model /\ numeric_input_admitted input=true.
Proof.
  unfold numeric_decode_inputs.
  destruct(numeric_decode_program program_bytes)as[program| |]eqn:Hprogram;
    destruct(numeric_decode_model model_bytes)as[model| |]eqn:Hmodel;try discriminate.
  intros H.
  destruct(numeric_admit_raw_preserves_literal_fields _ _ _ H)
    as[instructions[Hcode[Hsource[Hparameters[Hregisters Hadmit]]]]].
  destruct(numeric_document_consumes_all _ _ _ _ Hprogram)as[program_body[Hpbytes Hpbody]].
  destruct(numeric_document_consumes_all _ _ _ _ Hmodel)as[model_body[Hmbytes Hmbody]].
  exists program,model,instructions,program_body,model_body.
  repeat split;try assumption.
  - now apply numeric_instructions_preserve_frames.
  - rewrite Hparameters;reflexivity.
  - rewrite Hparameters;reflexivity.
  - rewrite Hparameters;reflexivity.
  - rewrite Hparameters;reflexivity.
Qed.

Theorem numeric_input_image_is_independent_program input :
  round_core_model_image(machine_program_model(numeric_input_program input)(numeric_input_parameters input))=
    machine_program_image(numeric_input_program input).
Proof. reflexivity. Qed.

Print Assumptions numeric_success_independent_literals.

Lemma numeric_binary_preserves_literal input operation rest :
  numeric_read_binary input=Some(operation,rest) -> input=numeric_binary_token operation::rest.
Proof.
  destruct input as[|tag tail];[discriminate|]. unfold numeric_read_binary,pbind,read_z.
  destruct tag as[|tag|tag];cbn;try discriminate;
    repeat match goal with p:positive |- _=>destruct p;cbn;try discriminate end;
    intros H;inversion H;reflexivity.
Qed.
Lemma numeric_shift_preserves_literal input operation rest :
  numeric_read_shift input=Some(operation,rest) -> input=numeric_shift_token operation::rest.
Proof.
  destruct input as[|tag tail];[discriminate|]. unfold numeric_read_shift,pbind,read_z.
  destruct tag as[|tag|tag];cbn;try discriminate;
    repeat match goal with p:positive |- _=>destruct p;cbn;try discriminate end;
    intros H;inversion H;reflexivity.
Qed.
Lemma numeric_operand_preserves_literal input operand rest :
  numeric_read_operand input=Some(operand,rest) -> input=numeric_operand_tokens operand++rest.
Proof.
  destruct input as[|tag tail];[discriminate|].
  cbn[numeric_read_operand pbind read_z].
  destruct(Z.eqb tag 0)eqn:Hreg.
  - unfold pbind. destruct(numeric_read_register tail)as[[name remaining]|]eqn:Hname;cbn[preturn];[|discriminate].
    intros H;inversion H;subst operand remaining.
    apply Z.eqb_eq in Hreg;subst tag.
    apply numeric_register_preserves_literal in Hname;subst tail;reflexivity.
  - destruct(Z.eqb tag 1)eqn:Hconstant;[|discriminate].
    destruct tail as[|value tail];[discriminate|].
    cbn[pbind read_z preturn]. intros H;inversion H;subst operand tail.
    apply Z.eqb_eq in Hconstant;subst tag;reflexivity.
Qed.

Lemma numeric_z_preserves_literal input value rest :
  read_z input=Some(value,rest) -> input=value::rest.
Proof. destruct input;[discriminate|]. cbn[read_z];intros H;inversion H;reflexivity. Qed.

Lemma numeric_instruction_preserves_literal input instruction rest :
  numeric_read_instruction input=Some(instruction,rest) ->
  input=numeric_instruction_tokens instruction++rest.
Proof.
  destruct input as[|tag tail];[discriminate|].
  cbn[numeric_read_instruction pbind read_z].
  repeat match goal with |- context[Z.eqb tag ?number] =>
    let H:=fresh "Htag" in destruct(Z.eqb tag number)eqn:H end;
    try discriminate.
  all: unfold pbind.
  all: repeat match goal with
    | |- context[numeric_read_binary ?tokens]=>
      let H:=fresh "Hbinary" in let x:=fresh "operation" in let xs:=fresh "tail" in
      destruct(numeric_read_binary tokens)as[[x xs]|]eqn:H;try discriminate
    | |- context[numeric_read_shift ?tokens]=>
      let H:=fresh "Hshift" in let x:=fresh "operation" in let xs:=fresh "tail" in
      destruct(numeric_read_shift tokens)as[[x xs]|]eqn:H;try discriminate
    | |- context[numeric_read_register ?tokens]=>
      let H:=fresh "Hregister" in let x:=fresh "name" in let xs:=fresh "tail" in
      destruct(numeric_read_register tokens)as[[x xs]|]eqn:H;try discriminate
    | |- context[numeric_read_operand ?tokens]=>
      let H:=fresh "Hoperand" in let x:=fresh "operand" in let xs:=fresh "tail" in
      destruct(numeric_read_operand tokens)as[[x xs]|]eqn:H;try discriminate
    | |- context[read_z ?tokens]=>
      let H:=fresh "Hvalue" in let x:=fresh "value" in let xs:=fresh "tail" in
      destruct(read_z tokens)as[[x xs]|]eqn:H;try discriminate
    end.
  all: cbn[preturn];intros H;inversion H;subst instruction rest.
  all: repeat match goal with
    | H: numeric_read_binary _=Some(_,_) |- _=>apply numeric_binary_preserves_literal in H
    | H: numeric_read_shift _=Some(_,_) |- _=>apply numeric_shift_preserves_literal in H
    | H: numeric_read_register _=Some(_,_) |- _=>apply numeric_register_preserves_literal in H
    | H: numeric_read_operand _=Some(_,_) |- _=>apply numeric_operand_preserves_literal in H
    | H: read_z _=Some(_,_) |- _=>apply numeric_z_preserves_literal in H
    | H: Z.eqb _ _=true |- _=>apply Z.eqb_eq in H
    end.
  all: subst;cbn[numeric_instruction_tokens app];reflexivity.
Qed.

Theorem numeric_decoded_instruction_exact input instruction :
  numeric_decode_instruction input=NumericInputDecoded instruction ->
  input=numeric_instruction_tokens instruction.
Proof.
  destruct input as[|tag tail];[discriminate|]. unfold numeric_decode_instruction.
  destruct(existsb(Z.eqb tag)[0;1;2;3;4;5]);[|discriminate].
  destruct(numeric_read_instruction(tag::tail))as[[parsed rest]|]eqn:Hparse;[|discriminate].
  destruct rest;[|discriminate]. intros H;inversion H;subst parsed.
  apply numeric_instruction_preserves_literal in Hparse. now rewrite app_nil_r in Hparse.
Qed.

Print Assumptions numeric_decoded_instruction_exact.

Theorem numeric_decoded_instructions_exact frames instructions :
  numeric_decode_instructions frames=NumericInputDecoded instructions ->
  frames=map numeric_instruction_tokens instructions.
Proof.
  intros H;apply numeric_instructions_preserve_frames in H.
  induction H;[reflexivity|]. apply numeric_decoded_instruction_exact in H.
  cbn[map];now rewrite H,IHForall2.
Qed.

Theorem numeric_success_code_literals program_bytes model_bytes input :
  numeric_decode_inputs program_bytes model_bytes=NumericInputDecoded input ->
  exists program body,
    wire_integers(wire_words program_bytes [])=Some(57435050::1::body) /\
    numeric_read_program body=Some(program,[]) /\
    numeric_raw_entry program=machine_program_entry(numeric_input_program input) /\
    numeric_raw_instructions program=
      map numeric_instruction_tokens(machine_program_code(numeric_input_program input)).
Proof.
  unfold numeric_decode_inputs.
  destruct(numeric_decode_program program_bytes)as[program| |]eqn:Hp;
    destruct(numeric_decode_model model_bytes)as[model| |];try discriminate.
  intros H;apply numeric_admit_raw_preserves_literal_fields in H
    as[instructions[Hcode[Hprogram[Hparams[Hregisters Hadmit]]]]].
  destruct(numeric_document_consumes_all _ _ _ _ Hp)as[body[Hbytes Hbody]].
  exists program,body;repeat split;try assumption.
  - rewrite Hprogram;reflexivity.
  - rewrite Hprogram;cbn[machine_program_code]. now apply numeric_decoded_instructions_exact.
Qed.

Print Assumptions numeric_success_code_literals.
