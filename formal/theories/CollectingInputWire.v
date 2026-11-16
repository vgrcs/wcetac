(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Independent typed program and LOCAL model input for the collecting numeric
   profile. Program framing and exact decimal/rational decoding reuse the
   existing verified input boundary. This model has no LR service parameters:
   it declares cache capacity, bounded local delay and sixteen signed intervals.
   Every successful decode consumes both complete streams and preserves their
   literals. Unsupported known instructions do not suppress malformed frames.
   Size/byte budgets belong to the enclosing consumer; read_size rejects lengths
   exceeding the remaining token count. Its scanning cost is part of decode. *)
From Stdlib Require Import List String Bool Arith ZArith QArith Lia.
From WcetProof Require Import Wire NumericInputWire Word32 MachineInstructions
  MachineProgram LocalMachineProgram CollectingFinite.
Import ListNotations.
Local Open Scope Z_scope.

Definition collecting_read_interval : parser signed_interval :=
  letp lower := read_z in letp upper := read_z in
  preturn (SignedInterval lower upper).
Definition collecting_interval_tokens interval :=
  [interval_lower interval; interval_upper interval].

Record collecting_raw_model := CollectingRawModel {
  collecting_raw_profile : Z;
  collecting_raw_capacity : nat;
  collecting_raw_delay : Q;
  collecting_raw_registers : list signed_interval
}.
Definition collecting_read_model : parser collecting_raw_model :=
  letp profile := read_z in letp capacity := read_nat in
  letp delay := read_q in letp registers := read_many 16 collecting_read_interval in
  preturn (CollectingRawModel profile capacity delay registers).
Definition collecting_decode_model :=
  numeric_decode_document 57435052 collecting_read_model.

Record collecting_independent_input := CollectingIndependentInput {
  collecting_input_program : machine_program;
  collecting_input_parameters : local_machine_parameters;
  collecting_input_registers : list signed_interval
}.
Definition collecting_parameters_from_raw raw :=
  LocalMachineParameters (collecting_raw_capacity raw) (collecting_raw_delay raw).
Definition collecting_input_from_raw program model instructions :=
  CollectingIndependentInput (MachineProgram (numeric_raw_entry program) instructions)
    (collecting_parameters_from_raw model) (collecting_raw_registers model).
Definition collecting_raw_model_valid model :=
  local_machine_parameters_admitted (collecting_parameters_from_raw model) &&
  collecting_finite_registers_admitb (collecting_raw_registers model).
Definition collecting_input_admitted input :=
  machine_program_admitted (collecting_input_program input) &&
  local_machine_parameters_admitted (collecting_input_parameters input) &&
  collecting_finite_registers_admitb (collecting_input_registers input).

Definition collecting_admit_raw program model :=
  if numeric_raw_layout_valid program && collecting_raw_model_valid model then
    match numeric_decode_instructions (numeric_raw_instructions program) with
    | NumericInputDecoded instructions =>
        let input := collecting_input_from_raw program model instructions in
        if Z.eqb (collecting_raw_profile model) 1 &&
           machine_program_admitted (collecting_input_program input)
        then NumericInputDecoded input else NumericInputUnsupported
    | NumericInputInvalid => NumericInputInvalid
    | NumericInputUnsupported => NumericInputUnsupported
    end
  else NumericInputInvalid.
Definition collecting_decode_inputs program_bytes model_bytes :=
  match numeric_decode_program program_bytes, collecting_decode_model model_bytes with
  | NumericInputDecoded program, NumericInputDecoded model => collecting_admit_raw program model
  | NumericInputInvalid, _ | _, NumericInputInvalid => NumericInputInvalid
  | _, _ => NumericInputUnsupported
  end.

(* Token serializers are producer conveniences. Acceptance never trusts them. *)
Definition collecting_instruction_frame_tokens instruction :=
  Z.of_nat (List.length (numeric_instruction_tokens instruction)) ::
    numeric_instruction_tokens instruction.
Definition collecting_program_body_tokens program :=
  [machine_program_entry program; Z.of_nat (List.length (machine_program_code program))] ++
  List.concat (map collecting_instruction_frame_tokens (machine_program_code program)).
Definition collecting_program_tokens program := [57435050;1] ++ collecting_program_body_tokens program.
Definition collecting_model_body_tokens parameters registers :=
  [1; Z.of_nat (local_machine_capacity parameters); Qnum (local_machine_delay parameters);
    Zpos (Qden (local_machine_delay parameters))] ++
  List.concat (map collecting_interval_tokens registers).
Definition collecting_model_tokens parameters registers :=
  [57435052;1] ++ collecting_model_body_tokens parameters registers.

Lemma collecting_interval_parse_literal interval rest :
  collecting_read_interval (collecting_interval_tokens interval ++ rest) = Some (interval,rest).
Proof. destruct interval; reflexivity. Qed.
Lemma collecting_interval_preserves_literal input interval rest :
  collecting_read_interval input = Some (interval,rest) ->
  input = collecting_interval_tokens interval ++ rest.
Proof.
  destruct input as [|lower [|upper tail]]; try discriminate.
  cbn [collecting_read_interval read_z pbind preturn].
  intros H; inversion H; reflexivity.
Qed.

Theorem collecting_admit_raw_preserves_literal_fields program model input :
  collecting_admit_raw program model = NumericInputDecoded input ->
  exists instructions,
    numeric_decode_instructions (numeric_raw_instructions program) = NumericInputDecoded instructions /\
    collecting_input_program input = MachineProgram (numeric_raw_entry program) instructions /\
    collecting_input_parameters input = collecting_parameters_from_raw model /\
    collecting_input_registers input = collecting_raw_registers model /\
    collecting_raw_profile model = 1 /\ collecting_input_admitted input = true.
Proof.
  unfold collecting_admit_raw.
  destruct (numeric_raw_layout_valid program && collecting_raw_model_valid model) eqn:Hraw;
    [|discriminate].
  destruct (numeric_decode_instructions (numeric_raw_instructions program)) as [instructions| |] eqn:Hcode;
    try discriminate.
  destruct (Z.eqb (collecting_raw_profile model) 1 &&
    machine_program_admitted (collecting_input_program (collecting_input_from_raw program model instructions))) eqn:Hsupport;
    [|discriminate].
  intros H; inversion H; subst input.
  apply andb_true_iff in Hraw as [_ Hmodel].
  apply andb_true_iff in Hsupport as [Hprofile Hprogram].
  apply Z.eqb_eq in Hprofile.
  unfold collecting_raw_model_valid in Hmodel; apply andb_true_iff in Hmodel as [Hparameters Hregisters].
  exists instructions. repeat split; try reflexivity; try assumption.
  unfold collecting_input_admitted; rewrite Hprogram.
  cbn [collecting_input_from_raw collecting_input_parameters collecting_input_registers].
  now rewrite Hparameters,Hregisters.
Qed.

Theorem collecting_success_admitted program_bytes model_bytes input :
  collecting_decode_inputs program_bytes model_bytes = NumericInputDecoded input ->
  collecting_input_admitted input = true.
Proof.
  unfold collecting_decode_inputs.
  destruct (numeric_decode_program program_bytes) as [program| |];
    destruct (collecting_decode_model model_bytes) as [model| |]; try discriminate.
  intros H; apply collecting_admit_raw_preserves_literal_fields in H
    as [instructions [_ [_ [_ [_ [_ Hadmitted]]]]]]; exact Hadmitted.
Qed.

Theorem collecting_admission_components input : collecting_input_admitted input = true ->
  machine_program_admitted (collecting_input_program input) = true /\
  local_machine_parameters_admitted (collecting_input_parameters input) = true /\
  collecting_finite_registers_admitb (collecting_input_registers input) = true.
Proof. unfold collecting_input_admitted; rewrite !andb_true_iff; tauto. Qed.

Theorem collecting_success_independent_literals program_bytes model_bytes input :
  collecting_decode_inputs program_bytes model_bytes = NumericInputDecoded input ->
  exists program model instructions program_body model_body,
    wire_integers (wire_words program_bytes []) = Some (57435050::1::program_body) /\
    numeric_read_program program_body = Some (program,[]) /\
    wire_integers (wire_words model_bytes []) = Some (57435052::1::model_body) /\
    collecting_read_model model_body = Some (model,[]) /\
    collecting_input_program input = MachineProgram (numeric_raw_entry program) instructions /\
    numeric_raw_instructions program = map numeric_instruction_tokens instructions /\
    collecting_raw_profile model = 1 /\
    local_machine_capacity (collecting_input_parameters input) = collecting_raw_capacity model /\
    local_machine_delay (collecting_input_parameters input) = collecting_raw_delay model /\
    collecting_input_registers input = collecting_raw_registers model /\
    collecting_input_admitted input = true.
Proof.
  unfold collecting_decode_inputs.
  destruct (numeric_decode_program program_bytes) as [program| |] eqn:Hp;
    destruct (collecting_decode_model model_bytes) as [model| |] eqn:Hm; try discriminate.
  intros H; destruct (collecting_admit_raw_preserves_literal_fields _ _ _ H)
    as [instructions [Hcode [Hprogram [Hparameters [Hregisters [Hprofile Hadmitted]]]]]].
  destruct (numeric_document_consumes_all _ _ _ _ Hp) as [program_body [Hpbytes Hpbody]].
  destruct (numeric_document_consumes_all _ _ _ _ Hm) as [model_body [Hmbytes Hmbody]].
  exists program, model, instructions, program_body, model_body.
  repeat split; try assumption.
  - now apply numeric_decoded_instructions_exact.
  - rewrite Hparameters; reflexivity.
  - rewrite Hparameters; reflexivity.
Qed.

Print Assumptions collecting_interval_preserves_literal.
Print Assumptions collecting_success_admitted.
Print Assumptions collecting_success_independent_literals.

Lemma collecting_input_read_nat_literal value rest :
  read_nat (Z.of_nat value :: rest) = Some (value,rest).
Proof.
  unfold read_nat,pbind,read_z.
  assert (Hnonnegative : (0 <=? Z.of_nat value) = true)
    by (apply Z.leb_le; apply Nat2Z.is_nonneg).
  now rewrite Hnonnegative,Nat2Z.id.
Qed.
Lemma collecting_input_read_nat_exact input value rest :
  read_nat input = Some (value,rest) -> input = Z.of_nat value :: rest.
Proof.
  destruct input as [|number tail]; [discriminate|].
  unfold read_nat,pbind,read_z.
  destruct (Z.leb 0 number) eqn:Hnonnegative; [|discriminate].
  intros H; inversion H; subst value tail.
  apply Z.leb_le in Hnonnegative; now rewrite Z2Nat.id.
Qed.
Lemma collecting_input_read_q_literal value rest :
  read_q (Qnum value :: Zpos (Qden value) :: rest) = Some (value,rest).
Proof. destruct value as [numerator denominator]; reflexivity. Qed.
Lemma collecting_input_read_q_exact input value rest :
  read_q input = Some (value,rest) ->
  input = Qnum value :: Zpos (Qden value) :: rest.
Proof.
  destruct input as [|numerator [|denominator tail]]; try discriminate.
  intros H; apply read_q_exact in H as [_ [Hnum [Hden Hrest]]].
  now rewrite Hnum,Hden,Hrest.
Qed.
Lemma collecting_intervals_parse_literal intervals rest :
  read_many (List.length intervals) collecting_read_interval
    (List.concat (map collecting_interval_tokens intervals) ++ rest) = Some (intervals,rest).
Proof.
  induction intervals as [|interval intervals IH]; [reflexivity|].
  cbn [map List.concat List.length read_many].
  rewrite <- app_assoc; unfold pbind at 1.
  rewrite collecting_interval_parse_literal; unfold pbind at 1.
  rewrite IH; reflexivity.
Qed.
Lemma collecting_intervals_preserve_literals count input intervals rest :
  read_many count collecting_read_interval input = Some (intervals,rest) ->
  List.length intervals = count /\
  input = List.concat (map collecting_interval_tokens intervals) ++ rest.
Proof.
  revert input intervals; induction count as [|count IH]; intros input intervals.
  - cbn [read_many preturn]; intros H; inversion H; auto.
  - cbn [read_many]; unfold pbind.
    destruct (collecting_read_interval input) as [[interval tail]|] eqn:Hfirst; [|discriminate].
    destruct (read_many count collecting_read_interval tail) as [[remaining tail']|] eqn:Hremaining;
      [|discriminate].
    cbn [preturn]; intros H; inversion H; subst intervals tail'.
    apply collecting_interval_preserves_literal in Hfirst.
    apply IH in Hremaining as [Hlength Htail].
    split; cbn [List.length map List.concat]; [now rewrite Hlength|].
    rewrite Hfirst,Htail,app_assoc; reflexivity.
Qed.
Theorem collecting_model_body_parse_literal parameters registers rest :
  List.length registers = 16%nat ->
  collecting_read_model (collecting_model_body_tokens parameters registers ++ rest) =
    Some (CollectingRawModel 1 (local_machine_capacity parameters)
      (local_machine_delay parameters) registers,rest).
Proof.
  intros Hlength.
  cbn [collecting_read_model collecting_model_body_tokens app read_z pbind].
  change (pbind read_nat (fun capacity => pbind read_q (fun delay =>
    pbind (read_many 16 collecting_read_interval) (fun intervals =>
      preturn (CollectingRawModel 1 capacity delay intervals))))
    (Z.of_nat (local_machine_capacity parameters) :: Qnum (local_machine_delay parameters) ::
     Zpos (Qden (local_machine_delay parameters)) ::
     List.concat (map collecting_interval_tokens registers) ++ rest) =
       Some (CollectingRawModel 1 (local_machine_capacity parameters)
         (local_machine_delay parameters) registers,rest)).
  unfold pbind at 1; rewrite collecting_input_read_nat_literal.
  unfold pbind at 1; rewrite collecting_input_read_q_literal.
  unfold pbind at 1; rewrite <- Hlength,collecting_intervals_parse_literal; reflexivity.
Qed.
Theorem collecting_model_body_preserves_literals input model rest :
  collecting_read_model input = Some (model,rest) ->
  List.length (collecting_raw_registers model) = 16%nat /\
  input = [collecting_raw_profile model; Z.of_nat (collecting_raw_capacity model);
    Qnum (collecting_raw_delay model); Zpos (Qden (collecting_raw_delay model))] ++
    List.concat (map collecting_interval_tokens (collecting_raw_registers model)) ++ rest.
Proof.
  unfold collecting_read_model,pbind.
  destruct (read_z input) as [[profile input1]|] eqn:Hprofile; [|discriminate].
  destruct (read_nat input1) as [[capacity input2]|] eqn:Hcapacity; [|discriminate].
  destruct (read_q input2) as [[delay input3]|] eqn:Hdelay; [|discriminate].
  destruct (read_many 16 collecting_read_interval input3) as [[registers remaining]|] eqn:Hregisters;
    [|discriminate].
  cbn [preturn]; intros H; inversion H; subst model remaining.
  apply numeric_z_preserves_literal in Hprofile.
  apply collecting_input_read_nat_exact in Hcapacity.
  apply collecting_input_read_q_exact in Hdelay.
  apply collecting_intervals_preserve_literals in Hregisters as [Hlength Htokens].
  split; [exact Hlength|].
  cbn [collecting_raw_profile collecting_raw_capacity collecting_raw_delay collecting_raw_registers app].
  now rewrite Hprofile,Hcapacity,Hdelay,Htokens.
Qed.

Print Assumptions collecting_model_body_parse_literal.
Print Assumptions collecting_model_body_preserves_literals.

Lemma collecting_input_read_size_literal count rest :
  (count <= List.length rest)%nat ->
  read_size (Z.of_nat count :: rest) = Some (count,rest).
Proof.
  intros Hlength; rewrite read_size_reference; unfold pbind,read_z.
  assert (Hzero : (0 <=? Z.of_nat count) = true)
    by (apply Z.leb_le; apply Nat2Z.is_nonneg).
  assert (Hbound : (Z.of_nat count <=? Z.of_nat (List.length rest)) = true)
    by (apply Z.leb_le; lia).
  now rewrite Hzero,Hbound,Nat2Z.id.
Qed.
Lemma collecting_input_read_numbers_literal values rest :
  read_many (List.length values) read_z (values ++ rest) = Some (values,rest).
Proof.
  induction values as [|value values IH]; [reflexivity|].
  change (match read_many (List.length values) read_z (values ++ rest) with
    | Some (parsed,remaining) => Some (value::parsed,remaining)
    | None => None end = Some (value::values,rest)).
  now rewrite IH.
Qed.
Lemma collecting_frame_parse_literal instruction rest :
  numeric_read_frame (collecting_instruction_frame_tokens instruction ++ rest) =
    Some (numeric_instruction_tokens instruction,rest).
Proof.
  unfold numeric_read_frame,collecting_instruction_frame_tokens; cbn [app].
  unfold pbind at 1; rewrite collecting_input_read_size_literal.
  - apply collecting_input_read_numbers_literal.
  - rewrite length_app; lia.
Qed.
Lemma collecting_frames_parse_literal instructions rest :
  read_many (List.length instructions) numeric_read_frame
    (List.concat (map collecting_instruction_frame_tokens instructions) ++ rest) =
      Some (map numeric_instruction_tokens instructions,rest).
Proof.
  induction instructions as [|instruction instructions IH]; [reflexivity|].
  cbn [List.length map List.concat read_many].
  rewrite <- app_assoc; unfold pbind at 1; rewrite collecting_frame_parse_literal.
  unfold pbind at 1; rewrite IH; reflexivity.
Qed.
Lemma collecting_frames_length instructions :
  (List.length instructions <=
    List.length (List.concat (map collecting_instruction_frame_tokens instructions)))%nat.
Proof.
  induction instructions as [|instruction instructions IH]; [cbn;lia|].
  cbn [List.length map List.concat]; rewrite length_app.
  change (S (List.length instructions) <= S (List.length (numeric_instruction_tokens instruction)) +
    List.length (List.concat (map collecting_instruction_frame_tokens instructions)))%nat.
  lia.
Qed.
Theorem collecting_program_body_parse_literal program rest :
  numeric_read_program (collecting_program_body_tokens program ++ rest) =
    Some (NumericRawProgram (machine_program_entry program)
      (map numeric_instruction_tokens (machine_program_code program)),rest).
Proof.
  change (pbind read_size (fun count => pbind (read_many count numeric_read_frame)
    (fun frames => preturn (NumericRawProgram (machine_program_entry program) frames)))
    (Z.of_nat (List.length (machine_program_code program)) ::
     List.concat (map collecting_instruction_frame_tokens (machine_program_code program)) ++ rest) =
     Some (NumericRawProgram (machine_program_entry program)
       (map numeric_instruction_tokens (machine_program_code program)),rest)).
  unfold pbind at 1.
  rewrite collecting_input_read_size_literal.
  - unfold pbind at 1; rewrite collecting_frames_parse_literal; reflexivity.
  - rewrite length_app; pose proof (collecting_frames_length (machine_program_code program)); lia.
Qed.
Theorem collecting_instructions_serialized_decode instructions :
  numeric_decode_instructions (map numeric_instruction_tokens instructions) = NumericInputDecoded instructions.
Proof.
  induction instructions as [|instruction instructions IH]; [reflexivity|].
  cbn [map numeric_decode_instructions]; now rewrite numeric_instruction_roundtrip,IH.
Qed.

Print Assumptions collecting_program_body_parse_literal.
Print Assumptions collecting_instructions_serialized_decode.
