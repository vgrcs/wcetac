(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Complete file boundary for the collecting numeric/local-memory profile.
   Independent program/model tokens are compared literally with the evidence
   binding. The kernel derives successors and checks all supplied evidence.
   Resource limits precede parsing and array allocation; they yield Unknown.
   Empty programs have an explicit drained zero-time rule, without an LP edge. *)
From Stdlib Require Import List String Bool Arith ZArith QArith.
From WcetProof Require Import Wire NumericInputWire MachineProgram
  LocalMachineProgram CollectingInvariant CollectingCertificate
  CollectingFiniteCertificate CollectingInputWire CollectingCertificateWire
  CollectingIndexed CollectingEmpty CollectingBudget.
Import ListNotations.
Local Open Scope Q_scope.

Definition collecting_packet_bound program_bytes model_bytes packet :=
  match wire_integers (wire_words program_bytes []),
    wire_integers (wire_words model_bytes []) with
  | Some program_tokens, Some model_tokens =>
      wire_integer_list_equal program_tokens (collecting_packet_program_tokens packet) &&
      wire_integer_list_equal model_tokens (collecting_packet_model_tokens packet)
  | _, _ => false
  end.

Definition collecting_check_input_with_work input certificate :=
  match machine_program_code (collecting_input_program input) with
  | [] => (collecting_check_empty (collecting_input_program input)
      (collecting_input_parameters input) (collecting_input_registers input) certificate,
      collecting_indexed_zero_work)
  | _ => collecting_check_indexed_with_work (collecting_input_program input)
      (collecting_input_parameters input) (collecting_input_registers input) certificate
  end.

Definition collecting_check_bytes_with_work limits program_bytes model_bytes certificate_bytes :=
  if collecting_documents_within limits program_bytes model_bytes certificate_bytes then
    match collecting_decode_inputs program_bytes model_bytes,
      collecting_decode_certificate certificate_bytes with
    | NumericInputDecoded input, NumericInputDecoded packet =>
        if collecting_packet_bound program_bytes model_bytes packet then
          if collecting_work_within limits (collecting_packet_certificate packet) then
            collecting_check_input_with_work input (collecting_packet_certificate packet)
          else (CollectingUnknown,collecting_indexed_zero_work)
        else (CollectingInvalidEvidence,collecting_indexed_zero_work)
    | NumericInputInvalid, _ | _, NumericInputInvalid =>
        (CollectingInvalidEvidence,collecting_indexed_zero_work)
    | _, _ => (CollectingUnknown,collecting_indexed_zero_work)
    end
  else (CollectingUnknown,collecting_indexed_zero_work).

Definition collecting_check_bytes limits program_bytes model_bytes certificate_bytes :=
  fst (collecting_check_bytes_with_work limits program_bytes model_bytes certificate_bytes).

Lemma collecting_packet_bound_exact program_bytes model_bytes packet :
  collecting_packet_bound program_bytes model_bytes packet = true ->
  wire_integers (wire_words program_bytes []) = Some (collecting_packet_program_tokens packet) /\
  wire_integers (wire_words model_bytes []) = Some (collecting_packet_model_tokens packet).
Proof.
  unfold collecting_packet_bound.
  destruct (wire_integers (wire_words program_bytes [])) as [pt|] eqn:Hp;
    destruct (wire_integers (wire_words model_bytes [])) as [mt|] eqn:Hm; try discriminate.
  rewrite andb_true_iff, !wire_integer_list_equal_spec; intros [-> ->]; auto.
Qed.

(* All finite maximal executions finish within the bound; infinite runs are
   excluded and a drained run exists from every admitted initial state. *)
Definition collecting_input_execution_bound input bound : Prop :=
  let program := collecting_input_program input in
  let parameters := collecting_input_parameters input in
  let registers := collecting_input_registers input in
  (forall before labels after, collecting_initial_states program parameters registers before ->
    local_machine_path program parameters before labels after ->
    local_machine_maximal program parameters after ->
    local_machine_terminal program after = true /\ snd after <= bound) /\
  (forall states labels, collecting_initial_states program parameters registers (states 0%nat) ->
    ~ (forall index, local_machine_step program parameters (states index) (labels index) (states (S index)))) /\
  (forall before, collecting_initial_states program parameters registers before ->
    exists labels after, local_machine_path program parameters before labels after /\
      local_machine_terminal program after = true /\ snd after <= bound).

Theorem collecting_check_input_sound input certificate bound :
  fst (collecting_check_input_with_work input certificate) = CollectingAccepted bound ->
  collecting_input_execution_bound input bound.
Proof.
  unfold collecting_check_input_with_work,collecting_input_execution_bound; cbn zeta.
  destruct (machine_program_code (collecting_input_program input)); cbn [fst].
  - apply collecting_empty_accepted_sound.
  - apply collecting_indexed_accepted_sound.
Qed.

Theorem collecting_bytes_accepted_checked limits program_bytes model_bytes certificate_bytes bound :
  collecting_check_bytes limits program_bytes model_bytes certificate_bytes = CollectingAccepted bound ->
  exists input packet,
    collecting_documents_within limits program_bytes model_bytes certificate_bytes = true /\
    collecting_decode_inputs program_bytes model_bytes = NumericInputDecoded input /\
    collecting_decode_certificate certificate_bytes = NumericInputDecoded packet /\
    collecting_packet_bound program_bytes model_bytes packet = true /\
    collecting_work_within limits (collecting_packet_certificate packet) = true /\
    fst (collecting_check_input_with_work input (collecting_packet_certificate packet)) = CollectingAccepted bound.
Proof.
  unfold collecting_check_bytes,collecting_check_bytes_with_work.
  destruct (collecting_documents_within limits program_bytes model_bytes certificate_bytes) eqn:Hd; [|discriminate].
  destruct (collecting_decode_inputs program_bytes model_bytes) as [input| |] eqn:Hi;
    destruct (collecting_decode_certificate certificate_bytes) as [packet| |] eqn:Hc; try discriminate.
  destruct (collecting_packet_bound program_bytes model_bytes packet) eqn:Hb; [|discriminate].
  destruct (collecting_work_within limits (collecting_packet_certificate packet)) eqn:Hw; [|discriminate].
  intro H; exists input,packet; repeat split; assumption.
Qed.

Theorem collecting_bytes_accepted_sound limits program_bytes model_bytes certificate_bytes bound :
  collecting_check_bytes limits program_bytes model_bytes certificate_bytes = CollectingAccepted bound ->
  exists input packet,
    collecting_decode_inputs program_bytes model_bytes = NumericInputDecoded input /\
    collecting_decode_certificate certificate_bytes = NumericInputDecoded packet /\
    wire_integers (wire_words program_bytes []) = Some (collecting_packet_program_tokens packet) /\
    wire_integers (wire_words model_bytes []) = Some (collecting_packet_model_tokens packet) /\
    collecting_input_admitted input = true /\
    collecting_input_execution_bound input bound.
Proof.
  intro H; apply collecting_bytes_accepted_checked in H
    as [input [packet [_ [Hi [Hc [Hb [_ Hcheck]]]]]]].
  destruct (collecting_packet_bound_exact _ _ _ Hb) as [Hp Hm].
  exists input,packet; split; [exact Hi|]; split; [exact Hc|].
  split; [exact Hp|]; split; [exact Hm|]; split.
  - eapply collecting_success_admitted; exact Hi.
  - now apply collecting_check_input_sound in Hcheck.
Qed.

Theorem collecting_bytes_budget_unknown limits program_bytes model_bytes certificate_bytes :
  collecting_documents_within limits program_bytes model_bytes certificate_bytes = false ->
  collecting_check_bytes limits program_bytes model_bytes certificate_bytes = CollectingUnknown.
Proof. intro H; unfold collecting_check_bytes,collecting_check_bytes_with_work; now rewrite H. Qed.

Print Assumptions collecting_bytes_accepted_sound.
Print Assumptions collecting_bytes_accepted_checked.
