(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Format 3, profile 1: finite collecting numeric certificates. The program
   and model fields contain literal integer token lists, independently compared
   by the consuming entry point. Decoding never establishes semantic validity.
   Every container length is checked against remaining tokens before allocation.
   read_size scans only the declared prefix; complete decoder accounting remains separate.
   Semantic quantities and wire lengths use exact integers; rational denominators
   must be positive. Unsupported versions/profiles are distinct from malformed
   encodings. The caller applies the independent byte/resource budget first. *)
From Stdlib Require Import List String Bool Arith ZArith QArith Lia.
From WcetProof Require Import Wire NumericInputWire RegisterIdentity Word32
  MachineRoundCore CollectingFinite CollectingInvariant CollectingFiniteCertificate
  Count Flow.
Import ListNotations.
Local Open Scope Z_scope.

Definition collecting_read_list {A} (p : parser A) : parser (list A) :=
  letp size := read_size in read_many size p.
Definition collecting_read_option_nat : parser (option nat) :=
  letp tag := read_z in fun rest =>
    if Z.eqb tag (-1) then Some (None, rest)
    else if Z.leb 0 tag then Some (Some (Z.to_nat tag), rest) else None.
Definition collecting_read_interval : parser signed_interval :=
  letp lower := read_z in letp upper := read_z in
  preturn (SignedInterval lower upper).
Definition collecting_read_cache_entry : parser (Z * nat) :=
  letp address := read_z in letp age := read_nat in preturn (address, age).
Definition collecting_read_result : parser (register_name * signed_interval) :=
  letp name := numeric_read_register in letp value := collecting_read_interval in
  preturn (name, value).
Definition collecting_read_phase : parser machine_round_phase :=
  letp tag := read_z in fun rest => match tag with
  | 0 => Some (RoundMissFI, rest) | 1 => Some (RoundDI, rest)
  | 2 => Some (RoundEX, rest) | 3 => Some (RoundMEM, rest) | _ => None end.
Definition collecting_read_task : parser collecting_finite_task :=
  letp serial := read_nat in letp address := read_z in letp pc := read_z in
  letp phase := collecting_read_phase in
  letp operands := collecting_read_list collecting_read_interval in
  letp results := collecting_read_list collecting_read_result in
  letp cache := collecting_read_list collecting_read_cache_entry in
  preturn (CollectingFiniteTask (InstructionOccurrence serial address) pc phase operands results cache).
Definition collecting_read_slot : parser collecting_finite_slot :=
  letp tag := read_z in
  if Z.eqb tag 0 then preturn (CollectingFiniteReusable RoundReady)
  else if Z.eqb tag 1 then preturn (CollectingFiniteReusable RoundOldDone)
  else if Z.eqb tag 2 then letp task := collecting_read_task in preturn (CollectingFiniteActive task)
  else fun _ => None.
Definition collecting_read_core : parser collecting_finite_core :=
  letp registers := collecting_read_list collecting_read_interval in
  letp pc := read_z in
  letp first := collecting_read_slot in letp second := collecting_read_slot in
  letp third := collecting_read_slot in letp issue := read_nat in letp request := read_nat in
  letp cache := collecting_read_list collecting_read_cache_entry in
  preturn (CollectingFiniteCore registers pc (CollectingFiniteSlots first second third) issue request cache).
Definition collecting_read_annotation : parser collecting_annotation :=
  letp core := collecting_read_core in letp clock := read_q in preturn (core, clock).
Definition collecting_read_count_graph : parser count_graph :=
  letp nodes := read_nat in letp dimensions := read_nat in
  letp entries := collecting_read_list read_nat in
  letp edges := collecting_read_list read_count_edge in
  preturn (CountGraph nodes dimensions entries edges).
Definition collecting_read_count_witness : parser count_witness :=
  letp rows := collecting_read_list (collecting_read_list read_z) in
  letp upper := collecting_read_list read_z in preturn (CountWitness rows upper).
Definition collecting_read_flow_graph : parser flow_graph :=
  letp vertices := read_nat in letp entry := read_nat in letp exit := read_nat in
  letp edges := collecting_read_list read_flow_edge in preturn (FlowGraph vertices entry exit edges).
Definition collecting_read_flow_witness : parser flow_witness :=
  letp columns := collecting_read_list read_nat in letp primal := collecting_read_list read_q in
  letp potential := collecting_read_list read_q in letp lower := collecting_read_list read_q in
  letp upper := collecting_read_list read_q in letp claimed := read_q in
  preturn (FlowWitness columns primal potential lower upper claimed).
Definition collecting_read_finite_certificate : parser collecting_finite_certificate :=
  letp entry := read_nat in letp count := read_size in
  letp annotations := read_many count collecting_read_annotation in
  letp coverage := read_many count (collecting_read_list collecting_read_option_nat) in
  letp edges := read_many count (collecting_read_list read_nat) in
  letp counts := collecting_read_count_graph in letp count_evidence := collecting_read_count_witness in
  letp flow := collecting_read_flow_graph in letp flow_evidence := collecting_read_flow_witness in
  letp projection := collecting_read_list read_nat in
  preturn (CollectingFiniteCertificate entry annotations coverage edges counts count_evidence flow flow_evidence projection).

Record collecting_certificate_packet := CollectingCertificatePacket {
  collecting_packet_program_tokens : list Z;
  collecting_packet_model_tokens : list Z;
  collecting_packet_certificate : collecting_finite_certificate
}.
Definition collecting_read_certificate_packet : parser collecting_certificate_packet :=
  letp program := collecting_read_list read_z in letp model := collecting_read_list read_z in
  letp certificate := collecting_read_finite_certificate in
  preturn (CollectingCertificatePacket program model certificate).
Definition collecting_decode_certificate_tokens input : numeric_input_result collecting_certificate_packet :=
  match input with
  | magic :: version :: profile :: body =>
      if Z.eqb magic 57434343 then
        if Z.eqb version 3 && Z.eqb profile 1 then
          match collecting_read_certificate_packet body with
          | Some (packet, []) => NumericInputDecoded packet | _ => NumericInputInvalid end
        else NumericInputUnsupported
      else NumericInputInvalid
  | _ => NumericInputInvalid end.
Definition collecting_decode_certificate (input : string) : numeric_input_result collecting_certificate_packet :=
  match wire_integers (wire_words input []) with
  | Some tokens => collecting_decode_certificate_tokens tokens
  | None => NumericInputInvalid end.

Definition collecting_nat_tokens (value : nat) := [Z.of_nat value].
Definition collecting_z_tokens (value : Z) := [value].
Definition collecting_q_tokens (value : Q) := [Qnum value; Z.pos (Qden value)].
Definition collecting_option_nat_tokens value := match value with
  | None => [-1] | Some n => collecting_nat_tokens n end.
Definition collecting_many_tokens {A} (encode : A -> list Z) (values : list A) :=
  List.concat (map encode values).
Definition collecting_list_tokens {A} (encode : A -> list Z) (values : list A) :=
  Z.of_nat (List.length values) :: collecting_many_tokens encode values.
Definition collecting_interval_tokens value := [interval_lower value; interval_upper value].
Definition collecting_cache_entry_tokens (entry : Z * nat) := [fst entry; Z.of_nat (snd entry)].
Definition collecting_result_tokens (result : register_name * signed_interval) :=
  numeric_register_token (fst result) :: collecting_interval_tokens (snd result).
Definition collecting_phase_tokens phase := match phase with
  | RoundMissFI => [0] | RoundDI => [1] | RoundEX => [2] | RoundMEM => [3] end.
Definition collecting_task_tokens task :=
  [Z.of_nat (occurrence_number (collecting_finite_task_occurrence task));
   occurrence_address (collecting_finite_task_occurrence task);
   collecting_finite_task_sequential_pc task] ++
  collecting_phase_tokens (collecting_finite_task_phase task) ++
  collecting_list_tokens collecting_interval_tokens (collecting_finite_task_operands task) ++
  collecting_list_tokens collecting_result_tokens (collecting_finite_task_results task) ++
  collecting_list_tokens collecting_cache_entry_tokens (collecting_finite_task_cache task).
Definition collecting_slot_tokens slot := match slot with
  | CollectingFiniteReusable RoundReady => [0]
  | CollectingFiniteReusable RoundOldDone => [1]
  | CollectingFiniteActive task => 2 :: collecting_task_tokens task end.
Definition collecting_core_tokens core :=
  collecting_list_tokens collecting_interval_tokens (collecting_finite_registers_state core) ++
  [collecting_finite_fetch_pc core] ++
  collecting_slot_tokens (collecting_finite_slot0 (collecting_finite_core_slots core)) ++
  collecting_slot_tokens (collecting_finite_slot1 (collecting_finite_core_slots core)) ++
  collecting_slot_tokens (collecting_finite_slot2 (collecting_finite_core_slots core)) ++
  [Z.of_nat (collecting_finite_next_issue core); Z.of_nat (collecting_finite_next_request core)] ++
  collecting_list_tokens collecting_cache_entry_tokens (collecting_finite_cache_state core).
Definition collecting_annotation_tokens (annotation : collecting_annotation) :=
  collecting_core_tokens (fst annotation) ++ collecting_q_tokens (snd annotation).
Definition collecting_count_edge_tokens edge :=
  [Z.of_nat (count_source edge); Z.of_nat (count_target edge)] ++
  collecting_option_nat_tokens (count_dimension edge).
Definition collecting_count_graph_tokens graph :=
  [Z.of_nat (count_nodes graph); Z.of_nat (count_dimensions graph)] ++
  collecting_list_tokens collecting_nat_tokens (count_entries graph) ++
  collecting_list_tokens collecting_count_edge_tokens (count_edges graph).
Definition collecting_count_witness_tokens witness :=
  collecting_list_tokens (collecting_list_tokens collecting_z_tokens) (count_rows witness) ++
  collecting_list_tokens collecting_z_tokens (count_upper witness).
Definition collecting_flow_edge_tokens edge :=
  [Z.of_nat (flow_source edge); Z.of_nat (flow_target edge); flow_capacity edge; flow_cost edge].
Definition collecting_flow_graph_tokens graph :=
  [Z.of_nat (flow_vertices graph); Z.of_nat (flow_entry graph); Z.of_nat (flow_exit graph)] ++
  collecting_list_tokens collecting_flow_edge_tokens (flow_edges graph).
Definition collecting_flow_witness_tokens witness :=
  collecting_list_tokens collecting_nat_tokens (flow_columns witness) ++
  collecting_list_tokens collecting_q_tokens (flow_primal witness) ++
  collecting_list_tokens collecting_q_tokens (flow_potential witness) ++
  collecting_list_tokens collecting_q_tokens (flow_lower witness) ++
  collecting_list_tokens collecting_q_tokens (flow_upper witness) ++
  collecting_q_tokens (flow_claimed witness).
Definition collecting_finite_certificate_tokens certificate :=
  [Z.of_nat (collecting_finite_entry certificate);
   Z.of_nat (List.length (collecting_finite_annotations certificate))] ++
  collecting_many_tokens collecting_annotation_tokens (collecting_finite_annotations certificate) ++
  collecting_many_tokens (collecting_list_tokens collecting_option_nat_tokens) (collecting_finite_coverage certificate) ++
  collecting_many_tokens (collecting_list_tokens collecting_nat_tokens) (collecting_finite_edges certificate) ++
  collecting_count_graph_tokens (collecting_finite_count_graph certificate) ++
  collecting_count_witness_tokens (collecting_finite_count_witness certificate) ++
  collecting_flow_graph_tokens (collecting_finite_flow_graph certificate) ++
  collecting_flow_witness_tokens (collecting_finite_flow_witness certificate) ++
  collecting_list_tokens collecting_nat_tokens (collecting_finite_projection certificate).
Definition collecting_certificate_body_tokens packet :=
  collecting_list_tokens collecting_z_tokens (collecting_packet_program_tokens packet) ++
  collecting_list_tokens collecting_z_tokens (collecting_packet_model_tokens packet) ++
  collecting_finite_certificate_tokens (collecting_packet_certificate packet).
Definition collecting_certificate_tokens packet :=
  [57434343; 3; 1] ++ collecting_certificate_body_tokens packet.

Lemma collecting_read_nat_literal value rest :
  read_nat (collecting_nat_tokens value ++ rest) = Some (value, rest).
Proof.
  unfold read_nat, collecting_nat_tokens, pbind, read_z; simpl.
  assert (Z.leb 0 (Z.of_nat value) = true) as E by (apply Z.leb_le; lia).
  rewrite E; now rewrite Nat2Z.id.
Qed.
Lemma collecting_read_z_literal value rest :
  read_z (collecting_z_tokens value ++ rest) = Some (value, rest).
Proof. reflexivity. Qed.
Lemma collecting_read_nat_cons_literal value rest :
  read_nat (Z.of_nat value :: rest) = Some (value, rest).
Proof. exact (collecting_read_nat_literal value rest). Qed.
Lemma collecting_read_q_literal value rest :
  read_q (collecting_q_tokens value ++ rest) = Some (value, rest).
Proof. destruct value as [n d]; reflexivity. Qed.
Lemma collecting_read_size_literal size rest :
  (size <= List.length rest)%nat ->
  read_size (Z.of_nat size :: rest) = Some (size, rest).
Proof.
  intro H; rewrite read_size_reference; unfold pbind, read_z.
  assert (Z.leb 0 (Z.of_nat size) && Z.leb (Z.of_nat size) (Z.of_nat (List.length rest)) = true) as E.
  { apply andb_true_iff; split; apply Z.leb_le; lia. }
  rewrite E, Nat2Z.id; reflexivity.
Qed.
Lemma collecting_many_tokens_length A (encode : A -> list Z) values :
  (forall value, (1 <= List.length (encode value))%nat) ->
  (List.length values <= List.length (collecting_many_tokens encode values))%nat.
Proof.
  intro H; induction values; cbn [collecting_many_tokens map List.concat List.length] in *; [lia|].
  rewrite length_app; specialize (H a); unfold collecting_many_tokens in IHvalues; lia.
Qed.
Lemma collecting_read_many_literal A (p : parser A) encode values rest :
  (forall value rest, p (encode value ++ rest) = Some (value, rest)) ->
  read_many (List.length values) p (collecting_many_tokens encode values ++ rest) = Some (values, rest).
Proof.
  intro H; induction values as [|value values IH]; [reflexivity|].
  cbn [collecting_many_tokens map List.concat read_many List.length].
  rewrite <- app_assoc; unfold pbind at 1; rewrite H; unfold pbind at 1.
  unfold collecting_many_tokens in IH; rewrite IH; reflexivity.
Qed.
Lemma collecting_read_list_literal A (p : parser A) encode values rest :
  (forall value rest, p (encode value ++ rest) = Some (value, rest)) ->
  (forall value, (1 <= List.length (encode value))%nat) ->
  collecting_read_list p (collecting_list_tokens encode values ++ rest) = Some (values, rest).
Proof.
  intros Hparse Hsize; unfold collecting_read_list, collecting_list_tokens.
  cbn [app]; unfold pbind at 1; rewrite collecting_read_size_literal.
  - now apply collecting_read_many_literal.
  - rewrite length_app; pose proof (collecting_many_tokens_length A encode values Hsize); lia.
Qed.

Lemma collecting_read_option_nat_literal value rest :
  collecting_read_option_nat (collecting_option_nat_tokens value ++ rest) = Some (value, rest).
Proof.
  destruct value as [value|]; [|reflexivity].
  unfold collecting_read_option_nat, collecting_option_nat_tokens, collecting_nat_tokens, pbind, read_z.
  cbn [app].
  assert (Z.eqb (Z.of_nat value) (-1) = false) as E by (apply Z.eqb_neq; lia).
  assert (Z.leb 0 (Z.of_nat value) = true) as N by (apply Z.leb_le; lia).
  rewrite E, N, Nat2Z.id; reflexivity.
Qed.
Lemma collecting_read_interval_literal value rest :
  collecting_read_interval (collecting_interval_tokens value ++ rest) = Some (value, rest).
Proof. destruct value; reflexivity. Qed.
Lemma collecting_read_cache_entry_literal entry rest :
  collecting_read_cache_entry (collecting_cache_entry_tokens entry ++ rest) = Some (entry, rest).
Proof.
  destruct entry as [address age].
  change (match read_nat (collecting_nat_tokens age ++ rest) with
    | Some (age, tail) => Some ((address, age), tail) | None => None end = Some ((address, age), rest)).
  rewrite collecting_read_nat_literal; reflexivity.
Qed.
Lemma collecting_read_result_literal result rest :
  collecting_read_result (collecting_result_tokens result ++ rest) = Some (result, rest).
Proof.
  destruct result as [name value]. unfold collecting_read_result, collecting_result_tokens; cbn [fst snd app].
  unfold pbind at 1; rewrite numeric_register_parse_literal.
  unfold pbind at 1; rewrite collecting_read_interval_literal; reflexivity.
Qed.
Lemma collecting_read_phase_literal phase rest :
  collecting_read_phase (collecting_phase_tokens phase ++ rest) = Some (phase, rest).
Proof. destruct phase; reflexivity. Qed.

Lemma collecting_read_nat_list_literal values rest :
  collecting_read_list read_nat (collecting_list_tokens collecting_nat_tokens values ++ rest) = Some (values, rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_nat_literal|intro; reflexivity]. Qed.
Lemma collecting_read_z_list_literal values rest :
  collecting_read_list read_z (collecting_list_tokens collecting_z_tokens values ++ rest) = Some (values, rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_z_literal|intro; reflexivity]. Qed.
Lemma collecting_read_q_list_literal values rest :
  collecting_read_list read_q (collecting_list_tokens collecting_q_tokens values ++ rest) = Some (values, rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_q_literal|intro; simpl; lia]. Qed.
Lemma collecting_read_option_nat_list_literal values rest :
  collecting_read_list collecting_read_option_nat
    (collecting_list_tokens collecting_option_nat_tokens values ++ rest) = Some (values, rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_option_nat_literal|intros [n|]; reflexivity]. Qed.
Lemma collecting_read_interval_list_literal values rest :
  collecting_read_list collecting_read_interval
    (collecting_list_tokens collecting_interval_tokens values ++ rest) = Some (values, rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_interval_literal|intro; simpl; lia]. Qed.
Lemma collecting_read_result_list_literal values rest :
  collecting_read_list collecting_read_result
    (collecting_list_tokens collecting_result_tokens values ++ rest) = Some (values, rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_result_literal|intros [r v]; simpl; lia]. Qed.
Lemma collecting_read_cache_list_literal values rest :
  collecting_read_list collecting_read_cache_entry
    (collecting_list_tokens collecting_cache_entry_tokens values ++ rest) = Some (values, rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_cache_entry_literal|intro; simpl; lia]. Qed.

#[local] Hint Rewrite collecting_read_nat_literal collecting_read_nat_cons_literal collecting_read_z_literal collecting_read_q_literal
  collecting_read_option_nat_literal collecting_read_interval_literal collecting_read_cache_entry_literal
  collecting_read_result_literal collecting_read_phase_literal collecting_read_nat_list_literal
  collecting_read_z_list_literal collecting_read_q_list_literal collecting_read_option_nat_list_literal
  collecting_read_interval_list_literal collecting_read_result_list_literal collecting_read_cache_list_literal
  : collecting_wire.
Ltac collecting_wire_parse :=
  repeat (rewrite <- app_assoc);
  repeat (unfold pbind at 1; autorewrite with collecting_wire; cbn [preturn app read_z]);
  reflexivity.

Lemma collecting_read_task_literal task rest :
  collecting_read_task (collecting_task_tokens task ++ rest) = Some (task, rest).
Proof.
  destruct task as [[serial address] pc phase operands results cache].
  unfold collecting_read_task, collecting_task_tokens.
  cbn [collecting_finite_task_occurrence occurrence_number occurrence_address
    collecting_finite_task_sequential_pc collecting_finite_task_phase collecting_finite_task_operands
    collecting_finite_task_results collecting_finite_task_cache].
  collecting_wire_parse.
Qed.
#[local] Hint Rewrite collecting_read_task_literal : collecting_wire.
Lemma collecting_read_slot_literal slot rest :
  collecting_read_slot (collecting_slot_tokens slot ++ rest) = Some (slot, rest).
Proof.
  destruct slot as [[|]|task]; try reflexivity.
  change (match collecting_read_task (collecting_task_tokens task ++ rest) with
    | Some (task, tail) => Some (CollectingFiniteActive task, tail) | None => None end =
    Some (CollectingFiniteActive task, rest)).
  rewrite collecting_read_task_literal; reflexivity.
Qed.
#[local] Hint Rewrite collecting_read_slot_literal : collecting_wire.
Lemma collecting_read_core_literal core rest :
  collecting_read_core (collecting_core_tokens core ++ rest) = Some (core, rest).
Proof.
  destruct core as [registers pc [first second third] issue request cache].
  unfold collecting_read_core, collecting_core_tokens.
  cbn [collecting_finite_registers_state collecting_finite_fetch_pc collecting_finite_core_slots
    collecting_finite_slot0 collecting_finite_slot1 collecting_finite_slot2
    collecting_finite_next_issue collecting_finite_next_request collecting_finite_cache_state].
  collecting_wire_parse.
Qed.
#[local] Hint Rewrite collecting_read_core_literal : collecting_wire.
Lemma collecting_read_annotation_literal annotation rest :
  collecting_read_annotation (collecting_annotation_tokens annotation ++ rest) = Some (annotation, rest).
Proof.
  destruct annotation as [core clock]. unfold collecting_read_annotation, collecting_annotation_tokens.
  cbn [fst snd]. collecting_wire_parse.
Qed.
#[local] Hint Rewrite collecting_read_annotation_literal : collecting_wire.
Lemma collecting_read_count_edge_literal edge rest :
  read_count_edge (collecting_count_edge_tokens edge ++ rest) = Some (edge, rest).
Proof.
  destruct edge as [source target [dimension|]];
    unfold read_count_edge, collecting_count_edge_tokens;
    cbn [count_source count_target count_dimension app];
    unfold pbind at 1; rewrite collecting_read_nat_cons_literal;
    unfold pbind at 1; rewrite collecting_read_nat_cons_literal;
    cbn [collecting_option_nat_tokens collecting_nat_tokens app pbind read_z].
  - assert (Z.eqb (Z.of_nat dimension) (-1) = false) as E by (apply Z.eqb_neq; lia).
    assert (Z.leb 0 (Z.of_nat dimension) = true) as N by (apply Z.leb_le; lia).
    rewrite E, N, Nat2Z.id; reflexivity.
  - reflexivity.
Qed.
#[local] Hint Rewrite collecting_read_count_edge_literal : collecting_wire.
Lemma collecting_read_count_edge_list_literal edges rest :
  collecting_read_list read_count_edge (collecting_list_tokens collecting_count_edge_tokens edges ++ rest) = Some (edges, rest).
Proof.
  apply collecting_read_list_literal; [apply collecting_read_count_edge_literal|].
  intro; unfold collecting_count_edge_tokens; simpl; lia.
Qed.
#[local] Hint Rewrite collecting_read_count_edge_list_literal : collecting_wire.
Lemma collecting_read_count_graph_literal graph rest :
  collecting_read_count_graph (collecting_count_graph_tokens graph ++ rest) = Some (graph, rest).
Proof.
  destruct graph as [nodes dimensions entries edges].
  unfold collecting_read_count_graph, collecting_count_graph_tokens.
  cbn [count_nodes count_dimensions count_entries count_edges]. collecting_wire_parse.
Qed.
#[local] Hint Rewrite collecting_read_count_graph_literal : collecting_wire.
Lemma collecting_read_z_matrix_literal rows rest :
  collecting_read_list (collecting_read_list read_z)
    (collecting_list_tokens (collecting_list_tokens collecting_z_tokens) rows ++ rest) = Some (rows, rest).
Proof.
  apply collecting_read_list_literal; [apply collecting_read_z_list_literal|].
  intro; unfold collecting_list_tokens; simpl; lia.
Qed.
#[local] Hint Rewrite collecting_read_z_matrix_literal : collecting_wire.
Lemma collecting_read_count_witness_literal witness rest :
  collecting_read_count_witness (collecting_count_witness_tokens witness ++ rest) = Some (witness, rest).
Proof.
  destruct witness as [rows upper]. unfold collecting_read_count_witness, collecting_count_witness_tokens.
  cbn [count_rows count_upper]. collecting_wire_parse.
Qed.
#[local] Hint Rewrite collecting_read_count_witness_literal : collecting_wire.
Lemma collecting_read_flow_edge_literal edge rest :
  read_flow_edge (collecting_flow_edge_tokens edge ++ rest) = Some (edge, rest).
Proof.
  destruct edge as [source target capacity cost]. unfold read_flow_edge, collecting_flow_edge_tokens.
  cbn [flow_source flow_target flow_capacity flow_cost]. collecting_wire_parse.
Qed.
#[local] Hint Rewrite collecting_read_flow_edge_literal : collecting_wire.
Lemma collecting_read_flow_edge_list_literal edges rest :
  collecting_read_list read_flow_edge (collecting_list_tokens collecting_flow_edge_tokens edges ++ rest) = Some (edges, rest).
Proof. apply collecting_read_list_literal; [apply collecting_read_flow_edge_literal|intro; simpl; lia]. Qed.
#[local] Hint Rewrite collecting_read_flow_edge_list_literal : collecting_wire.
Lemma collecting_read_flow_graph_literal graph rest :
  collecting_read_flow_graph (collecting_flow_graph_tokens graph ++ rest) = Some (graph, rest).
Proof.
  destruct graph as [vertices entry exit edges]. unfold collecting_read_flow_graph, collecting_flow_graph_tokens.
  cbn [flow_vertices flow_entry flow_exit flow_edges]. collecting_wire_parse.
Qed.
#[local] Hint Rewrite collecting_read_flow_graph_literal : collecting_wire.
Lemma collecting_read_flow_witness_literal witness rest :
  collecting_read_flow_witness (collecting_flow_witness_tokens witness ++ rest) = Some (witness, rest).
Proof.
  destruct witness as [columns primal potential lower upper claimed].
  unfold collecting_read_flow_witness, collecting_flow_witness_tokens.
  cbn [flow_columns flow_primal flow_potential flow_lower flow_upper flow_claimed]. collecting_wire_parse.
Qed.
#[local] Hint Rewrite collecting_read_flow_witness_literal : collecting_wire.

Lemma collecting_annotation_tokens_nonempty annotation :
  (1 <= List.length (collecting_annotation_tokens annotation))%nat.
Proof.
  destruct annotation as [core clock]; unfold collecting_annotation_tokens, collecting_core_tokens.
  cbn [fst snd]; repeat rewrite length_app.
  unfold collecting_list_tokens; cbn [List.length]; lia.
Qed.
Lemma collecting_read_annotations_literal annotations rest :
  read_many (List.length annotations) collecting_read_annotation
    (collecting_many_tokens collecting_annotation_tokens annotations ++ rest) = Some (annotations, rest).
Proof. apply collecting_read_many_literal, collecting_read_annotation_literal. Qed.
Lemma collecting_read_coverage_literal count coverage rest :
  List.length coverage = count ->
  read_many count (collecting_read_list collecting_read_option_nat)
    (collecting_many_tokens (collecting_list_tokens collecting_option_nat_tokens) coverage ++ rest) = Some (coverage, rest).
Proof. intros <-; apply collecting_read_many_literal, collecting_read_option_nat_list_literal. Qed.
Lemma collecting_read_edge_rows_literal count rows rest :
  List.length rows = count ->
  read_many count (collecting_read_list read_nat)
    (collecting_many_tokens (collecting_list_tokens collecting_nat_tokens) rows ++ rest) = Some (rows, rest).
Proof. intros <-; apply collecting_read_many_literal, collecting_read_nat_list_literal. Qed.

Theorem collecting_finite_certificate_parse_literal certificate rest :
  collecting_finite_certificate_shape certificate = true ->
  collecting_read_finite_certificate (collecting_finite_certificate_tokens certificate ++ rest) =
    Some (certificate, rest).
Proof.
  intro Hshape; apply collecting_finite_certificate_shape_checked in Hshape.
  destruct certificate as [entry annotations coverage edges counts count_witness flow flow_witness projection].
  cbn in Hshape; destruct Hshape as [Hcoverage Hedges].
  unfold collecting_read_finite_certificate, collecting_finite_certificate_tokens.
  cbn [collecting_finite_entry collecting_finite_annotations collecting_finite_coverage
    collecting_finite_edges collecting_finite_count_graph collecting_finite_count_witness
    collecting_finite_flow_graph collecting_finite_flow_witness collecting_finite_projection app].
  repeat rewrite <- app_assoc.
  unfold pbind at 1; rewrite collecting_read_nat_cons_literal.
  unfold pbind at 1; rewrite collecting_read_size_literal.
  - unfold pbind at 1; rewrite collecting_read_annotations_literal.
    unfold pbind at 1; rewrite collecting_read_coverage_literal by exact Hcoverage.
    unfold pbind at 1; rewrite collecting_read_edge_rows_literal by exact Hedges.
    collecting_wire_parse.
  - repeat rewrite length_app.
    pose proof (collecting_many_tokens_length collecting_annotation collecting_annotation_tokens
      annotations collecting_annotation_tokens_nonempty); lia.
Qed.

Theorem collecting_certificate_packet_parse_literal packet rest :
  collecting_finite_certificate_shape (collecting_packet_certificate packet) = true ->
  collecting_read_certificate_packet (collecting_certificate_body_tokens packet ++ rest) = Some (packet, rest).
Proof.
  destruct packet as [program model certificate]; cbn [collecting_packet_certificate]; intro Hshape.
  unfold collecting_read_certificate_packet, collecting_certificate_body_tokens.
  cbn [collecting_packet_program_tokens collecting_packet_model_tokens collecting_packet_certificate].
  repeat rewrite <- app_assoc.
  unfold pbind at 1; rewrite collecting_read_z_list_literal.
  unfold pbind at 1; rewrite collecting_read_z_list_literal.
  unfold pbind at 1; rewrite collecting_finite_certificate_parse_literal by exact Hshape; reflexivity.
Qed.

Theorem collecting_certificate_token_roundtrip packet :
  collecting_finite_certificate_shape (collecting_packet_certificate packet) = true ->
  collecting_decode_certificate_tokens (collecting_certificate_tokens packet) = NumericInputDecoded packet.
Proof.
  intro Hshape; unfold collecting_decode_certificate_tokens, collecting_certificate_tokens.
  cbn [app Z.eqb Pos.eqb andb].
  pose proof (collecting_certificate_packet_parse_literal packet [] Hshape) as Hparse.
  rewrite app_nil_r in Hparse; rewrite Hparse; reflexivity.
Qed.

Lemma collecting_read_many_length A count (p : parser A) input values rest :
  read_many count p input = Some (values, rest) -> List.length values = count.
Proof.
  revert input values rest; induction count as [|count IH]; intros input values rest H.
  - inversion H; reflexivity.
  - cbn [read_many] in H; unfold pbind in H.
    destruct (p input) as [[value tail]|] eqn:Hfirst; [|discriminate].
    destruct (read_many count p tail) as [[others final]|] eqn:Hothers; [|discriminate].
    inversion H; subst; cbn [List.length]; f_equal; eapply IH; eauto.
Qed.

Theorem collecting_parsed_certificate_shape input certificate rest :
  collecting_read_finite_certificate input = Some (certificate, rest) ->
  collecting_finite_certificate_shape certificate = true.
Proof.
  unfold collecting_read_finite_certificate, pbind.
  destruct (read_nat input) as [[entry t0]|] eqn:He; [|discriminate].
  destruct (read_size t0) as [[count t1]|] eqn:Hn; [|discriminate].
  destruct (read_many count collecting_read_annotation t1) as [[annotations t2]|] eqn:Ha; [|discriminate].
  destruct (read_many count (collecting_read_list collecting_read_option_nat) t2) as [[coverage t3]|] eqn:Hc; [|discriminate].
  destruct (read_many count (collecting_read_list read_nat) t3) as [[edges t4]|] eqn:Hr; [|discriminate].
  destruct (collecting_read_count_graph t4) as [[counts t5]|]; [|discriminate].
  destruct (collecting_read_count_witness t5) as [[count_witness t6]|]; [|discriminate].
  destruct (collecting_read_flow_graph t6) as [[flow t7]|]; [|discriminate].
  destruct (collecting_read_flow_witness t7) as [[flow_witness t8]|]; [|discriminate].
  destruct (collecting_read_list read_nat t8) as [[projection t9]|]; [|discriminate].
  intro H; inversion H; subst.
  apply collecting_read_many_length in Ha, Hc, Hr.
  unfold collecting_finite_certificate_shape; cbn.
  rewrite Ha, Hc, Hr, Nat.eqb_refl; reflexivity.
Qed.

Theorem collecting_parsed_packet_shape input packet rest :
  collecting_read_certificate_packet input = Some (packet, rest) ->
  collecting_finite_certificate_shape (collecting_packet_certificate packet) = true.
Proof.
  unfold collecting_read_certificate_packet, pbind.
  destruct (collecting_read_list read_z input) as [[program t0]|]; [|discriminate].
  destruct (collecting_read_list read_z t0) as [[model t1]|]; [|discriminate].
  destruct (collecting_read_finite_certificate t1) as [[certificate t2]|] eqn:Hcert; [|discriminate].
  intro H; inversion H; subst; cbn; eapply collecting_parsed_certificate_shape; eauto.
Qed.

Theorem collecting_certificate_consumes_all bytes packet :
  collecting_decode_certificate bytes = NumericInputDecoded packet ->
  exists body, wire_integers (wire_words bytes []) = Some (57434343 :: 3 :: 1 :: body) /\
    collecting_read_certificate_packet body = Some (packet, []).
Proof.
  unfold collecting_decode_certificate.
  destruct (wire_integers (wire_words bytes [])) as [tokens|] eqn:Htokens; [|discriminate].
  unfold collecting_decode_certificate_tokens.
  destruct tokens as [|magic [|version [|profile body]]]; try discriminate.
  destruct (Z.eqb magic 57434343) eqn:Hmagic; [|discriminate].
  destruct (Z.eqb version 3 && Z.eqb profile 1) eqn:Hversion; [|discriminate].
  destruct (collecting_read_certificate_packet body) as [[value rest]|] eqn:Hbody; [|discriminate].
  destruct rest; [|discriminate]. intros H; inversion H; subst value.
  apply Z.eqb_eq in Hmagic; apply andb_true_iff in Hversion; destruct Hversion as [Hv Hp].
  apply Z.eqb_eq in Hv, Hp; subst magic version profile. exists body; auto.
Qed.

Theorem collecting_certificate_version_incompatible body version profile :
  version <> 3 \/ profile <> 1 ->
  collecting_decode_certificate_tokens (57434343 :: version :: profile :: body) = NumericInputUnsupported.
Proof.
  intro H; unfold collecting_decode_certificate_tokens.
  assert (Z.eqb version 3 && Z.eqb profile 1 = false) as E.
  { apply Bool.not_true_is_false; rewrite andb_true_iff, !Z.eqb_eq; tauto. }
  cbn [Z.eqb Pos.eqb]; rewrite E; reflexivity.
Qed.

Print Assumptions collecting_certificate_token_roundtrip.
Print Assumptions collecting_certificate_consumes_all.
Print Assumptions collecting_parsed_packet_shape.
