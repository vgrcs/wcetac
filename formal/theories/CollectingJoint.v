(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Joint architectural, invariant and timing guarantee for one maximal run.
   Empty code uses its initial annotation as a semantic result, without
   demanding a nonexistent row in the canonical empty certificate. *)
From Stdlib Require Import List Bool Arith ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
  MachineRoundCore MachineProgram MachineProgramSequential MachineRankedRuns
  LocalMachineProgram LocalMachineSequential CollectingSlots CollectingTimedRound
  CollectingFinite CollectingInvariant CollectingProgram Invariant InvariantArray Count CountArray Flow
  CollectingCertificate CollectingFiniteCertificate CollectingIndexed CollectingEmpty
  NumericInputWire CollectingInputWire CollectingCertificateWire CollectingBudget
  CollectingByteConsumer CollectingAssemblyConsumer Wire.
Import ListNotations.
Local Open Scope Q_scope.

Lemma collecting_local_path_reachable program parameters registers before labels after :
  collecting_initial_states program parameters registers before ->
  local_machine_path program parameters before labels after ->
  collecting_program_reachable program parameters registers after.
Proof.
  intros Hinitial Hpath.
  assert (Hreach : collecting_program_reachable program parameters registers before).
  { constructor; exact Hinitial. }
  clear Hinitial; revert Hreach; induction Hpath; intro Hreach; [exact Hreach|].
  apply IHHpath. eapply reachable_step; [exact Hreach|]. exists event; exact H.
Qed.

Lemma collecting_index_tables_annotation certificate tables index :
  collecting_index_tables_of_certificate certificate = Some tables ->
  bounded_annotation (collecting_certificate_invariants
    (collecting_table_certificate certificate tables)) index =
  nth_error (collecting_finite_annotations certificate) index.
Proof.
  unfold collecting_index_tables_of_certificate.
  destruct (collecting_index_input_shape certificate); [|discriminate].
  destruct (invariant_array_of_lists (collecting_finite_entry certificate)
    (collecting_finite_annotations certificate) (collecting_finite_coverage certificate))
    as [invariants|] eqn:Hi; [|discriminate].
  destruct (count_array_of_list None (map (@Some (list nat)) (collecting_finite_edges certificate)));
    [|discriminate].
  destruct (count_array_of_list None (map (@Some count_edge)
    (count_edges (collecting_finite_count_graph certificate)))); [|discriminate].
  destruct (count_array_of_list (FlowEdge 0 0 0 0)
    (flow_edges (collecting_finite_flow_graph certificate))); [|discriminate].
  destruct (count_array_of_list 0%nat (collecting_finite_projection certificate)); [|discriminate].
  intro H; inversion H; subst tables; cbn.
  eapply invariant_array_of_lists_annotation; exact Hi.
Qed.

Lemma collecting_indexed_path_covered program parameters registers certificate bound before labels after :
  collecting_check_indexed program parameters registers certificate = CollectingAccepted bound ->
  collecting_initial_states program parameters registers before ->
  local_machine_path program parameters before labels after ->
  exists index annotation,
    nth_error (collecting_finite_annotations certificate) index = Some annotation /\
    collecting_annotation_gamma annotation after.
Proof.
  intros Hcheck Hinitial Hpath.
  destruct (collecting_indexed_accepted_components _ _ _ _ _ Hcheck)
    as [tables [Ht [_ [_ [Hi [Hr _]]]]]].
  pose proof (collecting_certificate_invariant_checked _ _ _ _ Hi Hr) as Hinv.
  destruct (collecting_checked_invariant_sound _ _ _ _ Hinv after
    (collecting_local_path_reachable _ _ _ _ _ _ Hinitial Hpath))
    as [index [annotation [Hrow Hgamma]]].
  exists index,annotation; split; [|exact Hgamma].
  rewrite (collecting_index_tables_annotation _ _ _ Ht) in Hrow; exact Hrow.
Qed.

(* The origin of the covering annotation is explicit, including the empty
   rule. gamma also covers cache and all three slots, not just registers. *)
Definition collecting_result_covered input certificate after : Prop :=
  exists annotation,
    (match machine_program_code (collecting_input_program input) with
     | [] => annotation = collecting_initial_annotation (collecting_input_program input)
         (collecting_input_registers input)
     | _ => exists index, nth_error (collecting_finite_annotations certificate) index = Some annotation
     end) /\
    collecting_annotation_gamma annotation after /\
    collecting_program_terminal (collecting_input_program input)
      (fst (collecting_annotation_meaning annotation)) = true /\
    machine_registers_gamma
      (collecting_registers (fst (collecting_annotation_meaning annotation)))
      (round_core_registers (fst after)).

Definition collecting_input_joint_result input certificate bound : Prop :=
  forall registers labels after,
    machine_registers_gamma (collecting_finite_registers_meaning (collecting_input_registers input)) registers ->
    local_machine_path (collecting_input_program input) (collecting_input_parameters input)
      (local_machine_initial (collecting_input_program input) (collecting_input_parameters input) registers 0)
      labels after ->
    local_machine_maximal (collecting_input_program input) (collecting_input_parameters input) after ->
    local_machine_terminal (collecting_input_program input) after = true /\
    machine_program_sequential_prefix (collecting_input_program input) registers
      (length (machine_program_code (collecting_input_program input))) (round_core_registers (fst after)) /\
    collecting_result_covered input certificate after /\ snd after <= bound.

Theorem collecting_check_input_joint_sound input certificate bound :
  collecting_input_admitted input = true ->
  fst (collecting_check_input_with_work input certificate) = CollectingAccepted bound ->
  collecting_input_joint_result input certificate bound.
Proof.
  intros Hadmit Hcheck registers labels after Hregisters Hpath Hmaximal.
  assert (Hinitial : collecting_initial_states (collecting_input_program input)
    (collecting_input_parameters input) (collecting_input_registers input)
    (local_machine_initial (collecting_input_program input) (collecting_input_parameters input) registers 0)).
  { exists registers; auto. }
  destruct (collecting_check_input_sound _ _ _ Hcheck) as [Hfinite _].
  destruct (Hfinite _ _ _ Hinitial Hpath Hmaximal) as [Hterminal Hbound].
  split; [exact Hterminal|]. split.
  - eapply local_machine_terminal_sequential_result; [| |exact Hpath|exact Hterminal].
    + unfold collecting_input_admitted in Hadmit; rewrite !andb_true_iff in Hadmit; tauto.
    + unfold machine_round_file_admitted; apply forallb_forall; intros key _.
      specialize (Hregisters key). unfold interval_gamma in Hregisters.
      rewrite andb_true_iff,!Z.leb_le; tauto.
  - split; [|exact Hbound].
    assert (Hcoverage : exists annotation,
      (match machine_program_code (collecting_input_program input) with
       | [] => annotation = collecting_initial_annotation (collecting_input_program input)
           (collecting_input_registers input)
       | _ => exists index, nth_error (collecting_finite_annotations certificate) index = Some annotation
       end) /\ collecting_annotation_gamma annotation after).
    { unfold collecting_check_input_with_work in Hcheck.
      destruct (machine_program_code (collecting_input_program input)) as [|instruction rest] eqn:Hcode.
      - destruct (collecting_empty_initial_path _ _ _ _ _ _ Hcode Hinitial Hpath) as [_ ->].
        eexists; split; [reflexivity|].
        eapply collecting_initial_annotation_contains; exact Hinitial.
      - destruct (collecting_indexed_path_covered _ _ _ _ _ _ _ _ Hcheck Hinitial Hpath)
          as [index [annotation [Hrow Hgamma]]].
        exists annotation; split; [now exists index|exact Hgamma]. }
    destruct Hcoverage as [annotation [Horigin Hgamma]].
    exists annotation; split; [exact Horigin|]. split; [exact Hgamma|]. split.
    + rewrite (collecting_program_terminal_same _ _ _ (proj1 Hgamma)); exact Hterminal.
    + exact (collecting_registers_contain _ _ (proj1 Hgamma)).
Qed.

Theorem collecting_bytes_accepted_joint_sound limits program_bytes model_bytes certificate_bytes bound :
  collecting_check_bytes limits program_bytes model_bytes certificate_bytes = CollectingAccepted bound ->
  exists input packet,
    collecting_decode_inputs program_bytes model_bytes = NumericInputDecoded input /\
    collecting_decode_certificate certificate_bytes = NumericInputDecoded packet /\
    collecting_packet_bound program_bytes model_bytes packet = true /\
    collecting_input_joint_result input (collecting_packet_certificate packet) bound /\
    collecting_input_execution_bound input bound.
Proof.
  intro H; apply collecting_bytes_accepted_checked in H
    as [input [packet [_ [Hi [Hc [Hb [_ Hcheck]]]]]]].
  exists input,packet; split; [exact Hi|]; split; [exact Hc|]; split; [exact Hb|]; split.
  - eapply collecting_check_input_joint_sound; [eapply collecting_success_admitted; exact Hi|exact Hcheck].
  - eapply collecting_check_input_sound; exact Hcheck.
Qed.

Theorem collecting_assembly_bytes_accepted_joint_sound limits source model_bytes certificate_bytes bound :
  collecting_assembly_check_bytes limits source model_bytes certificate_bytes = CollectingAccepted bound ->
  exists input packet,
    collecting_assembly_input_meaning source model_bytes input /\
    collecting_assembly_decode_certificate certificate_bytes = NumericInputDecoded packet /\
    collecting_assembly_packet_bound input model_bytes packet = true /\
    collecting_input_joint_result input (collecting_packet_certificate packet) bound /\
    collecting_input_execution_bound input bound.
Proof.
  intro H; apply collecting_assembly_bytes_accepted_checked in H
    as [input [packet [_ [Hi [Hc [Hb [_ Hcheck]]]]]]].
  apply collecting_assembly_decode_sound in Hi as [Hmeaning Hadmit].
  exists input,packet; split; [exact Hmeaning|]; split; [exact Hc|]; split; [exact Hb|]; split.
  - now apply collecting_check_input_joint_sound.
  - eapply collecting_check_input_sound; exact Hcheck.
Qed.

Print Assumptions collecting_bytes_accepted_joint_sound.
Print Assumptions collecting_assembly_bytes_accepted_joint_sound.
