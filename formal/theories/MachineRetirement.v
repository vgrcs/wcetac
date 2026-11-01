(* SPDX-License-Identifier: BSD-3-Clause *)
(* Numeric-register retirement after the explicit writes in MachineInstructions.
   memoryInstr_ must also install the successor PC and the identical taskNextPc.
   Here ordinary instructions use the immutable fetched occurrence address+4;
   the source instead reads stored taskNextPc. Their correspondence requires a
   task-identity/next-PC invariant, which this module does not establish.
   Explicit PC writers and B/BL use their computed singleton destination.

   One immutable instruction-image lookup determines execution, explicit writes
   and reservation dependencies. There is no authoritative second task opcode
   or supplied effect mask. This image is a typed semantic input, not a verified
   assembly/byte decoder. B/BL implement source offsets relative to the fetched
   instruction address and BL saves address+4 in LR.

   Equality with expected continuation checks the computed PC; the future CFG
   adapter must derive that continuation from the program/calling context. The
   range/equality check does not establish target alignment, image membership,
   source-layout displacement correctness, or call-stack/return correctness.
   Conditional branches, loads/stores,
   saved comparison/provenance metadata, cache/LR and actual stage transitions
   remain outside this numeric-register composition. No ISA policy changes.
*)
From Stdlib Require Import List ZArith Bool Lia QArith.
From WcetProof Require Import RegisterIdentity Word32 WordBits MachineInstructions MachineOwnership.
Import ListNotations.
Open Scope Z_scope.
Set Implicit Arguments.

Inductive retirement_instruction :=
| RetirementNumeric (instruction : machine_numeric_instruction)
| RetirementBranch (offset : Z)
| RetirementBranchLink (offset : Z).

Definition retirement_instruction_admitted instruction := match instruction with
| RetirementNumeric numeric => machine_numeric_admitted numeric
| _ => true end.
Definition retirement_write_names instruction := match instruction with
| RetirementNumeric numeric => machine_write_names numeric
| RetirementBranch _ => [R15]
| RetirementBranchLink _ => [R14;R15] end.
Definition retirement_reservation_names instruction := match instruction with
| RetirementNumeric numeric => machine_write_names numeric ++ machine_source_names numeric
| _ => [] end.
(* The source's names(B/BL) is empty despite the writes above. Control-boundary
   handling is responsible for their ordering; this module does not silently
   turn their writes into additional reservations. Numeric duplicate aliases
   are harmless because reservation membership uses canonical register keys. *)
Definition retirement_writes_pc instruction := existsb (fun name => register_eqb name R15)
  (retirement_write_names instruction).
Definition retirement_image := Z -> option retirement_instruction.
Definition retirement_lookup (image : retirement_image) occurrence :=
  match occurrence_pc (Some occurrence) with
  | PcUnknown _ => None
  | PcOperand _ => match image (occurrence_address occurrence) with
      | Some instruction => if retirement_instruction_admitted instruction then Some instruction else None
      | None => None end end.
Definition retirement_image_admitted (image : retirement_image) address :=
  match image address with Some instruction => retirement_instruction_admitted instruction | None => false end.
Definition retirement_image_effects (image : retirement_image) address :=
  match image address with Some instruction => retirement_reservation_names instruction | None => [] end.

Theorem retirement_lookup_from_image image occurrence instruction :
  retirement_lookup image occurrence = Some instruction ->
  image (occurrence_address occurrence) = Some instruction /\
  retirement_instruction_admitted instruction = true /\
  exists pc, occurrence_pc (Some occurrence) = PcOperand pc.
Proof.
  unfold retirement_lookup; destruct (occurrence_pc (Some occurrence)) as [pc|] eqn:Hpc; [|discriminate].
  destruct (image (occurrence_address occurrence)) as [found|] eqn:Himage; [|discriminate].
  destruct (retirement_instruction_admitted found) eqn:Hadmit; [|discriminate].
  intro H; inversion H; subst; repeat split; eauto.
Qed.

Theorem retirement_same_image_effects image occurrence instruction :
  retirement_lookup image occurrence = Some instruction ->
  retirement_image_effects image (occurrence_address occurrence) = retirement_reservation_names instruction.
Proof.
  intro H; destruct (@retirement_lookup_from_image _ _ _ H) as [Himage _].
  unfold retirement_image_effects; now rewrite Himage.
Qed.
Theorem retirement_slot_reservations {Snapshot} image occurrence instruction stage
    (snapshot : Snapshot) target finish :
  retirement_lookup image occurrence = Some instruction ->
  slot_reservations (retirement_image_effects image)
    (MachineLive stage occurrence snapshot target finish) =
  if ownership_reserves stage then map register_key (retirement_reservation_names instruction) else [].
Proof. intro H; unfold slot_reservations; now rewrite (@retirement_same_image_effects _ _ _ H). Qed.
Theorem retirement_numeric_writes_reserved {Snapshot} image occurrence instruction stage
    (snapshot : Snapshot) target finish key :
  retirement_lookup image occurrence = Some (RetirementNumeric instruction) ->
  ownership_reserves stage = true -> In key (map register_key (machine_write_names instruction)) ->
  In key (slot_reservations (retirement_image_effects image)
    (MachineLive stage occurrence snapshot target finish)).
Proof.
  intros Hlookup Hstage Hwrite.
  rewrite (@retirement_slot_reservations Snapshot image occurrence (RetirementNumeric instruction)
    stage snapshot target finish Hlookup), Hstage.
  cbn [retirement_reservation_names]; rewrite map_app,in_app_iff; auto.
Qed.
Theorem retirement_repeated_address_same_effects image first second :
  occurrence_address first = occurrence_address second ->
  retirement_lookup image first = retirement_lookup image second.
Proof.
  destruct first as [number address],second as [number' address']; cbn; intros ->.
  reflexivity.
Qed.

Definition retirement_raw_abstract occurrence operands current instruction := match instruction with
| RetirementNumeric numeric => machine_execute_abstract (Some occurrence) operands current numeric
| RetirementBranch offset => match occurrence_pc (Some occurrence) with
    | PcOperand pc => Some (register_write current R15 (machine_singleton (pc - 4 + offset)))
    | PcUnknown _ => None end
| RetirementBranchLink offset => match occurrence_pc (Some occurrence) with
    | PcOperand pc => Some (register_write (register_write current R14 (machine_singleton pc))
        R15 (machine_singleton (pc - 4 + offset)))
    | PcUnknown _ => None end end.
Definition retirement_raw_concrete occurrence operands current instruction := match instruction with
| RetirementNumeric numeric => machine_execute_concrete (Some occurrence) operands current numeric
| RetirementBranch offset => match occurrence_pc (Some occurrence) with
    | PcOperand pc => Some (register_write current R15 (word_wrap (pc - 4 + offset)))
    | PcUnknown _ => None end
| RetirementBranchLink offset => match occurrence_pc (Some occurrence) with
    | PcOperand pc => Some (register_write (register_write current R14 (word_wrap pc))
        R15 (word_wrap (pc - 4 + offset)))
    | PcUnknown _ => None end end.

Lemma retirement_raw_contains occurrence aoperands coperands acurrent ccurrent instruction result :
  machine_registers_gamma aoperands coperands -> machine_registers_gamma acurrent ccurrent ->
  retirement_raw_abstract occurrence aoperands acurrent instruction = Some result ->
  exists actual, retirement_raw_concrete occurrence coperands ccurrent instruction = Some actual /\
    machine_registers_gamma result actual.
Proof.
  intros Hoperands Hcurrent; destruct instruction; cbn [retirement_raw_abstract retirement_raw_concrete].
  - now apply machine_numeric_instruction_contains.
  - destruct (occurrence_pc (Some occurrence)); [|discriminate].
    intro H; inversion H; subst. eexists; split; [reflexivity|].
    apply machine_register_write_contains; auto using machine_singleton_contains.
  - destruct (occurrence_pc (Some occurrence)); [|discriminate].
    intro H; inversion H; subst. eexists; split; [reflexivity|].
    apply machine_register_write_contains; [|apply machine_singleton_contains].
    apply machine_register_write_contains; auto using machine_singleton_contains.
Qed.

Definition retirement_singleton_target file : option Z :=
  let bounds := register_read file R15 in
  if machine_interval_valid bounds && Z.eqb (interval_lower bounds) (interval_upper bounds)
  then Some (word_unsigned (interval_lower bounds)) else None.
Definition retirement_sequential_target occurrence := match occurrence_pc (Some occurrence) with
| PcOperand pc => Some pc | PcUnknown _ => None end.
Definition retirement_target_abstract occurrence instruction file :=
  if retirement_writes_pc instruction then retirement_singleton_target file else retirement_sequential_target occurrence.
Definition retirement_target_concrete occurrence instruction file :=
  if retirement_writes_pc instruction then Some (word_unsigned (register_read file R15))
  else retirement_sequential_target occurrence.

Lemma retirement_singleton_target_contains abstract concrete target :
  machine_registers_gamma abstract concrete -> retirement_singleton_target abstract = Some target ->
  word_unsigned (register_read concrete R15) = target.
Proof.
  intros Hgamma; unfold retirement_singleton_target.
  destruct (_ && _) eqn:Hvalid; [|discriminate].
  apply andb_true_iff in Hvalid as [_ Heq]; apply Z.eqb_eq in Heq.
  intro H; inversion H; subst target.
  specialize (Hgamma (register_key R15)); unfold interval_gamma in Hgamma.
  assert (register_read concrete R15 = interval_lower (register_read abstract R15)) by
    (unfold register_read in *; lia).
  now rewrite H0.
Qed.
Lemma retirement_target_contains occurrence instruction abstract concrete target :
  machine_registers_gamma abstract concrete -> retirement_target_abstract occurrence instruction abstract = Some target ->
  retirement_target_concrete occurrence instruction concrete = Some target.
Proof.
  intros Hgamma; unfold retirement_target_abstract, retirement_target_concrete.
  destruct (retirement_writes_pc instruction); [|auto].
  intro Htarget; now rewrite (@retirement_singleton_target_contains _ _ _ Hgamma Htarget).
Qed.
Theorem retirement_target_word_range occurrence instruction file target :
  retirement_target_abstract occurrence instruction file = Some target -> 0 <= target < word_modulus.
Proof.
  unfold retirement_target_abstract; destruct (retirement_writes_pc instruction).
  - unfold retirement_singleton_target; destruct (_ && _); [|discriminate].
    intro H; inversion H; subst; apply word_unsigned_range.
  - unfold retirement_sequential_target; destruct (occurrence_pc (Some occurrence)) as [pc|] eqn:Hpc; [|discriminate].
    intro H; inversion H; subst; pose proof (occurrence_pc_word_range _ _ Hpc).
    unfold word_modulus; lia.
Qed.
Theorem retirement_non_pc_writer_uses_occurrence occurrence instruction file target :
  retirement_writes_pc instruction = false -> retirement_target_abstract occurrence instruction file = Some target ->
  target = occurrence_address occurrence + 4.
Proof.
  unfold retirement_target_abstract; intros Hwrites; rewrite Hwrites.
  unfold retirement_sequential_target; destruct (occurrence_pc (Some occurrence)) as [pc|] eqn:Hpc; [|discriminate].
  intro H; inversion H; subst. exact (proj1 (occurrence_pc_rule _ _ Hpc)).
Qed.

Record retirement_result (A : Type) := RetirementResult {
  retirement_registers : register_file A;
  retirement_next_pc : Z
}.
Arguments RetirementResult {A}.
Arguments retirement_registers {A}.
Arguments retirement_next_pc {A}.
Definition retirement_result_gamma (abstract : retirement_result signed_interval)
    (concrete : retirement_result Z) :=
  retirement_next_pc abstract = retirement_next_pc concrete /\
  machine_registers_gamma (retirement_registers abstract) (retirement_registers concrete).
Definition retirement_finish_abstract file target :=
  RetirementResult (register_write file R15 (machine_singleton target)) target.
Definition retirement_finish_concrete file target :=
  RetirementResult (register_write file R15 (word_wrap target)) target.

Lemma retirement_finish_contains abstract concrete target : machine_registers_gamma abstract concrete ->
  retirement_result_gamma (retirement_finish_abstract abstract target) (retirement_finish_concrete concrete target).
Proof.
  intro Hgamma; split; [reflexivity|]. apply machine_register_write_contains; auto using machine_singleton_contains.
Qed.
Definition retirement_continuation_matches target expected :=
  (0 <=? expected) && (expected <? word_modulus) && Z.eqb target expected.
Lemma retirement_continuation_matches_spec target expected :
  retirement_continuation_matches target expected = true <-> 0 <= expected < word_modulus /\ target = expected.
Proof. unfold retirement_continuation_matches; rewrite !andb_true_iff,Z.eqb_eq,Z.ltb_lt,Z.leb_le; tauto. Qed.

Definition retirement_execute_abstract image occurrence operands current expected :=
  match retirement_lookup image occurrence with
  | None => None
  | Some instruction => match retirement_raw_abstract occurrence operands current instruction with
    | None => None
    | Some file => match retirement_target_abstract occurrence instruction file with
      | None => None
      | Some target => if retirement_continuation_matches target expected
          then Some (retirement_finish_abstract file target) else None end end end.
Definition retirement_execute_concrete image occurrence operands current expected :=
  match retirement_lookup image occurrence with
  | None => None
  | Some instruction => match retirement_raw_concrete occurrence operands current instruction with
    | None => None
    | Some file => match retirement_target_concrete occurrence instruction file with
      | None => None
      | Some target => if retirement_continuation_matches target expected
          then Some (retirement_finish_concrete file target) else None end end end.

Theorem retirement_execution_contains image occurrence aoperands coperands acurrent ccurrent expected result :
  machine_registers_gamma aoperands coperands -> machine_registers_gamma acurrent ccurrent ->
  retirement_execute_abstract image occurrence aoperands acurrent expected = Some result ->
  exists actual, retirement_execute_concrete image occurrence coperands ccurrent expected = Some actual /\
    retirement_result_gamma result actual.
Proof.
  intros Hoperands Hcurrent; unfold retirement_execute_abstract, retirement_execute_concrete.
  destruct (retirement_lookup image occurrence) as [instruction|] eqn:Hlookup; [|discriminate].
  destruct (retirement_raw_abstract occurrence aoperands acurrent instruction) as [file|] eqn:Hraw; [|discriminate].
  destruct (retirement_target_abstract occurrence instruction file) as [target|] eqn:Htarget; [|discriminate].
  destruct (retirement_continuation_matches target expected) eqn:Hmatches; [|discriminate].
  intro H; inversion H; subst result.
  destruct (@retirement_raw_contains occurrence aoperands coperands acurrent ccurrent instruction file
    Hoperands Hcurrent Hraw) as [actual [Hactual Hgamma]].
  rewrite Hactual, (@retirement_target_contains _ _ _ _ _ Hgamma Htarget), Hmatches.
  eexists; split; [reflexivity|]. now apply retirement_finish_contains.
Qed.

Theorem retirement_checked_target image occurrence operands current expected result :
  retirement_execute_abstract image occurrence operands current expected = Some result ->
  retirement_next_pc result = expected /\ 0 <= expected < word_modulus /\
  register_read (retirement_registers result) R15 = machine_singleton expected.
Proof.
  unfold retirement_execute_abstract.
  destruct (retirement_lookup image occurrence); [|discriminate].
  destruct (retirement_raw_abstract occurrence operands current r); [|discriminate].
  destruct (retirement_target_abstract occurrence r r0) as [target|]; [|discriminate].
  destruct (retirement_continuation_matches target expected) eqn:Hmatches; [|discriminate].
  apply retirement_continuation_matches_spec in Hmatches as [Hrange Heq].
  intro H; inversion H; subst result target; split; [reflexivity|]. split; [exact Hrange|].
  apply register_write_same.
Qed.

(* The continuation can filter a calculated outcome, never supply a replacement
   destination or steer an otherwise different execution to acceptance. *)
Theorem retirement_expected_only_filters image occurrence operands current first second a b :
  retirement_execute_abstract image occurrence operands current first = Some a ->
  retirement_execute_abstract image occurrence operands current second = Some b -> a = b /\ first = second.
Proof.
  intros Ha Hb.
  pose proof (@retirement_checked_target _ _ _ _ _ _ Ha) as [Hfirst _].
  pose proof (@retirement_checked_target _ _ _ _ _ _ Hb) as [Hsecond _].
  assert (a = b) as Heq.
  { unfold retirement_execute_abstract in Ha,Hb.
    destruct (retirement_lookup image occurrence); [|discriminate].
    destruct (retirement_raw_abstract occurrence operands current r); [|discriminate].
    destruct (retirement_target_abstract occurrence r r0); [|discriminate].
    destruct (retirement_continuation_matches z first); [|discriminate].
    destruct (retirement_continuation_matches z second); congruence. }
  split; [exact Heq|subst b; congruence].
Qed.

Lemma retirement_raw_frame occurrence operands current instruction result key :
  retirement_raw_abstract occurrence operands current instruction = Some result ->
  ~ In key (map register_key (retirement_write_names instruction)) -> result key = current key.
Proof.
  destruct instruction; cbn [retirement_raw_abstract retirement_write_names map].
  - intros Hraw Houtside; eapply machine_numeric_instruction_frame; [exact Hraw|].
    unfold machine_write_keys,machine_register_keys; now rewrite nodup_In.
  - destruct (occurrence_pc (Some occurrence)); [|discriminate].
    intros H Houtside; inversion H; subst; unfold register_write.
    destruct (Nat.eqb key (register_key R15)) eqn:Heq; [apply Nat.eqb_eq in Heq; subst key; exfalso; apply Houtside; simpl; auto|reflexivity].
  - destruct (occurrence_pc (Some occurrence)); [|discriminate].
    intros H Houtside; inversion H; subst; unfold register_write.
    destruct (Nat.eqb key (register_key R15)) eqn:Hpc; [apply Nat.eqb_eq in Hpc; subst key; exfalso; apply Houtside; simpl; auto|].
    destruct (Nat.eqb key (register_key R14)) eqn:Hlr; [apply Nat.eqb_eq in Hlr; subst key; exfalso; apply Houtside; simpl; auto|reflexivity].
Qed.

Theorem retirement_architectural_frame image occurrence operands current expected result key :
  retirement_execute_abstract image occurrence operands current expected = Some result ->
  key <> register_key R15 ->
  (forall instruction, image (occurrence_address occurrence) = Some instruction ->
    ~ In key (map register_key (retirement_write_names instruction))) ->
  retirement_registers result key = current key.
Proof.
  unfold retirement_execute_abstract.
  destruct (retirement_lookup image occurrence) as [instruction|] eqn:Hlookup; [|discriminate].
  destruct (retirement_raw_abstract occurrence operands current instruction) as [file|] eqn:Hraw; [|discriminate].
  destruct (retirement_target_abstract occurrence instruction file) as [target|]; [|discriminate].
  destruct (retirement_continuation_matches target expected); [|discriminate].
  intros H Hnotpc Houtside; inversion H; subst result.
  cbn [retirement_finish_abstract retirement_registers]. unfold register_write.
  assert (Nat.eqb key (register_key R15) = false) as Hpc by (apply Nat.eqb_neq; exact Hnotpc).
  rewrite Hpc. eapply retirement_raw_frame; [exact Hraw|].
  apply Houtside. exact (proj1 (@retirement_lookup_from_image _ _ _ Hlookup)).
Qed.

Lemma retirement_unsigned_wrap x : word_unsigned (word_wrap x) = word_unsigned x.
Proof.
  rewrite word_wrap_bucket. unfold word_unsigned.
  rewrite Zminus_mod, Z.mul_mod by (unfold word_modulus; lia).
  rewrite Z.mod_same by (unfold word_modulus; lia).
  cbn [Z.mul]; rewrite Z.mod_0_l by (unfold word_modulus; lia).
  rewrite Z.sub_0_r,Z.mod_mod by (unfold word_modulus; lia). reflexivity.
Qed.
Theorem retirement_branch_target_from_occurrence occurrence operands current offset file :
  retirement_raw_concrete occurrence operands current (RetirementBranch offset) = Some file ->
  word_unsigned (register_read file R15) = word_unsigned (occurrence_address occurrence + offset).
Proof.
  cbn [retirement_raw_concrete]; destruct (occurrence_pc (Some occurrence)) as [pc|] eqn:Hpc; [|discriminate].
  intro H; inversion H; subst. rewrite register_write_same,retirement_unsigned_wrap.
  pose proof (proj1 (occurrence_pc_rule _ _ Hpc)); f_equal; lia.
Qed.
Theorem retirement_link_preserves_return_address occurrence operands current offset file :
  retirement_raw_concrete occurrence operands current (RetirementBranchLink offset) = Some file ->
  word_unsigned (register_read file LR) = occurrence_address occurrence + 4 /\
  word_unsigned (register_read file PC) = word_unsigned (occurrence_address occurrence + offset).
Proof.
  cbn [retirement_raw_concrete]; destruct (occurrence_pc (Some occurrence)) as [pc|] eqn:Hpc; [|discriminate].
  intro H; inversion H; subst.
  assert (Hdistinct : ~ register_equal R15 LR) by (unfold register_equal; discriminate).
  rewrite (register_write_distinct _ _ _ _ _ Hdistinct).
  rewrite (register_write_alias _ _ R14 LR _ ltac:(reflexivity)),
    (register_write_alias _ _ R15 PC _ ltac:(reflexivity)), !retirement_unsigned_wrap.
  pose proof (occurrence_pc_rule _ _ Hpc) as [Haddress _].
  pose proof (occurrence_pc_word_range _ _ Hpc) as Hrange.
  split.
  - unfold word_unsigned; rewrite Z.mod_small by (unfold word_modulus; lia); exact Haddress.
  - f_equal; lia.
Qed.

Print Assumptions retirement_execution_contains.
Print Assumptions retirement_checked_target.
Print Assumptions retirement_architectural_frame.
Print Assumptions retirement_link_preserves_return_address.
Print Assumptions retirement_expected_only_filters.
