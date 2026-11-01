(* BSD-3-Clause; see formal/LICENSE.
   Concrete definitions correspond to Arm.RegisterName, normalized accesses
   in Arm.Register, and occurrencePc/decodeOperands in Analyzer.PipelineModel.
   Theorems concern these definitions, not a verified translation of Haskell
   or the still-uninstantiated assembly/CFG/pipeline checker. *)
From Stdlib Require Import Lists.List Arith ZArith Bool Lia.
Import ListNotations.

Inductive register_name :=
  | R0 | R1 | R2 | R3 | R4 | R5 | R6 | R7
  | R8 | R9 | R10 | R11 | R12 | R13 | R14 | R15
  | CPSR | FP | IP | SP | LR | PC | SL.

Definition register_tag (r : register_name) : nat :=
  match r with
  | R0 => 0 | R1 => 1 | R2 => 2 | R3 => 3 | R4 => 4 | R5 => 5
  | R6 => 6 | R7 => 7 | R8 => 8 | R9 => 9 | R10 => 10 | R11 => 11
  | R12 => 12 | R13 => 13 | R14 => 14 | R15 => 15 | CPSR => 16
  | FP => 17 | IP => 18 | SP => 19 | LR => 20 | PC => 21 | SL => 22
  end.

Definition canonical_register (r : register_name) : register_name :=
  match r with
  | SL => R10 | FP => R11 | IP => R12 | SP => R13 | LR => R14 | PC => R15
  | _ => r
  end.

Definition register_key r := register_tag (canonical_register r).
Definition register_equal r s : Prop := register_key r = register_key s.
Definition register_eqb r s : bool := Nat.eqb (register_key r) (register_key s).
Definition register_compare r s : comparison := Nat.compare (register_key r) (register_key s).
Definition register_le r s : Prop := (register_key r <= register_key s)%nat.

Theorem canonical_register_idempotent r :
  canonical_register (canonical_register r) = canonical_register r.
Proof. destruct r; reflexivity. Qed.
Theorem register_key_canonical r : register_key (canonical_register r) = register_key r.
Proof. unfold register_key; rewrite canonical_register_idempotent; reflexivity. Qed.
Theorem register_key_bound r : (register_key r <= 16)%nat.
Proof. destruct r; cbn; lia. Qed.
Theorem register_tag_injective r s : register_tag r = register_tag s -> r = s.
Proof. destruct r, s; cbn; congruence. Qed.
Theorem register_equal_canonical r s :
  register_equal r s <-> canonical_register r = canonical_register s.
Proof.
  unfold register_equal, register_key; split.
  - apply register_tag_injective.
  - intro H; rewrite H; reflexivity.
Qed.
Theorem register_eqb_spec r s : register_eqb r s = true <-> register_equal r s.
Proof. unfold register_eqb, register_equal; apply Nat.eqb_eq. Qed.
Theorem register_equal_reflexive r : register_equal r r.
Proof. reflexivity. Qed.
Theorem register_equal_symmetric r s : register_equal r s -> register_equal s r.
Proof. unfold register_equal; congruence. Qed.
Theorem register_equal_transitive r s t :
  register_equal r s -> register_equal s t -> register_equal r t.
Proof. unfold register_equal; congruence. Qed.
Theorem register_compare_equal r s : register_compare r s = Eq <-> register_equal r s.
Proof. unfold register_compare, register_equal; apply Nat.compare_eq_iff. Qed.
Theorem register_le_reflexive r : register_le r r.
Proof. unfold register_le; lia. Qed.
Theorem register_le_transitive r s t : register_le r s -> register_le s t -> register_le r t.
Proof. unfold register_le; lia. Qed.
Theorem register_le_antisymmetric r s : register_le r s -> register_le s r -> register_equal r s.
Proof. unfold register_le, register_equal; lia. Qed.
Theorem register_le_total r s : register_le r s \/ register_le s r.
Proof. unfold register_le; lia. Qed.
Theorem register_compare_canonical r s :
  register_compare (canonical_register r) (canonical_register s) = register_compare r s.
Proof. unfold register_compare; rewrite !register_key_canonical; reflexivity. Qed.

Definition register_encoding r : option nat :=
  if Nat.leb (register_key r) 15 then Some (register_key r) else None.
Theorem register_encoding_canonical r : register_encoding (canonical_register r) = register_encoding r.
Proof. unfold register_encoding; rewrite register_key_canonical; reflexivity. Qed.
Theorem register_encoding_range r code : register_encoding r = Some code -> (code <= 15)%nat.
Proof.
  unfold register_encoding; destruct (Nat.leb (register_key r) 15) eqn:H; [|discriminate].
  intro Hcode; inversion Hcode; now apply Nat.leb_le in H.
Qed.

(* The parser normalizes source range endpoints before enumeration. *)
Definition register_range_keys first last : option (list nat) :=
  if Nat.leb (register_key first) (register_key last)
  then Some (seq (register_key first) (S (register_key last - register_key first)))
  else None.
Theorem register_range_canonical first last :
  register_range_keys (canonical_register first) (canonical_register last) = register_range_keys first last.
Proof. unfold register_range_keys; rewrite !register_key_canonical; reflexivity. Qed.
Theorem register_range_no_alias_indices first last keys : register_range_keys first last = Some keys ->
  forall key, In key keys -> (key <= 16)%nat.
Proof.
  unfold register_range_keys; destruct (Nat.leb (register_key first) (register_key last)) eqn:H; [|discriminate].
  intros Heq key Hin; inversion Heq; subst keys.
  change (In key (seq (register_key first) (S (register_key last - register_key first)))) in Hin.
  apply in_seq in Hin.
  apply Nat.leb_le in H; pose proof (register_key_bound last); lia.
Qed.

(* Canonical keys describe both arrays and finite maps. Aliases are distinct
   wire constructors, but they are the SAME semantic location. *)
Definition register_file (A : Type) := nat -> A.
Definition register_read {A} (file : register_file A) r := file (register_key r).
Definition register_write {A} (file : register_file A) r value : register_file A :=
  fun key => if Nat.eqb key (register_key r) then value else file key.

Theorem register_read_canonical A (file : register_file A) r :
  register_read file (canonical_register r) = register_read file r.
Proof. unfold register_read; rewrite register_key_canonical; reflexivity. Qed.
Theorem register_alias_read A (file : register_file A) r s :
  register_equal r s -> register_read file r = register_read file s.
Proof. unfold register_equal, register_read; intros ->; reflexivity. Qed.
Theorem register_write_same A (file : register_file A) r value :
  register_read (register_write file r value) r = value.
Proof. unfold register_read, register_write; rewrite Nat.eqb_refl; reflexivity. Qed.
Theorem register_write_alias A (file : register_file A) r s value : register_equal r s ->
  register_read (register_write file r value) s = value.
Proof.
  unfold register_equal, register_read, register_write; intros <-.
  rewrite Nat.eqb_refl; reflexivity.
Qed.
Theorem register_write_distinct A (file : register_file A) r s value : ~ register_equal r s ->
  register_read (register_write file r value) s = register_read file s.
Proof.
  unfold register_equal, register_read, register_write; intro H.
  assert (Nat.eqb (register_key s) (register_key r) = false) as Hfalse by
    (apply Nat.eqb_neq; congruence).
  rewrite Hfalse; reflexivity.
Qed.

Definition register_hazard_bit (r : register_name) : Z := (27 - Z.of_nat (register_key r))%Z.
Theorem register_hazard_alias r s : register_equal r s -> register_hazard_bit r = register_hazard_bit s.
Proof. unfold register_equal, register_hazard_bit; intros ->; reflexivity. Qed.
Theorem register_hazard_range r : (11 <= register_hazard_bit r <= 27)%Z.
Proof. pose proof (register_key_bound r); unfold register_hazard_bit; lia. Qed.

Definition invalidate_projection {A} (written : register_name) (projection : list (register_name * A)) :=
  filter (fun binding => negb (register_eqb (fst binding) written)) projection.
Theorem invalidated_projection_no_alias A written (projection : list (register_name * A)) r value :
  In (r, value) (invalidate_projection written projection) -> ~ register_equal r written.
Proof.
  unfold invalidate_projection; rewrite filter_In; intros [_ Hkeep] Hequal; simpl in Hkeep.
  apply register_eqb_spec in Hequal; rewrite Hequal in Hkeep; discriminate.
Qed.

Inductive pc_operand_error := MissingOccurrence | UnsupportedOccurrenceAddress.
Inductive pc_operand_result := PcOperand (word : Z) | PcUnknown (reason : pc_operand_error).
Record instruction_occurrence := InstructionOccurrence { occurrence_number : nat; occurrence_address : Z }.

Definition occurrence_pc (occurrence : option instruction_occurrence) : pc_operand_result :=
  match occurrence with
  | None => PcUnknown MissingOccurrence
  | Some o =>
      let address := occurrence_address o in
      if Z.leb 0 address && Z.leb address 4294967291 && Z.eqb (address mod 4) 0
      then PcOperand (address + 4)
      else PcUnknown UnsupportedOccurrenceAddress
  end.

Theorem occurrence_pc_rule o word : occurrence_pc (Some o) = PcOperand word ->
  word = (occurrence_address o + 4)%Z /\
  (0 <= occurrence_address o <= 4294967291)%Z /\ (occurrence_address o mod 4 = 0)%Z.
Proof.
  unfold occurrence_pc; destruct (_ && _ && _) eqn:Hguard; [|discriminate].
  intro H; inversion H; subst.
  repeat rewrite andb_true_iff in Hguard; destruct Hguard as [[Hlo Hhi] Halign].
  apply Z.leb_le in Hlo; apply Z.leb_le in Hhi; apply Z.eqb_eq in Halign; auto.
Qed.
Theorem occurrence_pc_supported o :
  (0 <= occurrence_address o <= 4294967291)%Z -> (occurrence_address o mod 4 = 0)%Z ->
  occurrence_pc (Some o) = PcOperand (occurrence_address o + 4).
Proof.
  intros [Hlo Hhi] Halign; unfold occurrence_pc.
  assert (Z.leb 0 (occurrence_address o) = true) as H1 by (apply Z.leb_le; exact Hlo).
  assert (Z.leb (occurrence_address o) 4294967291 = true) as H2 by (apply Z.leb_le; exact Hhi).
  assert (Z.eqb (occurrence_address o mod 4) 0 = true) as H3 by (apply Z.eqb_eq; exact Halign).
  rewrite H1, H2, H3; reflexivity.
Qed.
Theorem occurrence_pc_word_range o word : occurrence_pc (Some o) = PcOperand word ->
  (0 <= word <= 4294967295)%Z.
Proof. intro H; destruct (occurrence_pc_rule _ _ H) as [-> [[Hlo Hhi] _]]; lia. Qed.
Theorem occurrence_pc_ignores_number number number' address :
  occurrence_pc (Some (InstructionOccurrence number address)) =
  occurrence_pc (Some (InstructionOccurrence number' address)).
Proof. reflexivity. Qed.

Definition import_one_operand {A} (file : register_file A) (stub : register_file A) name :=
  if register_eqb name R15 then stub else register_write stub name (register_read file name).
Definition import_operands {A} (pc_value : Z -> A) (occurrence : option instruction_occurrence)
    (file stub : register_file A) (names : list register_name) :
    pc_operand_error + register_file A :=
  match occurrence_pc occurrence with
  | PcUnknown reason => inl reason
  | PcOperand pc => inr (register_write (fold_left (import_one_operand file) names stub) R15 (pc_value pc))
  end.

Theorem imported_pc_from_occurrence A pc_value occurrence (file stub : register_file A) names result :
  import_operands pc_value occurrence file stub names = inr result ->
  exists pc, occurrence_pc occurrence = PcOperand pc /\ register_read result PC = pc_value pc.
Proof.
  unfold import_operands; destruct (occurrence_pc occurrence) as [pc|reason] eqn:Hpc; [|discriminate].
  intros H; inversion H; subst result; exists pc; split; [reflexivity|].
  apply register_write_alias; reflexivity.
Qed.

Theorem missing_occurrence_is_unknown A pc_value (file stub : register_file A) names :
  import_operands pc_value None file stub names = inl MissingOccurrence.
Proof. reflexivity. Qed.
