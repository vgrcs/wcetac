From Stdlib Require Import Lists.List ZArith.
From WcetProof Require Import RegisterIdentity.
Import ListNotations.

Definition all_registers :=
  [R0; R1; R2; R3; R4; R5; R6; R7; R8; R9; R10; R11; R12; R13; R14; R15; CPSR; FP; IP; SP; LR; PC; SL].
Example register_equality_reflexive_exhaustive : forallb (fun r => register_eqb r r) all_registers = true.
Proof. vm_compute; reflexivity. Qed.
Example aliases_share_identity :
  map register_key [SL; FP; IP; SP; LR; PC] = map register_key [R10; R11; R12; R13; R14; R15].
Proof. reflexivity. Qed.
Example tags_preserved : map register_tag [CPSR; FP; IP; SP; LR; PC; SL] = [16; 17; 18; 19; 20; 21; 22].
Proof. reflexivity. Qed.
Example aliased_range : register_range_keys SL PC = Some [10; 11; 12; 13; 14; 15].
Proof. reflexivity. Qed.
Example cpsr_has_no_general_register_encoding : register_encoding CPSR = None.
Proof. reflexivity. Qed.
Example aliased_write : register_read (register_write (fun _ => 0%Z) SL 42%Z) R10 = 42%Z.
Proof. reflexivity. Qed.
Example stale_projection_removed : invalidate_projection R10 [(SL, 1%Z); (R10, 2%Z); (R9, 3%Z)] = [(R9, 3%Z)].
Proof. reflexivity. Qed.
Example pc_at_zero : occurrence_pc (Some (InstructionOccurrence 0 0)) = PcOperand 4.
Proof. reflexivity. Qed.
Example pc_missing : occurrence_pc None = PcUnknown MissingOccurrence.
Proof. reflexivity. Qed.
Example pc_unaligned : occurrence_pc (Some (InstructionOccurrence 0 2)) = PcUnknown UnsupportedOccurrenceAddress.
Proof. reflexivity. Qed.
Example pc_overflow : occurrence_pc (Some (InstructionOccurrence 0 4294967292)) = PcUnknown UnsupportedOccurrenceAddress.
Proof. reflexivity. Qed.
Example pc_last_supported : occurrence_pc (Some (InstructionOccurrence 0 4294967288)) = PcOperand 4294967292.
Proof. reflexivity. Qed.
Example pc_operand_ignores_retired_pc :
  match import_operands (fun z => z) (Some (InstructionOccurrence 7 0))
    (fun _ => 0%Z) (fun _ => 99%Z) [PC; R0] with
  | inr result => register_read result PC
  | inl _ => (-1)%Z
  end = 4%Z.
Proof. reflexivity. Qed.
Print Assumptions register_equal_canonical.
Print Assumptions imported_pc_from_occurrence.
