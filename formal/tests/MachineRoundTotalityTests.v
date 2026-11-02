(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Total preparation is conditional on current admission and supported fetch;
   it is not source termination or closure of the supported address range. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  LRSemantics MachineRoundCore MachineRoundTotality.
Import ListNotations.
Local Open Scope Z_scope.

Definition mrt_file : register_file Z := fun _ => 0.
Definition mrt_numeric := MachineMove R0 (MachineRegister PC).
Definition mrt_image address :=
  if (Z.eqb address 0 || Z.eqb address 4 || Z.eqb address 8)%bool
  then Some (RetirementNumeric mrt_numeric) else None.
Definition mrt_model := MachineRoundModel mrt_image 4 1%Q 1%Q 1%Q.
Definition mrt_task serial address phase := MachineRoundTask
  (InstructionOccurrence serial address) (address+4) phase mrt_file
  [(R0,address+4)] (fun _ => None).
Definition mrt_full := MachineRoundCore mrt_file 4294967292
  (MachineRoundSlots
    (RoundActive (mrt_task 0 0 RoundDI))
    (RoundActive (mrt_task 1 4 RoundDI))
    (RoundActive (mrt_task 2 8 RoundDI)))
  3 0 (fun _ => None) (lr_service_initial 1).
Definition mrt_permuted := MachineRoundCore mrt_file 12
  (MachineRoundSlots
    (RoundActive (mrt_task 2 8 RoundEX))
    (RoundActive (mrt_task 1 4 RoundDI))
    (RoundActive (mrt_task 0 0 RoundMEM)))
  3 0 (fun _ => None) (lr_service_initial 1).

Example mrt_evaluation_total_for_arbitrary_file file :
  exists results, machine_eval_concrete (Some (InstructionOccurrence 17 0)) file
    (MachineMultiplyLong SL FP IP SP) = Some results.
Proof. eapply machine_round_evaluation_total with (pc:=4); reflexivity. Qed.

Example mrt_valid_pc_alias_has_total_evaluation file :
  exists results, machine_eval_concrete (Some (InstructionOccurrence 29 4294967288))
    file mrt_numeric = Some results.
Proof. eapply machine_round_evaluation_total with (pc:=4294967292); reflexivity. Qed.

Example mrt_invalid_pc_operand_is_not_total :
  machine_numeric_admitted mrt_numeric = true /\
  machine_eval_concrete (Some (InstructionOccurrence 29 4294967292))
    mrt_file mrt_numeric = None.
Proof. split; reflexivity. Qed.

Example mrt_cpsr_is_outside_numeric_admission :
  machine_numeric_admitted (MachineMove R0 (MachineRegister CPSR)) = false /\
  machine_eval_concrete (Some (InstructionOccurrence 0 0)) mrt_file
    (MachineMove R0 (MachineRegister CPSR)) = None.
Proof. split; reflexivity. Qed.

Example mrt_full_core_admitted : machine_round_core_admitted mrt_model mrt_full = true.
Proof. vm_compute; reflexivity. Qed.

Example mrt_no_reuse_needs_no_fetch_premise :
  exists prepared, machine_prepare_round mrt_model mrt_full = RoundCoreSuccess prepared.
Proof.
  apply machine_prepare_round_total_when_reusable.
  - vm_compute; reflexivity.
  - exact mrt_full_core_admitted.
  - intros Hreuse. exfalso; apply Hreuse; reflexivity.
Qed.

Example mrt_invalid_fetch_with_reuse_remains_unknown :
  machine_round_core_admitted mrt_model
    (machine_round_initial mrt_model mrt_file 4294967292) = true /\
  machine_prepare_round mrt_model (machine_round_initial mrt_model mrt_file 4294967292) =
    RoundCoreUnknown RoundUnsupportedAddress.
Proof. vm_compute; split; reflexivity. Qed.

Example mrt_empty_supported_fetch_prepares :
  exists prepared, machine_prepare_round mrt_model
    (machine_round_initial mrt_model mrt_file 12) = RoundCoreSuccess prepared.
Proof.
  apply machine_prepare_round_total.
  - vm_compute; reflexivity.
  - vm_compute; reflexivity.
  - exists 16; reflexivity.
  - left; reflexivity.
Qed.

Example mrt_permuted_stages_admitted :
  machine_round_core_admitted mrt_model mrt_permuted = true.
Proof. vm_compute; reflexivity. Qed.

Example mrt_permuted_stages_prepare :
  exists prepared, machine_prepare_round mrt_model mrt_permuted = RoundCoreSuccess prepared.
Proof.
  apply machine_prepare_round_total.
  - vm_compute; reflexivity.
  - exact mrt_permuted_stages_admitted.
  - exists 16; reflexivity.
  - left; reflexivity.
Qed.

Definition mrt_two_mem := MachineRoundCore mrt_file 12
  (MachineRoundSlots
    (RoundActive (mrt_task 0 0 RoundMEM))
    (RoundActive (mrt_task 1 4 RoundMEM))
    (RoundReusable RoundReady))
  2 0 (fun _ => None) (lr_service_initial 1).

Example mrt_simultaneous_retirement_is_not_admitted :
  machine_round_core_admitted mrt_model mrt_two_mem = false /\
  machine_prepare_round mrt_model mrt_two_mem = RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute; split; reflexivity. Qed.

Definition mrt_control_model := MachineRoundModel
  (fun _ => Some (RetirementBranch 0)) 4 1%Q 1%Q 1%Q.

Example mrt_control_instruction_is_not_ordinary_fetch :
  machine_prepare_round mrt_control_model
    (machine_round_initial mrt_control_model mrt_file 0) =
      RoundCoreUnknown RoundUnsupportedInstruction.
Proof. vm_compute; reflexivity. Qed.

Print Assumptions mrt_no_reuse_needs_no_fetch_premise.
Print Assumptions mrt_permuted_stages_prepare.
