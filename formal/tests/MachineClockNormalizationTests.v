(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import List QArith ZArith.
From WcetProof Require Import LRService LRSemantics LRNormalization
  MachineRoundCore MachineProgram MachineClockNormalization.
Import ListNotations.
Local Open Scope Q_scope.

Definition normalization_test_program := MachineProgram 16%Z [].
Definition normalization_test_model := MachineRoundModel (fun _ => None) 2 1 (1#2) 1.
Definition normalization_test_core :=
  machine_round_set_service (machine_round_initial normalization_test_model (fun _ => 0%Z) 16%Z)
    {| lr_service_clock := 10;
       lr_service_block := {| lr_busy_base := 3; lr_busy_work := 4 |} |}.

Example normalized_core_retains_declared_exit :
  machine_program_terminal normalization_test_program (machine_clock_normalize 10 normalization_test_core) = true.
Proof. reflexivity. Qed.
Example normalized_core_keeps_program_address :
  round_core_fetch_pc (machine_clock_normalize 10 normalization_test_core) = 16%Z.
Proof. reflexivity. Qed.
Example normalized_core_keeps_nonempty_service :
  lr_service_clock (round_core_service (machine_clock_normalize 10 normalization_test_core)) == 0 /\
  lr_service_envelope 1 (1#2)
    (round_core_service (machine_clock_normalize 10 normalization_test_core)) == 2.
Proof. split; reflexivity. Qed.
Example normalized_core_preserves_admission :
  machine_round_core_admitted normalization_test_model
    (machine_clock_normalize 10 normalization_test_core) = true.
Proof. reflexivity. Qed.
Example future_origin_requires_admission_check :
  machine_round_core_admitted normalization_test_model
    (machine_clock_normalize 11 normalization_test_core) = false.
Proof. reflexivity. Qed.
