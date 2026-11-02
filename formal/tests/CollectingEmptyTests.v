(* SPDX-License-Identifier: BSD-3-Clause. Empty-source acceptance witnesses. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineProgram
  LocalMachineProgram CollectingInvariant Count Flow CollectingCertificate
  CollectingFiniteCertificate CollectingEmpty.
Import ListNotations.
Local Open Scope Q_scope.

Definition ce_program := MachineProgram 0 [].
Definition ce_parameters := LocalMachineParameters 4 (3#2).
Definition ce_registers := repeat (SignedInterval (-10) 10) 16.
Example ce_empty_admitted :
  collecting_check_empty ce_program ce_parameters ce_registers collecting_empty_certificate =
    CollectingAccepted 0.
Proof. vm_compute; reflexivity. Qed.

Definition ce_malformed_certificates := [
  CollectingFiniteCertificate 1 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [collecting_initial_annotation ce_program ce_registers] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [[]] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [[]] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 1 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 1 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [0%nat] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] [CountEdge 0 0 None]) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [[]] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] [0%Z]) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 1 0 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 1 0 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 1 []) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 [FlowEdge 0 0 0 0]) (FlowWitness [] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [0%nat] [] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [0] [] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [0] [] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [0] [] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [0] 0) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 1) [];
  CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] []) (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] 0) [0%nat]].
Example ce_every_empty_field_is_checked :
  forallb (fun certificate =>
    match collecting_check_empty ce_program ce_parameters ce_registers certificate with
    | CollectingInvalidEvidence => true | _ => false end) ce_malformed_certificates = true.
Proof. vm_compute; reflexivity. Qed.
Example ce_twenty_one_shape_mutations : List.length ce_malformed_certificates = 21%nat.
Proof. reflexivity. Qed.

Example ce_fractional_zero_claim_admitted :
  collecting_check_empty ce_program ce_parameters ce_registers
    (CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] [])
      (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] (0#7)) []) =
    CollectingAccepted 0.
Proof. vm_compute; reflexivity. Qed.
Example ce_negative_claim_invalid :
  collecting_check_empty ce_program ce_parameters ce_registers
    (CollectingFiniteCertificate 0 [] [] [] (CountGraph 0 0 [] []) (CountWitness [] [])
      (FlowGraph 0 0 0 []) (FlowWitness [] [] [] [] [] (-1)) []) =
    CollectingInvalidEvidence.
Proof. vm_compute; reflexivity. Qed.
Example ce_nonempty_source_unsupported :
  collecting_check_empty (MachineProgram 0 [MachineMove R0 (MachineConstant 7)])
    ce_parameters ce_registers collecting_empty_certificate = CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.
Example ce_nonzero_aligned_entry_admitted :
  collecting_check_empty (MachineProgram 4 []) ce_parameters ce_registers collecting_empty_certificate =
    CollectingAccepted 0.
Proof. vm_compute; reflexivity. Qed.
Example ce_misaligned_entry_not_admitted :
  collecting_check_empty (MachineProgram 2 []) ce_parameters ce_registers collecting_empty_certificate =
    CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.
Example ce_invalid_interval_not_admitted :
  collecting_check_empty ce_program ce_parameters (repeat (SignedInterval 10 (-10)) 16)
    collecting_empty_certificate = CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.
Example ce_negative_delay_not_admitted :
  collecting_check_empty ce_program (LocalMachineParameters 4 (-1)) ce_registers
    collecting_empty_certificate = CollectingUnknown.
Proof. vm_compute; reflexivity. Qed.
Example ce_no_capacity_or_delay_needed :
  collecting_check_empty ce_program (LocalMachineParameters 0 0) ce_registers
    collecting_empty_certificate = CollectingAccepted 0.
Proof. vm_compute; reflexivity. Qed.
Example ce_all_initial_values_have_no_step before label after :
  collecting_initial_states ce_program ce_parameters ce_registers before ->
  ~ local_machine_step ce_program ce_parameters before label after.
Proof. eapply collecting_empty_initial_no_step; reflexivity. Qed.
Example ce_arbitrary_empty_execution_is_reflexive before labels after :
  collecting_initial_states ce_program ce_parameters ce_registers before ->
  local_machine_path ce_program ce_parameters before labels after ->
  labels = [] /\ after = before.
Proof. eapply collecting_empty_initial_path; reflexivity. Qed.

