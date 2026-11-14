(* SPDX-License-Identifier: BSD-3-Clause
   Data-only fixture builders, untrusted just like serialized certificates. *)
From Stdlib Require Import List ZArith QArith.
From WcetProof Require Import AssemblyValues AssemblyOrderValues AssemblyOrderTests
 CollectingFinite LocalMachineProgram CfgInputAdmissionTests CfgProgressAccountingTests
 CfgFiniteCertificate RegisterIdentity.
Import ListNotations.
Definition cfg_fixture_finite_value value := CfgFiniteValue
 (value_pc (order_value_core value))
 (map (value_registers (order_value_core value)) (seq 0 16))
 (value_zero (order_value_core value)) (order_value_signed value) (order_value_unsigned value).
Definition cfg_up_finite_input := CfgFiniteInput cfg_input_up_code
 (LocalMachineParameters 3 (3#2)) 12
 (CfgFiniteValue 0 cfg_input_up_registers false (Some false) (Some false)).
Definition cfg_make_up_finite_certificate entry annotations coverage dimensions projection graph witness :=
 CfgFiniteCertificate entry annotations coverage dimensions projection
 (cfg_fixture_finite_value (order_test_initial 0 0))
 (map cfg_fixture_finite_value order_up_rows) 0%nat
 [[Some 1%nat];[Some 3%nat;Some 2%nat];[Some 0%nat];[Some 4%nat];[]] [0%Z] [(R0,(-1)%Z)] order_up_offsets
 5 cfg_up_progress_ranks 2 graph witness.
Example cfg_fixture_finite_registers_shape :
 cfg_finite_value_admitted (cfg_fixture_finite_value (order_test_initial 0 0))=true.
Proof. vm_compute; reflexivity. Qed.
Definition cfg_fixture_value_refs : list (list (option nat)) :=
 [[Some 1%nat];[Some 3%nat;Some 2%nat];[Some 0%nat];[Some 4%nat];[]].
From WcetProof Require Import AssemblyOrderIndexed AssemblyOrderIndexedTotal.
Example cfg_indexed_value_closure :
 order_indexed_check order_up_program 12 (order_test_initial 0 0) order_up_rows 0 cfg_fixture_value_refs=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_indexed_total_valid :
 order_indexed_total_check order_up_program 12 (order_test_initial 0 0) order_up_rows 0 cfg_fixture_value_refs
 [0%Z] [(R0,(-1)%Z)] order_up_offsets 5 cfg_up_progress_ranks 2=true.
Proof. vm_compute; reflexivity. Qed.
Example cfg_indexed_missing_value_successor_rejected :
 order_indexed_check order_up_program 12 (order_test_initial 0 0) order_up_rows 0
 [[Some 1%nat];[Some 2%nat];[Some 0%nat];[Some 4%nat];[]]=false.
Proof. vm_compute; reflexivity. Qed.
Example cfg_indexed_wrong_value_successor_rejected :
 order_indexed_check order_up_program 12 (order_test_initial 0 0) order_up_rows 0
 [[Some 1%nat];[Some 2%nat;Some 3%nat];[Some 0%nat];[Some 4%nat];[]]=false.
Proof. vm_compute; reflexivity. Qed.
