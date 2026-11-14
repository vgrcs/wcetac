(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 WordMemory WordMemoryValues WordMemoryFinite WordMemoryAddress
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues AssemblyWordMemory.
Import ListNotations.
Open Scope Z_scope.
Definition word_test_cells := [InitializedWord (SignedInterval 9 9);UninitializedWord].
Definition word_test_initial := OrderValue (ValueState 0 (fun _=>SignedInterval 0 0) false) (Some false) (Some false).
Definition word_test_load := WordMemoryInstruction R0 0 (WordLoad R1).
Definition word_test_store := WordMemoryInstruction R0 4 (WordStore R1).
Example checked_load_value :
 option_map (fun result=>register_read (value_registers (order_value_core (fst result))) R1)
 (word_memory_value_next 8 word_test_load word_test_initial word_test_cells)=Some(SignedInterval 9 9).
Proof. reflexivity. Qed.
Example checked_store_value :
 option_map snd (word_memory_value_next 8 word_test_store word_test_initial word_test_cells)=
 Some [InitializedWord(SignedInterval 9 9);InitializedWord(SignedInterval 0 0)].
Proof. reflexivity. Qed.
Example load_uninitialized_live :
 option_map (fun result=>register_read (value_registers (order_value_core (fst result))) R1)
 (word_memory_value_next 8 (WordMemoryInstruction R0 4 (WordLoad R1)) word_test_initial word_test_cells)=
 Some(SignedInterval word_minimum word_maximum).
Proof. reflexivity. Qed.
Example address_wraps_before_range_check :
 word_memory_addresses word_test_cells 8 (SignedInterval (-4) (-4)) 4=Some [0%nat].
Proof. reflexivity. Qed.
Example unaligned_range_not_filtered :
 word_memory_addresses word_test_cells 8 (SignedInterval 0 4) 0=None.
Proof. reflexivity. Qed.
Example budget_exhaustion_not_empty_execution :
 word_memory_addresses word_test_cells 0 (SignedInterval 0 0) 0=None.
Proof. reflexivity. Qed.
Example out_of_bounds_not_uninitialized_load :
 finite_memory_load word_test_cells [2%nat]=None.
Proof. reflexivity. Qed.
Example out_of_bounds_store_not_ignored :
 finite_memory_store word_test_cells [0%nat;2%nat] (InitializedWord(SignedInterval 5 5))=None.
Proof. reflexivity. Qed.
Example weak_store_preserves_other_values :
 finite_memory_store word_test_cells [0%nat;1%nat] (InitializedWord(SignedInterval 5 5))=
 Some[InitializedWord(SignedInterval 5 9);full_word_cell].
Proof. reflexivity. Qed.
Example self_alias_load_reads_old_base :
 option_map (fun result=>register_read (value_registers (order_value_core (fst result))) R0)
 (word_memory_value_next 8 (WordMemoryInstruction R0 0 (WordLoad R0)) word_test_initial word_test_cells)=Some(SignedInterval 9 9).
Proof. reflexivity. Qed.
Example pc_load_not_admitted :
 word_memory_value_next 8 (WordMemoryInstruction R0 0 (WordLoad PC)) word_test_initial word_test_cells=None.
Proof. reflexivity. Qed.
