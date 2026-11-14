(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity Word32 CollectingFinite CollectingSlots
 MachineRoundCore MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition
 MachineRoundCoreTests CollectingNormalized.
Import ListNotations.
Definition normalized_test_finite := CollectingFiniteCore
 (repeat (SignedInterval 0 0) 16) 32
 (CollectingFiniteSlots (CollectingFiniteReusable RoundReady)
 (CollectingFiniteReusable RoundReady) (CollectingFiniteReusable RoundReady)) 0 0 [].
Example normalized_self_inclusion : positioned_annotation_leb
 (PositionedAnnotation 8 normalized_test_finite) (PositionedAnnotation 8 normalized_test_finite) = true.
Proof. vm_compute; reflexivity. Qed.
Example different_source_rejected : positioned_annotation_leb
 (PositionedAnnotation 8 normalized_test_finite) (PositionedAnnotation 9 normalized_test_finite) = false.
Proof. vm_compute; reflexivity. Qed.
Example source_independent_of_serial :
 round_result_map positioned_source_index (positioned_prepare round_test_model
 (PositionedRound 20 (round_rename_core (fun n=>n+100)%nat round_test_cold))) = RoundCoreSuccess 21%nat.
Proof. vm_compute; reflexivity. Qed.
Example occurrence_independent_of_source :
 round_result_map (fun state=>round_core_next_issue (positioned_core state))
 (positioned_prepare round_test_model
 (PositionedRound 20 (round_rename_core (fun n=>n+100)%nat round_test_cold))) = RoundCoreSuccess 101%nat.
Proof. vm_compute; reflexivity. Qed.
Example retirement_does_not_advance_source :
 positioned_source_index (positioned_publish (PositionedRound 20 round_test_cold)
 (MachineRoundPrepared round_test_cold round_test_cold None
 [RoundRetireObservation (InstructionOccurrence 99 0) 4 (fun _=>None)])) = 20%nat.
Proof. reflexivity. Qed.
