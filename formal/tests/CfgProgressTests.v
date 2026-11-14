(* SPDX-License-Identifier: BSD-3-Clause
   Representation admission and successful abstract closure do not establish
   concrete progress. This witness is NOT claimed reachable from initialization. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions AssemblyValues
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues MachineRoundCore
 MachineRoundCoreTests CollectingSlots CollectingFinite CollectingReification
 CollectingNormalized CfgRound CfgFreshness CfgLocalClosure CfgCheckedInvariant
 CfgCountdownTests CfgCollectingTests Invariant.
Import ListNotations.
Open Scope Z_scope.
Definition cfg_bad_buffer_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 countdown_file [(R0,99)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.
Definition cfg_bad_buffer_abstract := CollectingCore cfg_demo_registers 4
 (CollectingSlots (CollectingActive (CollectingTask (InstructionOccurrence 0 0) 4 RoundMEM
 cfg_demo_registers [(R0,SignedInterval 99 99)] (fun _=>None)))
 (CollectingReusable RoundReady) (CollectingReusable RoundReady)) 1 7 (fun _=>None).
Definition cfg_bad_buffer_annotation : cfg_annotation :=
 (cfg_demo_value,collecting_reify [0;4;8] (collecting_normalize_names cfg_bad_buffer_abstract)).
Lemma cfg_bad_buffer_registers : machine_registers_gamma cfg_demo_registers countdown_file.
Proof.
 intro key. unfold cfg_demo_registers,countdown_file,register_write,round_test_zero.
 replace (register_key R0) with 0%nat by reflexivity.
 destruct (Nat.eqb key 0); unfold interval_gamma,word_minimum,word_maximum; simpl; lia.
Qed.
Lemma cfg_bad_buffer_contained : collecting_core_gamma cfg_bad_buffer_abstract cfg_bad_buffer_core.
Proof.
 constructor; try reflexivity.
 - exact cfg_bad_buffer_registers.
 - constructor; try constructor. constructor; try reflexivity.
   + exact cfg_bad_buffer_registers.
   + repeat constructor; unfold interval_gamma,word_minimum,word_maximum; simpl; lia.
   + intros address age value H; discriminate.
 - intros address age value H; discriminate.
Qed.
Example cfg_bad_buffer_is_represented :
 cfg_normalized_gamma cfg_bad_buffer_annotation (countdown_state,cfg_bad_buffer_core).
Proof.
 split.
 - split.
   + unfold order_gamma,value_gamma,countdown_state,cfg_bad_buffer_annotation,cfg_demo_value; simpl.
     split; [split; [reflexivity|split; [reflexivity|intros; apply cfg_bad_buffer_registers]]|split; reflexivity].
   + split.
     * apply collecting_reify_contains. apply collecting_normalize_contains.
       exact cfg_bad_buffer_contained.
     * intros key Hkey; reflexivity.
 - repeat constructor; unfold cfg_slot_below; simpl; lia.
Qed.
Example cfg_bad_buffer_representation_admitted :
 annotation_admitted (cfg_local_interface cfg_demo) cfg_bad_buffer_annotation=true.
Proof. vm_compute. reflexivity. Qed.
Example cfg_bad_buffer_nonterminal :
 cfg_concrete_terminal cfg_demo (countdown_state,cfg_bad_buffer_core)=false.
Proof. reflexivity. Qed.
Example cfg_bad_buffer_abstract_advances :
 option_map (@length (option cfg_annotation))
 (cfg_local_successors cfg_demo cfg_bad_buffer_annotation)=Some 2%nat.
Proof. vm_compute. reflexivity. Qed.
Example cfg_bad_buffer_concrete_cannot_advance :
 cfg_prepare countdown_program cfg_demo_model countdown_state cfg_bad_buffer_core=
 RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute. reflexivity. Qed.
From WcetProof Require Import CfgBufferedEffects ComparisonRound.
Example cfg_bad_buffer_violates_execution_invariant :
 ~ cfg_numeric_buffers (comparison_round_model countdown_program cfg_demo_model) cfg_bad_buffer_core.
Proof.
 intro H. inversion H as [|? ? Hslot Hrest].
 specialize (Hslot (MachineBinary MachineSub R0 R0 (MachineConstant 1)) eq_refl eq_refl).
 vm_compute in Hslot. discriminate.
Qed.
Example cfg_countdown_initial_buffers_valid :
 cfg_numeric_buffers (comparison_round_model countdown_program cfg_demo_model) countdown_core.
Proof. apply cfg_initial_numeric_buffers. Qed.
(* Correct evaluation alone does not establish operand provenance. *)
Definition cfg_stale_operand_core := round_test_core countdown_file (MachineRoundSlots
 (RoundActive (round_test_task RoundMEM 0 0 (register_write round_test_zero R0 100) [(R0,99)]))
 (RoundReusable RoundReady) (RoundReusable RoundReady)) 1 4.
Example cfg_stale_operand_has_correct_buffer :
 cfg_numeric_buffers (comparison_round_model countdown_program cfg_demo_model) cfg_stale_operand_core.
Proof.
 constructor.
 - intros instruction _ Hi. vm_compute in Hi. inversion Hi; subst. reflexivity.
 - repeat constructor.
Qed.
Example cfg_stale_operand_still_cannot_retire :
 cfg_prepare countdown_program cfg_demo_model countdown_state cfg_stale_operand_core=
 RoundCoreUnknown RoundInvalidTask.
Proof. vm_compute. reflexivity. Qed.
