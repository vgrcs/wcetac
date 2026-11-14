(* SPDX-License-Identifier: BSD-3-Clause
   Existing calculated value/guard semantics at a saved branch occurrence.
   These are decode observations, not architectural retirement or pipeline
   rounds. No draining, traversal bound or new abstract domain is introduced. *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics
 AssemblyOrderValues MachineRoundCore BranchControlEffects BranchFlagDependencies
 MachineComparisonCommit.
Import ListNotations.
Set Implicit Arguments.
Definition branch_value_capture occurrence a :=
 OrderValue (order_relocate (order_value_core a) (occurrence_address occurrence))
 (order_value_signed a) (order_value_unsigned a).
Definition branch_value_targets program occurrence a :=
 order_successors program (branch_value_capture occurrence a).

Theorem branch_value_capture_contains occurrence a state :
 order_gamma a state ->
 order_gamma (branch_value_capture occurrence a) (branch_capture occurrence state).
Proof.
 intros [[Hpc [Hz Hr]] [Hs Hu]].
 unfold order_gamma,value_gamma,branch_value_capture,branch_capture,order_relocate.
 simpl. split; [split; [reflexivity|split; assumption]|auto].
Qed.

Theorem branch_value_targets_contains program occurrence a state captured next outputs :
 order_gamma a state ->
 branch_value_targets program occurrence a = Some outputs ->
 branch_decode_effect program occurrence state = Some (captured,next) ->
 exists output, In output outputs /\ order_gamma output next.
Proof.
 intros Hgamma Houtputs Heffect.
 destruct (branch_decode_effect_sound program occurrence state Heffect)
 as [Hcapture [_ [Hstep _]]]. subst captured.
 eapply (order_successors_sound program (branch_value_capture occurrence a)
 (branch_capture occurrence state) next outputs);
 [apply branch_value_capture_contains; exact Hgamma|exact Houtputs|exact Hstep].
Qed.

Theorem machine_branch_decode_values_contains program a state core index captured next task outputs :
 order_gamma a state ->
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) ->
 machine_branch_decode_slot program state core index = Some (BranchDecoded captured next) ->
 branch_value_targets program (round_core_task_occurrence task) a = Some outputs ->
 exists output, In output outputs /\ order_gamma output next.
Proof.
 intros Hgamma Hslot Hdecode Houtputs.
 destruct (machine_branch_decode_slot_checked program state core index Hdecode)
 as [decoded [Hdecoded [_ [_ Heffect]]]].
 rewrite Hslot in Hdecoded. inversion Hdecoded; subst decoded.
 eapply branch_value_targets_contains; eauto.
Qed.
