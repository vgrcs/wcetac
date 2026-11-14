(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions AssemblyValues
 AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues MachineRoundCore
 CollectingSlots CollectingFinite CollectingReification CollectingNormalized CfgLocalClosure CfgFreshness
 CfgCollectingTests CfgCheckedInvariant Invariant.
Import ListNotations.
Definition cfg_entry_file n := register_write (fun _=>0%Z) R0 n.
Definition cfg_entry_state n := OrderState (LoopState 0 (cfg_entry_file n) false) false false.
Definition cfg_entry_core n := machine_round_initial cfg_demo_model (cfg_entry_file n) 0.
Theorem cfg_demo_entry_contains n : (1 <= n <= 3)%Z ->
 cfg_normalized_gamma (cfg_local_entry cfg_demo) (cfg_entry_state n,cfg_entry_core n).
Proof.
 intro Hn.
 assert (Hr:machine_registers_gamma cfg_demo_registers (cfg_entry_file n)).
 { intro key. unfold cfg_demo_registers,cfg_entry_file,register_write.
   replace (register_key R0) with 0%nat by reflexivity. destruct (Nat.eqb key 0);
   unfold interval_gamma,word_minimum,word_maximum; simpl; lia. }
 split.
 - split.
   + unfold order_gamma,value_gamma,cfg_demo,cfg_demo_value,cfg_entry_state; simpl.
     split; [split; [reflexivity|split; [reflexivity|intros; apply Hr]]|split; reflexivity].
   + split.
     * change (collecting_core_gamma
       (collecting_finite_core_meaning (collecting_reify [0%Z;4%Z;8%Z] cfg_demo_core))
       (machine_round_initial cfg_demo_model (cfg_entry_file n) 0)).
       apply collecting_reify_contains. apply collecting_initial_cold_contains; exact Hr.
     * intros key Hkey; reflexivity.
 - apply cfg_initial_freshness.
Qed.
Theorem cfg_demo_checked_initial_coverage evidence n :
 cfg_local_check cfg_demo evidence=true -> (1 <= n <= 3)%Z ->
 cfg_checked_covered evidence (cfg_entry_state n,cfg_entry_core n).
Proof.
 intros Hcheck Hn. eapply cfg_checked_reachability; [exact Hcheck|].
 apply reachable_initial. now apply cfg_demo_entry_contains.
Qed.
