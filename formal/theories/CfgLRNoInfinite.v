(* SPDX-License-Identifier: BSD-3-Clause
   Checked source counts exclude infinite sequences of executable LR rounds.
   This does not by itself exclude finite nonterminal deadlocks. *)
From Stdlib Require Import List QArith Lia Relation_Operators.
From WcetProof Require Import AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues
 AssemblyOrderTermination MachineRoundCore CfgRound CfgFreshness CfgRoundCapacity
 CfgLocalClosure AssemblyMemoryCFG AssemblyMemoryProgress MemoryPipelineRound
 MemoryPipelineOperands MemoryPipelineClosure
 CfgLRFlow CfgLRCountProjection MachineLRInfinite LRSemantics.
Import ListNotations.
Theorem cfg_lr_no_infinite p theta rho model file entry zero signed unsigned
 initial rows sites terms offsets upper ranks cap states services :
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst (states 0%nat)) ->
 clos_refl_trans _ (cfg_successful_step (cfg_local_program p) (cfg_local_model p))
 (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) (states 0%nat) ->
 ~ machine_lr_infinite_execution
 (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 (fun state=>cfg_local_program p (order_pc state)<>None) theta rho states services.
Proof.
 intros Hcount Hg Hprefix Hinf.
 destruct (machine_lr_infinite_prefix _ _ _ _ _ _ Hinf
 (S(cfg_total_round_capacity upper cap))) as [labels [events [Htrace Hlength]]].
 assert (Hbound:(length labels<=cfg_total_round_capacity upper cap)%nat).
 { eapply cfg_lr_checked_round_capacity; eauto. }
 lia.
Qed.
Theorem memory_lr_no_infinite p theta rho model file entry zero signed unsigned memory
 evidence sites terms offsets upper ranks cap states services :
 memory_total_check (memory_local_program p) evidence sites terms offsets upper ranks cap=true ->
 memory_cfg_gamma (memory_cfg_entry (memory_local_program p)) (fst (states 0%nat)) ->
 clos_refl_trans _ (memory_successful_step (memory_local_program p) (memory_local_model p))
 ((OrderState (LoopState entry file zero) signed unsigned,memory),machine_round_initial model file entry) (states 0%nat) ->
 ~ machine_lr_infinite_execution
 (memory_pipeline_prepare (memory_local_program p) (memory_local_model p))
 (fun state=>memory_cfg_image (memory_local_program p) (order_pc (fst state))<>None) theta rho states services.
Proof.
 intros Hcount Hg Hprefix Hinf.
 destruct (machine_lr_infinite_prefix _ _ _ _ _ _ Hinf
 (S(cfg_total_round_capacity upper cap))) as [labels [events [Htrace Hlength]]].
 assert (Hbound:(length labels<=cfg_total_round_capacity upper cap)%nat).
 { eapply memory_lr_checked_round_capacity; eauto. }
 lia.
Qed.
