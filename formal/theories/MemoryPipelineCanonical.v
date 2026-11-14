(* SPDX-License-Identifier: BSD-3-Clause
   Canonical successor coordinates, derived from transition equivariance. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineRoundCore
 MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition
 CollectingNormalized CfgRound CfgOccurrenceNames CfgFreshness CfgCanonical AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineNames MemoryPipelineFreshness.
Import ListNotations.
Set Implicit Arguments.

Theorem memory_prepare_name_support p parameters state core next prepared :
 memory_pipeline_prepare p parameters state core = RoundCoreSuccess (next,prepared) ->
 forall n,In n (round_naming_support (machine_round_prepared_after prepared)) ->
 In n (cfg_successor_support core).
Proof.
 intro Hstep. set (f:=cfg_separate_names core).
 assert (Hfix:forall n,In n (round_naming_support core) -> f n=n).
 { intros n Hin. apply cfg_separate_fixed. now right. }
 assert (Horder:round_name_order f core).
 { intros i j Hi Hj Hlt. rewrite (Hfix i Hi),(Hfix j Hj). exact Hlt. }
 assert (Hfresh:f (S (round_core_next_issue core))=S (f (round_core_next_issue core))).
 { rewrite (Hfix _ (or_introl eq_refl)). apply cfg_separate_fixed. now left. }
 assert (Hcore:round_rename_core f core=core).
 { transitivity (round_rename_core (fun n=>n) core); [apply cfg_rename_core_ext; exact Hfix|apply cfg_rename_identity]. }
 pose proof (@memory_rename_prepare p parameters f state core Horder Hfresh) as E.
 rewrite Hcore,Hstep in E. cbn [round_result_map fst snd] in E.
 assert (Hafter:round_rename_core f (machine_round_prepared_after prepared)=machine_round_prepared_after prepared).
 { injection E as E. exact (f_equal machine_round_prepared_after (eq_sym E)). }
 intros n Hin. pose proof (cfg_renamed_support_fixed Hafter Hin) as Hn.
 unfold f,cfg_separate_names in Hn.
 destruct (existsb (Nat.eqb n) (cfg_successor_support core)) eqn:Hmem; [|lia].
 apply existsb_exists in Hmem as [m [Hm Heq]]. apply Nat.eqb_eq in Heq; now subst m.
Qed.
Theorem memory_normalized_successor p parameters state core next prepared :
 cfg_fresh core -> memory_pipeline_prepare p parameters state core = RoundCoreSuccess (next,prepared) ->
 exists normalized,
 memory_pipeline_prepare p parameters state (round_normalize_names core) = RoundCoreSuccess (next,normalized) /\
 round_normalize_names (machine_round_prepared_after normalized) =
 round_normalize_names (machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hstep. set (extended:=round_extend_names (round_canonical_names core) (round_core_next_issue core)).
 exists (round_rename_prepared extended prepared). split.
 - rewrite memory_normalize_prepare by (apply cfg_fresh_names; exact Hfresh).
   rewrite Hstep. reflexivity.
 - cbn [round_rename_prepared machine_round_prepared_after]. apply cfg_normalize_rename.
   intros i j Hi Hj Hlt. unfold extended.
   apply (round_extend_order (@round_canonical_order core) (proj1 (cfg_fresh_names core) Hfresh)); auto;
   eapply memory_prepare_name_support; eauto.
Qed.
