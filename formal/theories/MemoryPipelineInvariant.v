(* SPDX-License-Identifier: BSD-3-Clause
   Fixed-point validation for normalized CFG collecting annotations. The
   theorem covers successful execution prefixes from an independent entry
   region. Progress, termination and timing are separate obligations. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues
 MachineRoundCore MachineProgram MachineOccurrenceNames CollectingSlots CollectingRound
 CollectingFinite CollectingReification CollectingNormalized CollectingProgram CollectingBranchBoundary
 CfgRound CfgCollecting CfgCollectingSound CfgLocalClosure CfgOccurrenceNames CfgFreshness CfgCanonical CfgCheckedInvariant
 AssemblyMemoryCFG MemoryPipelineRound MemoryPipelineCollecting MemoryPipelineCollectingSound
 MemoryPipelineNames MemoryPipelineFreshness MemoryPipelineCanonical MemoryPipelineClosure.
Import ListNotations.
Set Implicit Arguments.
Definition memory_normalized_gamma a (s:memory_cfg_state * machine_round_core) :=
 memory_annotation_gamma a (fst s,round_normalize_names (snd s)) /\ cfg_fresh (snd s).
Definition memory_concrete_terminal p (s:memory_cfg_state * machine_round_core) :=
 Z.eqb (order_pc (fst (fst s))) (memory_local_exit p) && machine_program_empty (snd s) && memory_local_exit_missing p.
Definition memory_checked_initial p (_:unit) s := memory_normalized_gamma (memory_local_entry p) s.
Definition memory_checked_step p (_:unit) s t :=
 memory_concrete_terminal p s = false /\ (exists prepared,memory_pipeline_prepare (memory_local_program p) (memory_local_model p) (fst s)(snd s)=RoundCoreSuccess(fst t,prepared) /\ snd t=machine_round_prepared_after prepared).
Lemma memory_normalized_inclusion a b s :
 memory_annotation_included a b=true -> memory_normalized_gamma a s -> memory_normalized_gamma b s.
Proof. intros Hi [Hg Hfresh]; split; auto. eapply memory_annotation_included_contains; eauto. Qed.
Lemma memory_terminal_same p a s : memory_normalized_gamma a s ->
 memory_local_terminal p a = memory_concrete_terminal p s.
Proof.
 intros [[Hv [Hcore Hcoherent]] Hfresh]. unfold memory_local_terminal,memory_concrete_terminal.
 rewrite (branch_pc_same (proj1 Hv)).
 apply (f_equal (fun b=>andb b (memory_local_exit_missing p))).
 change ((order_pc (fst (fst s)) =? memory_local_exit p)%Z && collecting_program_empty (collecting_finite_core_meaning (snd a)) =
 (order_pc (fst (fst s)) =? memory_local_exit p)%Z && machine_program_empty (snd s)).
 rewrite (collecting_program_empty_same _ _ Hcore). cbn [snd]. rewrite cfg_normalize_empty. reflexivity.
Qed.
Theorem memory_checked_successors_contains p a outputs s t :
 memory_cfg_admitted (memory_local_program p) (fst a)=true -> memory_local_successors p a = Some outputs -> memory_normalized_gamma a s -> memory_checked_step p tt s t ->
 exists output, In (Some output) outputs /\ memory_normalized_gamma output t.
Proof.
 destruct s as [state core],t as [next after].
 intros Had Houtputs Hgamma [Hterminal [prepared [Hstep Hafter]]]. simpl in Hstep,Hafter. subst after.
 pose proof (memory_terminal_same p Hgamma) as Hterm.
 destruct Hgamma as [[Hv [Hcore Hcoherent]] Hfresh].
 unfold memory_local_successors in Houtputs. rewrite Hterm,Hterminal in Houtputs.
 destruct (amemory_prepare (memory_local_program p) (memory_local_model p) (fst a)
 (collecting_finite_core_meaning (snd a))) as [prepareds|reason] eqn:Ha; try discriminate.
 inversion Houtputs; subst outputs.
 destruct (@memory_normalized_successor (memory_local_program p) (memory_local_model p) state core next prepared Hfresh Hstep)
 as [normal [Hnormal Hcanonical]].
 assert (Hagree:forall key,(key<15)%nat -> round_core_registers (round_normalize_names core) key=loop_registers (order_core (fst state)) key).
 { intros key Hkey. symmetry. exact (Hcoherent key Hkey). }
 destruct (@amemory_prepare_contains (memory_local_program p) (memory_local_model p) (fst a) state
 (collecting_finite_core_meaning (snd a)) (round_normalize_names core) prepareds next normal Had Hv Hcore Hagree Ha Hnormal)
 as [[b abstract] [Hin [Hb [Haftercore Hobs]]]].
 exists (b,collecting_reify (memory_local_addresses p) (collecting_normalize_names (collecting_prepared_after abstract))). split.
 - apply in_map_iff. exists (b,abstract). auto.
 - split.
   + split; [exact Hb|]. split.
     * simpl. apply collecting_reify_contains.
       rewrite <- Hcanonical. apply collecting_normalize_contains; exact Haftercore.
     * intros key Hkey. simpl. symmetry.
       eapply memory_pipeline_prepare_preserves_gp_coherence; [|exact Hstep|exact Hkey].
       intros k Hk. exact (Hagree k Hk).
   + simpl. eapply memory_prepare_fresh; eauto.
Qed.
Definition memory_checked_covered := @covered memory_annotation (memory_cfg_state * machine_round_core) memory_normalized_gamma.
Definition memory_checked_reachable p := @reachable unit (memory_cfg_state * machine_round_core)
 (memory_checked_initial p) (memory_checked_step p) tt.
Theorem memory_checked_prefixed p evidence : memory_local_check p evidence=true ->
 forall s, successor_image (memory_checked_initial p) (memory_checked_step p) tt (memory_checked_covered evidence) s ->
 memory_checked_covered evidence s.
Proof.
 eapply (@checked_prefixed unit memory_annotation (memory_cfg_state * machine_round_core)
 (memory_local_interface p) memory_normalized_gamma (memory_checked_initial p) (memory_checked_step p)).
 - intros [] s H; exact H.
 - intros a b H s Hg. eapply memory_normalized_inclusion; eauto.
 - intros [] a outputs s t Had Ho Hg Hstep.
   apply andb_true_iff in Had as [Had _]. eapply memory_checked_successors_contains; [exact Had|exact Ho|exact Hg|exact Hstep].
Qed.
Theorem memory_checked_reachability p evidence : memory_local_check p evidence=true ->
 forall s,memory_checked_reachable p s -> memory_checked_covered evidence s.
Proof.
 eapply (@check_invariant_sound unit memory_annotation (memory_cfg_state * machine_round_core)
 (memory_local_interface p) memory_normalized_gamma (memory_checked_initial p) (memory_checked_step p)).
 - intros [] s H; exact H.
 - intros a b H s Hg. eapply memory_normalized_inclusion; eauto.
 - intros [] a outputs s t Had Ho Hg Hstep.
   apply andb_true_iff in Had as [Had _]. eapply memory_checked_successors_contains; [exact Had|exact Ho|exact Hg|exact Hstep].
Qed.
Theorem memory_checked_reachable_fixed p s :
 successor_image (memory_checked_initial p) (memory_checked_step p) tt (memory_checked_reachable p) s <-> memory_checked_reachable p s.
Proof. apply reachable_fixed. Qed.
Theorem memory_checked_reachable_least p X :
 (forall s,successor_image (memory_checked_initial p) (memory_checked_step p) tt X s -> X s) ->
 forall s,memory_checked_reachable p s -> X s.
Proof. apply reachable_least_prefixed. Qed.
