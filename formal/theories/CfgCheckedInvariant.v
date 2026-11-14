(* SPDX-License-Identifier: BSD-3-Clause
   Fixed-point validation for normalized CFG collecting annotations. The
   theorem covers successful execution prefixes from an independent entry
   region. Progress, termination and timing are separate obligations. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant AssemblyValueSemantics AssemblyOrderSemantics AssemblyOrderValues
 MachineRoundCore MachineProgram MachineOccurrenceNames CollectingSlots CollectingRound
 CollectingFinite CollectingReification CollectingNormalized CollectingProgram CollectingBranchBoundary
 CfgRound CfgCollecting CfgCollectingSound CfgLocalClosure CfgOccurrenceNames CfgFreshness CfgCanonical.
Import ListNotations.
Set Implicit Arguments.
Definition cfg_normalized_gamma a (s:order_state * machine_round_core) :=
 cfg_annotation_gamma a (fst s,round_normalize_names (snd s)) /\ cfg_fresh (snd s).
Definition cfg_concrete_terminal p (s:order_state * machine_round_core) :=
 Z.eqb (order_pc (fst s)) (cfg_local_exit p) && machine_program_empty (snd s) && cfg_local_exit_missing p.
Definition cfg_checked_initial p (_:unit) s := cfg_normalized_gamma (cfg_local_entry p) s.
Definition cfg_checked_step p (_:unit) s t :=
 cfg_concrete_terminal p s = false /\ cfg_successful_step (cfg_local_program p) (cfg_local_model p) s t.
Lemma cfg_normalized_inclusion a b s :
 cfg_annotation_included a b=true -> cfg_normalized_gamma a s -> cfg_normalized_gamma b s.
Proof. intros Hi [Hg Hfresh]; split; auto. eapply cfg_annotation_included_contains; eauto. Qed.
Lemma cfg_normalize_empty core : machine_program_empty (round_normalize_names core) = machine_program_empty core.
Proof.
 unfold machine_program_empty,round_normalize_names,round_rename_core; cbn [round_core_slots].
 rewrite cfg_rename_slot_list, cfg_forallb_map. apply cfg_forallb_ext.
 intros [reuse|task] _; reflexivity.
Qed.
Lemma cfg_terminal_same p a s : cfg_normalized_gamma a s ->
 cfg_local_terminal p a = cfg_concrete_terminal p s.
Proof.
 intros [[Hv [Hcore Hcoherent]] Hfresh]. unfold cfg_local_terminal,cfg_concrete_terminal.
 rewrite (branch_pc_same Hv).
 apply (f_equal (fun b=>andb b (cfg_local_exit_missing p))).
 change ((order_pc (fst s) =? cfg_local_exit p)%Z && collecting_program_empty (collecting_finite_core_meaning (snd a)) =
 (order_pc (fst s) =? cfg_local_exit p)%Z && machine_program_empty (snd s)).
 rewrite (collecting_program_empty_same _ _ Hcore). cbn [snd]. rewrite cfg_normalize_empty. reflexivity.
Qed.
Theorem cfg_checked_successors_contains p a outputs s t :
 cfg_local_successors p a = Some outputs -> cfg_normalized_gamma a s -> cfg_checked_step p tt s t ->
 exists output, In (Some output) outputs /\ cfg_normalized_gamma output t.
Proof.
 destruct s as [state core],t as [next after].
 intros Houtputs Hgamma [Hterminal [prepared [Hstep Hafter]]]. simpl in Hstep,Hafter. subst after.
 pose proof (cfg_terminal_same p Hgamma) as Hterm.
 destruct Hgamma as [[Hv [Hcore Hcoherent]] Hfresh].
 unfold cfg_local_successors in Houtputs. rewrite Hterm,Hterminal in Houtputs.
 destruct (acfg_prepare (cfg_local_program p) (cfg_local_model p) (fst a)
 (collecting_finite_core_meaning (snd a))) as [prepareds|reason] eqn:Ha; try discriminate.
 inversion Houtputs; subst outputs.
 destruct (@cfg_normalized_successor (cfg_local_program p) (cfg_local_model p) state core next prepared Hfresh Hstep)
 as [normal [Hnormal Hcanonical]].
 assert (Hagree:forall key,(key<15)%nat -> round_core_registers (round_normalize_names core) key=loop_registers (order_core state) key).
 { intros key Hkey. symmetry. exact (Hcoherent key Hkey). }
 destruct (@acfg_prepare_contains (cfg_local_program p) (cfg_local_model p) (fst a) state
 (collecting_finite_core_meaning (snd a)) (round_normalize_names core) prepareds next normal Hv Hcore Hagree Ha Hnormal)
 as [[b abstract] [Hin [Hb [Haftercore Hobs]]]].
 exists (b,collecting_reify (cfg_local_addresses p) (collecting_normalize_names (collecting_prepared_after abstract))). split.
 - apply in_map_iff. exists (b,abstract). auto.
 - split.
   + split; [exact Hb|]. split.
     * simpl. apply collecting_reify_contains.
       rewrite <- Hcanonical. apply collecting_normalize_contains; exact Haftercore.
     * intros key Hkey. simpl. symmetry.
       eapply cfg_prepare_preserves_gp_coherence; [|exact Hstep|exact Hkey].
       intros k Hk. exact (Hagree k Hk).
   + simpl. eapply cfg_prepare_preserves_freshness; eauto.
Qed.
Definition cfg_checked_covered := @covered cfg_annotation (order_state * machine_round_core) cfg_normalized_gamma.
Definition cfg_checked_reachable p := @reachable unit (order_state * machine_round_core)
 (cfg_checked_initial p) (cfg_checked_step p) tt.
Theorem cfg_checked_prefixed p evidence : cfg_local_check p evidence=true ->
 forall s, successor_image (cfg_checked_initial p) (cfg_checked_step p) tt (cfg_checked_covered evidence) s ->
 cfg_checked_covered evidence s.
Proof.
 eapply (@checked_prefixed unit cfg_annotation (order_state * machine_round_core)
 (cfg_local_interface p) cfg_normalized_gamma (cfg_checked_initial p) (cfg_checked_step p)).
 - intros [] s H; exact H.
 - intros a b H s Hg. eapply cfg_normalized_inclusion; eauto.
 - intros [] a outputs s t _ Ho Hg Hstep. eapply cfg_checked_successors_contains; [exact Ho|exact Hg|exact Hstep].
Qed.
Theorem cfg_checked_reachability p evidence : cfg_local_check p evidence=true ->
 forall s,cfg_checked_reachable p s -> cfg_checked_covered evidence s.
Proof.
 eapply (@check_invariant_sound unit cfg_annotation (order_state * machine_round_core)
 (cfg_local_interface p) cfg_normalized_gamma (cfg_checked_initial p) (cfg_checked_step p)).
 - intros [] s H; exact H.
 - intros a b H s Hg. eapply cfg_normalized_inclusion; eauto.
 - intros [] a outputs s t _ Ho Hg Hstep. eapply cfg_checked_successors_contains; [exact Ho|exact Hg|exact Hstep].
Qed.
Theorem cfg_checked_reachable_fixed p s :
 successor_image (cfg_checked_initial p) (cfg_checked_step p) tt (cfg_checked_reachable p) s <-> cfg_checked_reachable p s.
Proof. apply reachable_fixed. Qed.
Theorem cfg_checked_reachable_least p X :
 (forall s,successor_image (cfg_checked_initial p) (cfg_checked_step p) tt X s -> X s) ->
 forall s,cfg_checked_reachable p s -> X s.
Proof. apply reachable_least_prefixed. Qed.
