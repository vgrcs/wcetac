(* SPDX-License-Identifier: BSD-3-Clause
   Normalized collecting successors retain the operational timing observation.
   Counts, graph capacities and optimization are deliberately separate. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineOccurrenceArbitration MachineOccurrenceNames MachineOccurrenceTransition
 CollectingSlots CollectingRound CollectingFinite CollectingReification CollectingNormalized
 CollectingTimedRound LocalRoundTiming CfgRound CfgCollecting CfgCollectingSound
 CfgLocalClosure CfgCheckedInvariant CfgOccurrenceNames CfgFreshness CfgCanonical CfgLocalTiming CfgTimingCoverage AssemblyMemoryCFG
 MemoryPipelineRound MemoryPipelineCollecting MemoryPipelineCollectingSound MemoryPipelineNames
 MemoryPipelineCanonical MemoryPipelineFreshness MemoryPipelineClosure MemoryPipelineInvariant MemoryPipelineTiming.
Import ListNotations.
Local Open Scope Q_scope.

Theorem memory_normalized_successor_timing program parameters state core next prepared :
 cfg_fresh core -> memory_pipeline_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 exists normal,
 memory_pipeline_prepare program parameters state (round_normalize_names core)=RoundCoreSuccess (next,normal) /\
 round_normalize_names (machine_round_prepared_after normal)=round_normalize_names (machine_round_prepared_after prepared) /\
 machine_local_prepared_label normal=machine_local_prepared_label prepared.
Proof.
 intros Hfresh Hstep.
 destruct (@memory_normalized_successor program parameters state core next prepared Hfresh Hstep)
 as [normal [Hnormal Hcanonical]].
 exists normal; split; [exact Hnormal|split; [exact Hcanonical|]].
 rewrite memory_normalize_prepare in Hnormal by (apply cfg_fresh_names; exact Hfresh).
 rewrite Hstep in Hnormal. cbn [round_result_map fst snd] in Hnormal.
 injection Hnormal as E. subst normal. apply cfg_rename_timing_label.
Qed.

Definition memory_timing_annotation p output : memory_annotation :=
 (fst output,collecting_reify (memory_local_addresses p)
 (collecting_normalize_names (collecting_prepared_after (snd output)))).

Theorem memory_prepared_timing_contains p a outputs state core next prepared :
 memory_cfg_admitted (memory_local_program p) (fst a)=true ->
 memory_normalized_gamma a (state,core) ->
 amemory_prepare (memory_local_program p) (memory_local_model p) (fst a)
 (collecting_finite_core_meaning (snd a))=RoundCoreSuccess outputs ->
 memory_pipeline_prepare (memory_local_program p) (memory_local_model p) state core=RoundCoreSuccess (next,prepared) ->
 exists output, In output outputs /\
 memory_normalized_gamma (memory_timing_annotation p output) (next,machine_round_prepared_after prepared) /\
 collecting_prepared_label (snd output)=machine_local_prepared_label prepared.
Proof.
 intros Had [[Hv [Hcore Hcoherent]] Hfresh] Ha Hstep.
 destruct (@memory_normalized_successor_timing _ _ _ _ _ _ Hfresh Hstep)
 as [normal [Hnormal [Hcanonical Hlabel]]].
 assert (Hagree:forall key,(key<15)%nat -> round_core_registers (round_normalize_names core) key=loop_registers (order_core (fst state)) key).
 { intros key Hkey. symmetry. exact (Hcoherent key Hkey). }
 destruct (@amemory_prepare_contains _ _ _ _ _ _ _ _ _ Had Hv Hcore Hagree Ha Hnormal)
 as [[b abstract] [Hin [Hb Hprepared]]].
 exists (b,abstract); split; [exact Hin|split].
 - destruct Hprepared as [Haftercore Hrest]. split.
   + split; [exact Hb|]. split.
     * simpl. apply collecting_reify_contains. rewrite <-Hcanonical.
       apply collecting_normalize_contains; exact Haftercore.
     * intros key Hkey. simpl. symmetry.
       eapply memory_pipeline_prepare_preserves_gp_coherence; [|exact Hstep|exact Hkey].
       intros k Hk. exact (Hagree k Hk).
   + simpl. eapply memory_prepare_fresh; eauto.
 - simpl. rewrite <-Hlabel. apply collecting_prepared_label_contains; exact Hprepared.
Qed.

Theorem memory_completed_update_timing_contains p a outputs delay before clock label events after finish :
 memory_cfg_admitted (memory_local_program p) (fst a)=true ->
 memory_normalized_gamma a before ->
 amemory_prepare (memory_local_program p) (memory_local_model p) (fst a)
 (collecting_finite_core_meaning (snd a))=RoundCoreSuccess outputs ->
 memory_completed_update (memory_local_program p) (memory_local_model p) delay before clock label events after finish ->
 exists output, In output outputs /\ memory_normalized_gamma (memory_timing_annotation p output) after /\
 collecting_prepared_label (snd output)=label /\
 finish-clock<=local_round_charge delay (collecting_prepared_label (snd output)).
Proof.
 intros Had Hgamma Ha Hupdate. inversion Hupdate; subst.
 destruct (memory_prepared_timing_contains p a outputs _ _ _ _ Had Hgamma Ha H) as [output [Hin [Hg Hl]]].
 exists output; split; [exact Hin|split; [exact Hg|split; [exact Hl|]]].
 rewrite Hl. eapply memory_completed_update_charge; exact Hupdate.
Qed.

(* Labels decorate the existing successors; they never select configurations. *)
Definition memory_local_timing_successors p a :=
 if memory_local_terminal p a then Some [] else
 match amemory_prepare (memory_local_program p) (memory_local_model p) (fst a)
 (collecting_finite_core_meaning (snd a)) with
 | RoundCoreUnknown _=>None
 | RoundCoreSuccess outputs=>Some (map (fun output=>
   (memory_timing_annotation p output,collecting_prepared_label (snd output))) outputs)
 end.
Theorem memory_timing_successor_projection p a :
 option_map (map (fun output=>Some (fst output))) (memory_local_timing_successors p a)=memory_local_successors p a.
Proof.
 unfold memory_local_timing_successors,memory_local_successors.
 destruct (memory_local_terminal p a); [reflexivity|].
 destruct (amemory_prepare _ _ _ _) as [outputs|reason]; [|reflexivity].
 simpl. rewrite map_map. reflexivity.
Qed.
Lemma memory_present_source_not_terminal p (state:memory_cfg_state * machine_round_core) :
 memory_cfg_image (memory_local_program p) (order_pc (fst (fst state)))<>None -> memory_concrete_terminal p state=false.
Proof.
 intro Hpresent; unfold memory_concrete_terminal.
 destruct (Z.eqb (order_pc (fst (fst state))) (memory_local_exit p)) eqn:Hpc; [|reflexivity].
 apply Z.eqb_eq in Hpc.
 unfold memory_local_exit_missing; rewrite <-Hpc.
 destruct (memory_cfg_image (memory_local_program p) (order_pc (fst (fst state)))) eqn:Hsource;
 [apply andb_false_r|contradiction].
Qed.
Theorem memory_running_update_timing_successors_contains p a outputs delay before clock label events after finish :
 memory_cfg_admitted (memory_local_program p) (fst a)=true ->
 memory_normalized_gamma a before -> memory_local_timing_successors p a=Some outputs ->
 memory_running_update (memory_local_program p) (memory_local_model p) delay before clock label events after finish ->
 exists output, In output outputs /\ memory_normalized_gamma (fst output) after /\
 snd output=label /\ finish-clock<=local_round_charge delay (snd output).
Proof.
 intros Had Hg Ho [Hpresent Hu]. unfold memory_local_timing_successors in Ho.
 rewrite (@memory_terminal_same p a before Hg), (memory_present_source_not_terminal p before Hpresent) in Ho.
 destruct (amemory_prepare _ _ _ _) as [prepareds|reason] eqn:Ha; [|discriminate].
 inversion Ho; subst outputs.
 destruct (memory_completed_update_timing_contains p a prepareds delay before clock label events after finish Had Hg Ha Hu)
 as [output [Hin [Hgamma [Hlabel Hcharge]]]].
 exists (memory_timing_annotation p output,collecting_prepared_label (snd output)).
 split; [apply in_map_iff; exists output; split; [reflexivity|exact Hin]|]. split; [exact Hgamma|]. split; assumption.
Qed.
