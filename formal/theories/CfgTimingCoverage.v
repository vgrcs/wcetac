(* SPDX-License-Identifier: BSD-3-Clause
   Normalized collecting successors retain the operational timing observation.
   Counts, graph capacities and optimization are deliberately separate. *)
From Stdlib Require Import List QArith.
From WcetProof Require Import AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore MachineOccurrenceArbitration MachineOccurrenceNames MachineOccurrenceTransition
 CollectingSlots CollectingRound CollectingFinite CollectingReification CollectingNormalized
 CollectingTimedRound LocalRoundTiming CfgRound CfgCollecting CfgCollectingSound
 CfgLocalClosure CfgCheckedInvariant CfgOccurrenceNames CfgFreshness CfgCanonical CfgLocalTiming.
Import ListNotations.
Local Open Scope Q_scope.

Lemma cfg_rename_fetch_observation f events :
 collecting_observes_fetch (map (round_rename_event f) events)=collecting_observes_fetch events.
Proof. induction events as [|event rest IH]; [reflexivity|destruct event; simpl; auto]. Qed.
Lemma cfg_rename_timing_label f prepared :
 machine_local_prepared_label (round_rename_prepared f prepared)=machine_local_prepared_label prepared.
Proof.
 unfold machine_local_prepared_label,round_rename_prepared; simpl.
 unfold collecting_timing_label; rewrite cfg_rename_fetch_observation; reflexivity.
Qed.
Theorem cfg_normalized_successor_timing program parameters state core next prepared :
 cfg_fresh core -> cfg_prepare program parameters state core=RoundCoreSuccess (next,prepared) ->
 exists normal,
 cfg_prepare program parameters state (round_normalize_names core)=RoundCoreSuccess (next,normal) /\
 round_normalize_names (machine_round_prepared_after normal)=round_normalize_names (machine_round_prepared_after prepared) /\
 machine_local_prepared_label normal=machine_local_prepared_label prepared.
Proof.
 intros Hfresh Hstep.
 destruct (@cfg_normalized_successor program parameters state core next prepared Hfresh Hstep)
 as [normal [Hnormal Hcanonical]].
 exists normal; split; [exact Hnormal|split; [exact Hcanonical|]].
 rewrite cfg_normalize_prepare in Hnormal by (apply cfg_fresh_names; exact Hfresh).
 rewrite Hstep in Hnormal. cbn [round_result_map fst snd] in Hnormal.
 injection Hnormal as E. subst normal. apply cfg_rename_timing_label.
Qed.

Definition cfg_timing_annotation p output : cfg_annotation :=
 (fst output,collecting_reify (cfg_local_addresses p)
 (collecting_normalize_names (collecting_prepared_after (snd output)))).

Theorem cfg_prepared_timing_contains p a outputs state core next prepared :
 cfg_normalized_gamma a (state,core) ->
 acfg_prepare (cfg_local_program p) (cfg_local_model p) (fst a)
 (collecting_finite_core_meaning (snd a))=RoundCoreSuccess outputs ->
 cfg_prepare (cfg_local_program p) (cfg_local_model p) state core=RoundCoreSuccess (next,prepared) ->
 exists output, In output outputs /\
 cfg_normalized_gamma (cfg_timing_annotation p output) (next,machine_round_prepared_after prepared) /\
 collecting_prepared_label (snd output)=machine_local_prepared_label prepared.
Proof.
 intros [[Hv [Hcore Hcoherent]] Hfresh] Ha Hstep.
 destruct (@cfg_normalized_successor_timing _ _ _ _ _ _ Hfresh Hstep)
 as [normal [Hnormal [Hcanonical Hlabel]]].
 assert (Hagree:forall key,(key<15)%nat -> round_core_registers (round_normalize_names core) key=loop_registers (order_core state) key).
 { intros key Hkey. symmetry. exact (Hcoherent key Hkey). }
 destruct (@acfg_prepare_contains _ _ _ _ _ _ _ _ _ Hv Hcore Hagree Ha Hnormal)
 as [[b abstract] [Hin [Hb Hprepared]]].
 exists (b,abstract); split; [exact Hin|split].
 - destruct Hprepared as [Haftercore Hrest]. split.
   + split; [exact Hb|]. split.
     * simpl. apply collecting_reify_contains. rewrite <-Hcanonical.
       apply collecting_normalize_contains; exact Haftercore.
     * intros key Hkey. simpl. symmetry.
       eapply cfg_prepare_preserves_gp_coherence; [|exact Hstep|exact Hkey].
       intros k Hk. exact (Hagree k Hk).
   + simpl. eapply cfg_prepare_preserves_freshness; eauto.
 - simpl. rewrite <-Hlabel. apply collecting_prepared_label_contains; exact Hprepared.
Qed.

Theorem cfg_completed_update_timing_contains p a outputs delay before clock label events after finish :
 cfg_normalized_gamma a before ->
 acfg_prepare (cfg_local_program p) (cfg_local_model p) (fst a)
 (collecting_finite_core_meaning (snd a))=RoundCoreSuccess outputs ->
 cfg_completed_update (cfg_local_program p) (cfg_local_model p) delay before clock label events after finish ->
 exists output, In output outputs /\ cfg_normalized_gamma (cfg_timing_annotation p output) after /\
 collecting_prepared_label (snd output)=label /\
 finish-clock<=local_round_charge delay (collecting_prepared_label (snd output)).
Proof.
 intros Hgamma Ha Hupdate. inversion Hupdate; subst.
 destruct (cfg_prepared_timing_contains p a outputs _ _ _ _ Hgamma Ha H) as [output [Hin [Hg Hl]]].
 exists output; split; [exact Hin|split; [exact Hg|split; [exact Hl|]]].
 rewrite Hl. eapply cfg_completed_update_charge; exact Hupdate.
Qed.

(* Labels decorate the existing successors; they never select configurations. *)
Definition cfg_local_timing_successors p a :=
 if cfg_local_terminal p a then Some [] else
 match acfg_prepare (cfg_local_program p) (cfg_local_model p) (fst a)
 (collecting_finite_core_meaning (snd a)) with
 | RoundCoreUnknown _=>None
 | RoundCoreSuccess outputs=>Some (map (fun output=>
   (cfg_timing_annotation p output,collecting_prepared_label (snd output))) outputs)
 end.
Theorem cfg_timing_successor_projection p a :
 option_map (map (fun output=>Some (fst output))) (cfg_local_timing_successors p a)=cfg_local_successors p a.
Proof.
 unfold cfg_local_timing_successors,cfg_local_successors.
 destruct (cfg_local_terminal p a); [reflexivity|].
 destruct (acfg_prepare _ _ _ _) as [outputs|reason]; [|reflexivity].
 simpl. rewrite map_map. reflexivity.
Qed.
From WcetProof Require Import CfgExecutionCoverage.
Theorem cfg_running_update_timing_successors_contains p a outputs delay before clock label events after finish :
 cfg_normalized_gamma a before -> cfg_local_timing_successors p a=Some outputs ->
 cfg_running_update (cfg_local_program p) (cfg_local_model p) delay before clock label events after finish ->
 exists output, In output outputs /\ cfg_normalized_gamma (fst output) after /\
 snd output=label /\ finish-clock<=local_round_charge delay (snd output).
Proof.
 intros Hg Ho [Hpresent Hu]. unfold cfg_local_timing_successors in Ho.
 rewrite (@cfg_terminal_same p a before Hg), (cfg_present_source_not_terminal p before Hpresent) in Ho.
 destruct (acfg_prepare _ _ _ _) as [prepareds|reason] eqn:Ha; [|discriminate].
 inversion Ho; subst outputs.
 destruct (cfg_completed_update_timing_contains p a prepareds delay before clock label events after finish Hg Ha Hu)
 as [output [Hin [Hgamma [Hlabel Hcharge]]]].
 exists (cfg_timing_annotation p output,collecting_prepared_label (snd output)).
 split; [apply in_map_iff; exists output; split; [reflexivity|exact Hin]|]. split; [exact Hgamma|]. split; assumption.
Qed.
