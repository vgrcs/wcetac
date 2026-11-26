(* SPDX-License-Identifier: BSD-3-Clause
   Finite construction by checked round allowance, not infinite-run choice. *)
From Stdlib Require Import List QArith Lia Relation_Operators.
From WcetProof Require Import AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderTermination MachineRoundCore MachineResourceTrace
 MachineLRCoherent MachineLRCoherentObserved LRSemantics CfgRound CfgLocalClosure
 CfgFetchAddresses CfgLRCoherentProgress CfgLRCountProjection CfgRoundCapacity
 CfgLRResourceRefinement CfgLRResourceFinite.
Import ListNotations.
Local Open Scope Q_scope.

Lemma resource_trace_append {Architecture:Type} prepare present rho departure
 (before:Architecture*machine_round_core) service labels events middle midservice rest more after finish :
 machine_resource_trace prepare present rho departure before service labels events middle midservice ->
 machine_resource_trace prepare present rho departure middle midservice rest more after finish ->
 machine_resource_trace prepare present rho departure before service (labels++rest) (events++more) after finish.
Proof.
 intros Hprefix Htail; induction Htail.
 - rewrite !app_nil_r; exact Hprefix.
 - rewrite !app_assoc; econstructor; eauto.
Qed.

Lemma resource_trace_empty {Architecture:Type} prepare present rho departure
 (before:Architecture*machine_round_core) service labels events after finish :
 machine_resource_trace prepare present rho departure before service labels events after finish ->
 labels=[] -> before=after /\ service=finish.
Proof.
 intros Htrace; induction Htrace; intro He.
 - auto.
 - apply (f_equal (@length _)) in He; rewrite length_app in He; simpl in He; lia.
Qed.

Lemma cfg_resource_absent_maximal p rho departure state service :
 cfg_local_program p (order_pc (fst state))=None ->
 cfg_resource_maximal p rho departure state service.
Proof.
 intros Habsent [label [events [after [finish Htrace]]]].
 inversion Htrace; subst.
 match goal with Hlen: _++[_]=[_] |- _ =>
   assert (Hempty:labels=[]) by (apply length_zero_iff_nil; apply (f_equal (@length _)) in Hlen;
     rewrite length_app in Hlen; simpl in Hlen; lia) end.
 match goal with Hprefix:machine_resource_trace _ _ _ _ _ _ labels _ _ _ |- _ =>
   destruct (resource_trace_empty _ _ _ _ _ _ _ _ _ _ Hprefix Hempty) as [He _] end.
 subst state; contradiction.
Qed.

Theorem cfg_resource_nonterminal_successor p theta rho model file entry zero signed unsigned
 delivered departure labels events state service :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 0<=theta -> 0<rho -> cfg_supported_source_image (cfg_local_program p) ->
 machine_coherent_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered ->
 cfg_resource_trace p rho departure beginning (lr_service_initial theta) labels events state service ->
 cfg_local_program p (order_pc (fst state))<>None ->
 exists label more after finish,cfg_resource_trace p rho departure state service [label] more after finish.
Proof.
 cbn zeta; intros Ht Hr Himage Hresource Htrace Hpresent.
 pose proof (cfg_resource_trace_coherent _ _ _ _ _ _ _ _ _ _ _ Ht Hr Htrace eq_refl Hresource) as Hcoherent.
 destruct (cfg_coherent_initialized_nonterminal_successor _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
 Ht Hr Himage Hresource Hcoherent Hpresent) as [label [more [after [finish Hstep]]]].
 exists label,more,after,finish; eapply machine_coherent_trace_erases; exact Hstep.
Qed.

Theorem cfg_resource_round_capacity p theta rho model file entry zero signed unsigned
 delivered departure initial rows sites terms offsets upper ranks cap labels events after finish :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 0<=theta -> 0<rho ->
 machine_coherent_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered ->
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst beginning) ->
 cfg_resource_trace p rho departure beginning (lr_service_initial theta) labels events after finish ->
 (length labels<=cfg_total_round_capacity upper cap)%nat.
Proof.
 cbn zeta; intros Ht Hr Hresource Hcount Hg Htrace.
 pose proof (cfg_resource_trace_coherent _ _ _ _ _ _ _ _ _ _ _ Ht Hr Htrace eq_refl Hresource) as Hcoherent.
 eapply cfg_lr_checked_round_capacity; try eassumption; [apply rt_refl|].
 eapply machine_coherent_observed_projects; exact Hcoherent.
Qed.

Theorem cfg_resource_initialized_finite_terminal p theta rho model file entry zero signed unsigned
 delivered departure initial rows sites terms offsets upper ranks cap :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 0<=theta -> 0<rho -> cfg_supported_source_image (cfg_local_program p) ->
 machine_coherent_resource (cfg_prepare (cfg_local_program p) (cfg_local_model p))
 theta rho departure (fst beginning) (snd beginning)
 (round_core_model_request_size (cfg_local_model p)) delivered ->
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst beginning) ->
 exists labels events after finish,
 cfg_resource_trace p rho departure beginning (lr_service_initial theta) labels events after finish /\
 cfg_local_program p (order_pc (fst after))=None /\
 cfg_resource_maximal p rho departure after finish.
Proof.
 cbn zeta; intros Ht Hr Himage Hresource Hcount Hg.
 set (beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)) in *.
 set (budget:=cfg_total_round_capacity upper cap).
 assert (Hbounded:forall labels events after finish,
   cfg_resource_trace p rho departure beginning (lr_service_initial theta) labels events after finish ->
   (length labels<=budget)%nat).
 { intros; eapply cfg_resource_round_capacity; eauto. }
 assert (Hfinish:forall remaining labels events state service,
   cfg_resource_trace p rho departure beginning (lr_service_initial theta) labels events state service ->
   (budget<=length labels+remaining)%nat ->
   exists ls es last time,
   cfg_resource_trace p rho departure beginning (lr_service_initial theta) ls es last time /\
   cfg_local_program p (order_pc (fst last))=None).
 { intro remaining; induction remaining as [|remaining IH]; intros labels events state service Hprefix Hallow;
   destruct (cfg_local_program p (order_pc (fst state))) as [instruction|] eqn:Hsource.
   - destruct (cfg_resource_nonterminal_successor _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
     Ht Hr Himage Hresource Hprefix ltac:(congruence)) as [label [more [after [finish Hstep]]]].
     pose proof (resource_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hprefix Hstep) as Hextended.
     pose proof (Hbounded _ _ _ _ Hextended).
     rewrite length_app in H; simpl in H; lia.
   - exists labels,events,state,service; auto.
   - destruct (cfg_resource_nonterminal_successor _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
     Ht Hr Himage Hresource Hprefix ltac:(congruence)) as [label [more [after [finish Hstep]]]].
     eapply IH; [eapply resource_trace_append; eauto|rewrite length_app; simpl; lia].
   - exists labels,events,state,service; auto. }
 destruct (Hfinish budget [] [] beginning (lr_service_initial theta)
   (MachineResourceNil _ _ _ _ _ _) ltac:(simpl; lia)) as [labels [events [after [finish [Htrace Habsent]]]]].
 exists labels,events,after,finish; split; [exact Htrace|].
 split; [exact Habsent|apply cfg_resource_absent_maximal; exact Habsent].
Qed.
Print Assumptions cfg_resource_nonterminal_successor.
Print Assumptions cfg_resource_round_capacity.
Print Assumptions cfg_resource_initialized_finite_terminal.
