(* SPDX-License-Identifier: BSD-3-Clause
   Finite construction by checked round allowance, not infinite-run choice. *)
From Stdlib Require Import List QArith Lia Relation_Operators.
From WcetProof Require Import AssemblyValueSemantics AssemblyOrderSemantics
 AssemblyOrderValues AssemblyOrderTermination MachineRoundCore MachineRoundRobin
 RoundRobinResource RoundRobinMachineService LRSemantics CfgRound CfgLocalClosure
 CfgFetchAddresses CfgRoundRobinProgress CfgLRCountProjection CfgRoundCapacity
 CfgRoundRobinMaximal.
Import ListNotations.
Local Open Scope Q_scope.

Lemma rr_trace_append {Architecture:Type} prepare present units others target
 (before:Architecture*machine_round_core) service labels events middle midservice rest more after finish :
 machine_rr_trace prepare present units others target before service labels events middle midservice ->
 machine_rr_trace prepare present units others target middle midservice rest more after finish ->
 machine_rr_trace prepare present units others target before service (labels++rest) (events++more) after finish.
Proof.
 intros Hprefix Htail; induction Htail.
 - rewrite !app_nil_r; exact Hprefix.
 - rewrite !app_assoc; econstructor; eauto.
Qed.

Lemma rr_trace_empty {Architecture:Type} prepare present units others target
 (before:Architecture*machine_round_core) service labels events after finish :
 machine_rr_trace prepare present units others target before service labels events after finish ->
 labels=[] -> before=after /\ service=finish.
Proof.
 intros Htrace; induction Htrace; intro He.
 - auto.
 - apply (f_equal (@length _)) in He; rewrite length_app in He; simpl in He; lia.
Qed.

Lemma cfg_rr_absent_maximal p units others target state service :
 cfg_local_program p (order_pc (fst state))=None ->
 cfg_rr_finite_maximal p units others target state service.
Proof.
 intros Habsent [label [events [after [finish Htrace]]]].
 inversion Htrace; subst.
 match goal with Hlen: _++[_]=[_] |- _ =>
   assert (Hempty:labels=[]) by (apply length_zero_iff_nil; apply (f_equal (@length _)) in Hlen;
     rewrite length_app in Hlen; simpl in Hlen; lia) end.
 match goal with Hprefix:machine_rr_trace _ _ _ _ _ _ _ labels _ _ _ |- _ =>
   destruct (rr_trace_empty _ _ _ _ _ _ _ _ _ _ _ Hprefix Hempty) as [He _] end.
 subst state; contradiction.
Qed.

Theorem cfg_rr_round_capacity p units others target population model file entry zero signed unsigned
 initial rows sites terms offsets upper ranks cap labels events after finish :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (cfg_local_model p)=rr_qnat units ->
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst beginning) ->
 cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events after finish ->
 (length labels<=cfg_total_round_capacity upper cap)%nat.
Proof.
 cbn zeta; intros Hu Hnd Hin Hsize Hcount Hg Htrace.
 destruct (cfg_rr_trace_projects _ _ _ _ _ _ _ _ _ _ Hu Hnd Hin Hsize Htrace)
   as [service [Hplain Hrelation]].
 eapply cfg_lr_checked_round_capacity; try eassumption; apply rt_refl.
Qed.

Theorem cfg_rr_initialized_finite_terminal p units others target population model file entry zero signed unsigned
 initial rows sites terms offsets upper ranks cap :
 let beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry) in
 (0<units)%nat -> NoDup population -> In target population ->
 round_core_model_request_size (cfg_local_model p)=rr_qnat units -> cfg_supported_source_image (cfg_local_program p) ->
 order_total_check (cfg_local_program p) (cfg_local_exit p) initial rows sites terms offsets upper ranks cap=true ->
 order_gamma initial (fst beginning) ->
 exists labels events after finish,
 cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events after finish /\
 cfg_local_program p (order_pc (fst after))=None /\
 cfg_rr_finite_maximal p units others target after finish.
Proof.
 cbn zeta; intros Hu Hnd Hin Hsize Himage Hcount Hg.
 set (beginning := (OrderState (LoopState entry file zero) signed unsigned,machine_round_initial model file entry)) in *.
 set (budget:=cfg_total_round_capacity upper cap).
 assert (Hbounded:forall labels events after finish,
   cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events after finish ->
   (length labels<=budget)%nat).
 { intros; eapply cfg_rr_round_capacity; eauto. }
 assert (Hfinish:forall remaining labels events state service,
   cfg_rr_trace p units others target beginning (rr_machine_initial population) labels events state service ->
   (budget<=length labels+remaining)%nat ->
   exists ls es last time,
   cfg_rr_trace p units others target beginning (rr_machine_initial population) ls es last time /\
   cfg_local_program p (order_pc (fst last))=None).
 { intro remaining; induction remaining as [|remaining IH]; intros labels events state service Hprefix Hallow;
   destruct (cfg_local_program p (order_pc (fst state))) as [instruction|] eqn:Hsource.
   - destruct (cfg_rr_initialized_nonterminal_successor _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
     Hu Hnd Hin Hsize Himage Hprefix ltac:(congruence)) as [label [more [after [finish Hstep]]]].
     pose proof (rr_trace_append _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ Hprefix Hstep) as Hextended.
     pose proof (Hbounded _ _ _ _ Hextended).
     rewrite length_app in H; simpl in H; lia.
   - exists labels,events,state,service; auto.
   - destruct (cfg_rr_initialized_nonterminal_successor _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
     Hu Hnd Hin Hsize Himage Hprefix ltac:(congruence)) as [label [more [after [finish Hstep]]]].
     eapply IH; [eapply rr_trace_append; eauto|rewrite length_app; simpl; lia].
   - exists labels,events,state,service; auto. }
 destruct (Hfinish budget [] [] beginning (rr_machine_initial population)
   (MachineRRNil _ _ _ _ _ _ _) ltac:(simpl; lia)) as [labels [events [after [finish [Htrace Habsent]]]]].
 exists labels,events,after,finish; split; [exact Htrace|].
 split; [exact Habsent|apply cfg_rr_absent_maximal; exact Habsent].
Qed.
Print Assumptions cfg_rr_round_capacity.
Print Assumptions cfg_rr_initialized_finite_terminal.
