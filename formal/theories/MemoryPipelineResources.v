(* SPDX-License-Identifier: BSD-3-Clause
   Resource separation is established by simultaneous execution, independently
   of the loop-count certificate. Branch flag capture retains its own gate. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity MachineInstructions AssemblyOrderSemantics
 AssemblyMemoryCFG MachineRoundCore ComparisonRound CfgRound CfgResourceSeparation CfgOccurrenceOrigin
 MemoryPipelineRound MemoryPipelineAdmission.
Import ListNotations.
Definition memory_is_data ins := match ins with MemoryCfgOrder(OrderBranch _ _)=>false | _=>true end.
Lemma memory_slot_active_shape p model state core retiring retired index slot output after :
 memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after ->
 exists before,slot=RoundActive before /\ cfg_active_shape before after.
Proof.
 unfold memory_pipeline_slot,memory_pipeline_other_slot,memory_pipeline_branch,
 comparison_round_base_stage,comparison_round_comparison_stage,machine_round_advance_slot.
 intro H. repeat match goal with
 | H:context[match ?x with _=>_ end] |- _=>destruct x eqn:?; simpl in H; try discriminate end;
 inversion H; subst; intro Ho; inversion Ho; subst; eexists.
 all: split; [reflexivity|].
 all: unfold cfg_active_shape; simpl; repeat split; congruence.
Qed.
Lemma memory_slot_data_decode p model state core retiring retired index before output after ins keys :
 memory_cfg_image p (occurrence_address(round_core_task_occurrence before))=Some ins ->
 memory_is_data ins=true -> memory_pipeline_keys ins=Some keys ->
 round_core_task_phase before=RoundDI ->
 memory_pipeline_slot p model state core retiring retired index (RoundActive before)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> round_core_task_phase after=RoundEX ->
 memory_pipeline_clear p core keys=true /\
 round_core_task_operands after=machine_round_capture core (round_core_task_occurrence after).
Proof.
 intros Hi Hdata Hkeys Hdi; unfold memory_pipeline_slot; destruct(machine_round_chosen retiring index); [intro H; inversion H; discriminate|].
 unfold memory_pipeline_other_slot; rewrite Hi.
 destruct ins as [[ordinary|condition target]|access]; try discriminate.
 all: rewrite Hkeys,Hdi; destruct(machine_round_chosen(machine_round_decode_index(round_core_slots core)) index && memory_pipeline_clear p core keys) eqn:Hg;
 intros H Ho Hex; inversion H; subst; inversion Ho; subst.
 all: try(simpl in Hex; congruence).
 all: apply andb_true_iff in Hg as [_ Hclear]; split; [exact Hclear|reflexivity].
Qed.
Definition memory_resource_origin p core slot := match slot with
 | RoundReusable _=>True
 | RoundActive after=>(round_core_task_phase after=RoundEX \/ round_core_task_phase after=RoundMEM) ->
 exists before,In(RoundActive before)(machine_round_slot_list(round_core_slots core)) /\ cfg_active_shape before after /\
 (forall ins keys,round_core_task_phase after=RoundEX ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence after))=Some ins -> memory_is_data ins=true ->
 memory_pipeline_keys ins=Some keys -> memory_pipeline_clear p core keys=true /\
 round_core_task_operands after=machine_round_capture core (round_core_task_occurrence after)) end.
Lemma memory_slot_resource_origin p model state core retiring retired index slot output :
 In slot(machine_round_slot_list(round_core_slots core)) ->
 memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 memory_resource_origin p core (machine_round_output_slot output).
Proof.
 intros Hin Hstep; destruct(machine_round_output_slot output) as [reuse|after] eqn:Ho; [exact I|].
 intros Hlate; destruct(memory_slot_active_shape _ _ _ _ _ _ _ _ _ _ Hstep Ho) as [before [-> Hshape]].
 exists before; split; [exact Hin|]; split; [exact Hshape|].
 intros ins keys Hex Hi Hd Hkeys; destruct Hshape as [Hocc [Hdi _]].
 rewrite Hocc in Hi; eapply memory_slot_data_decode; eauto.
Qed.
Lemma memory_issue_resource_origin p model core issue :
 memory_pipeline_issue p model core=RoundCoreSuccess issue -> memory_resource_origin p core (machine_round_issue_slot issue).
Proof.
 unfold memory_pipeline_issue; destruct(memory_cfg_image p (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct(occurrence_pc(Some(InstructionOccurrence(round_core_next_issue core)(round_core_fetch_pc core)))); try discriminate.
 destruct(memory_pipeline_supported m); try discriminate.
 destruct(CacheLRU.cache_hit (round_core_cache core)(round_core_fetch_pc core));
 intro H; inversion H; intros [Hex|Hmem]; discriminate.
Qed.
Theorem memory_assemble_resource_origins p model state core next retiring retired selected published prepared :
 memory_pipeline_assemble p model state core next retiring retired selected=RoundCoreSuccess(published,prepared) ->
 Forall(memory_resource_origin p core)(machine_round_slot_list(round_core_slots(machine_round_prepared_after prepared))).
Proof.
 apply memory_assemble_slot_property; [exact I|apply memory_issue_resource_origin|apply memory_slot_resource_origin].
Qed.
Theorem memory_prepare_resource_origins p parameters state core published prepared :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 Forall(memory_resource_origin p core)(machine_round_slot_list(round_core_slots(machine_round_prepared_after prepared))).
Proof.
 intro H; unfold memory_pipeline_prepare in H.
 match type of H with context[if ?guard then _ else _]=>destruct guard end; try discriminate.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct(memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index) as [[next retired]|]; try discriminate.
   eapply memory_assemble_resource_origins; exact H.
 - eapply memory_assemble_resource_origins; exact H.
Qed.
Definition memory_resources_separated p core := forall executing pending ins writer keys occupied,
 In(RoundActive executing)(machine_round_slot_list(round_core_slots core)) ->
 In(RoundActive pending)(machine_round_slot_list(round_core_slots core)) ->
 round_core_task_phase executing=RoundEX -> round_core_task_phase pending=RoundMEM ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence executing))=Some ins -> memory_is_data ins=true ->
 memory_cfg_image p (occurrence_address(round_core_task_occurrence pending))=Some writer ->
 memory_pipeline_keys ins=Some keys -> memory_pipeline_keys writer=Some occupied ->
 forall key,In key keys -> ~In key occupied.
Theorem memory_prepare_establishes_resource_separation p parameters state core published prepared :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 memory_resources_separated p (machine_round_prepared_after prepared).
Proof.
 intro Hstep; pose proof(memory_prepare_resource_origins _ _ _ _ _ _ Hstep) as Horig; rewrite Forall_forall in Horig.
 intros executing pending ins writer keys occupied Hexin Hmemin Hex Hmem Hi Hd Hw Hkeys Hoccupied key Hin Hshared.
 destruct(Horig (RoundActive executing) Hexin (or_introl Hex)) as [before [Hbefore [Hshape Hclear]]].
 destruct(Horig (RoundActive pending) Hmemin (or_intror Hmem)) as [older [Holder [[Hocc [_ [Hphase _]]] _]]].
 rewrite Hocc in Hw.
 eapply memory_pipeline_clear_disjoint; [exact(proj1(Hclear ins keys Hex Hi Hd Hkeys))|exact Holder| |exact Hin|exact Hshared|reflexivity].
 unfold memory_pipeline_reservations; rewrite(Hphase Hmem),Hw,Hoccupied; reflexivity.
Qed.
