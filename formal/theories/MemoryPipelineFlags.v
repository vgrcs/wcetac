(* SPDX-License-Identifier: BSD-3-Clause
   Flag dependencies are carried by live occurrences. Data-memory operations
   are nonwriters; no numeric instruction is substituted for their semantics. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics AssemblyMemoryCFG
 AssemblyWordMemory MachineRoundCore ComparisonRound CfgRound CfgFreshness CfgOccurrenceOrigin
 BranchFlagDependencies BranchControlEffects CollectingBranchBoundary MachineComparisonCommit
 MemoryPipelineEffects MemoryPipelineRound MemoryPipelineAdmission MemoryPipelineOperands MemoryPipelineUnique.
Import ListNotations.
Definition memory_flag_clear_one p selected occurrence :=
 if (occurrence_number occurrence<?selected)%nat then
 match memory_cfg_image p (occurrence_address occurrence) with
 |Some(MemoryCfgOrder ins)=>negb(order_writes_flags ins)
 |Some(MemoryCfgAccess _)=>true |None=>false end else true.
Lemma memory_flags_as_pending p selected core :
 memory_pipeline_flags_clear p selected core=
 forallb(memory_flag_clear_one p selected)(branch_pending_occurrences(round_core_slots core)).
Proof.
 unfold memory_pipeline_flags_clear,branch_pending_occurrences.
 induction(machine_round_slot_list(round_core_slots core)) as [|slot rest IH]; simpl; auto.
 destruct slot; simpl; rewrite ?IH; reflexivity.
Qed.
Lemma memory_issue_occurrence_origin p model core issue :
 memory_pipeline_issue p model core=RoundCoreSuccess issue -> cfg_occurrence_origin core (machine_round_issue_slot issue).
Proof.
 unfold memory_pipeline_issue; destruct(memory_cfg_image p (round_core_fetch_pc core)); [|intro H; inversion H; exact I].
 destruct(occurrence_pc(Some(InstructionOccurrence(round_core_next_issue core)(round_core_fetch_pc core)))); try discriminate.
 destruct(memory_pipeline_supported m); try discriminate.
 intro H; inversion H; right; split; reflexivity.
Qed.
Lemma memory_slot_occurrence_origin p model state core retiring retired index slot output :
 In slot(machine_round_slot_list(round_core_slots core)) ->
 memory_pipeline_slot p model state core retiring retired index slot=RoundCoreSuccess output ->
 cfg_occurrence_origin core (machine_round_output_slot output).
Proof.
 intros Hin Hstep; destruct(machine_round_output_slot output) as [reuse|after] eqn:Ho; [exact I|].
 destruct(memory_slot_identity _ _ _ _ _ _ _ _ _ _ Hstep Ho) as [before [-> [Hocc _]]].
 left; rewrite Hocc; apply branch_pending_active; exact Hin.
Qed.
Theorem memory_prepare_occurrence_origins p parameters state core published prepared :
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 Forall(cfg_occurrence_origin core)(machine_round_slot_list(round_core_slots(machine_round_prepared_after prepared))).
Proof.
 intro H; unfold memory_pipeline_prepare in H.
 match type of H with context[if ?guard then _ else _]=>destruct guard end; try discriminate.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct(memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index) as [[next retired]|]; try discriminate.
   eapply memory_assemble_slot_property; [exact I|apply memory_issue_occurrence_origin|apply memory_slot_occurrence_origin|exact H].
 - eapply memory_assemble_slot_property; [exact I|apply memory_issue_occurrence_origin|apply memory_slot_occurrence_origin|exact H].
Qed.
Theorem memory_prepare_preserves_identity p parameters state core published prepared :
 cfg_fresh core -> cfg_identity_coherent core ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 cfg_identity_coherent(machine_round_prepared_after prepared).
Proof.
 intros Hfresh Hid Hstep first second Hfirst Hsecond Heq.
 pose proof(memory_prepare_occurrence_origins _ _ _ _ _ _ Hstep) as Ho.
 destruct(cfg_pending_origins core _ first Ho Hfirst) as [Hf|[Hfn Hfa]];
 destruct(cfg_pending_origins core _ second Ho Hsecond) as [Hs|[Hsn Hsa]].
 - eapply Hid; eauto.
 - pose proof(cfg_pending_fresh core first Hfresh Hf); lia.
 - pose proof(cfg_pending_fresh core second Hfresh Hs); lia.
 - congruence.
Qed.
Theorem memory_prepare_preserves_branch_gate p parameters state core published prepared selected :
 (selected<round_core_next_issue core)%nat ->
 memory_pipeline_flags_clear p selected core=true ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) ->
 memory_pipeline_flags_clear p selected (machine_round_prepared_after prepared)=true.
Proof.
 intros Hselected Hclear Hstep; rewrite memory_flags_as_pending in *; rewrite forallb_forall in *.
 intros occurrence Hin.
 destruct(cfg_pending_origins core _ occurrence (memory_prepare_occurrence_origins _ _ _ _ _ _ Hstep) Hin)
 as [Hold|[Hnew Haddress]]; [apply Hclear;exact Hold|].
 unfold memory_flag_clear_one; rewrite Hnew.
 assert(E:(round_core_next_issue core<?selected)%nat=false) by(apply Nat.ltb_ge;lia).
 rewrite E; reflexivity.
Qed.
Lemma memory_next_nonwriter_flags p state next ins :
 memory_cfg_image p (order_pc(fst state))=Some ins ->
 (match ins with MemoryCfgOrder ordinary=>order_writes_flags ordinary | MemoryCfgAccess _=>false end)=false ->
 memory_cfg_next p state=Some next -> order_flags(fst state)=order_flags(fst next).
Proof.
 intros Hi Hwrite Hnext; unfold memory_cfg_next in Hnext; rewrite Hi in Hnext.
 destruct ins as [ordinary|access].
 - destruct(order_next (fun _=>Some ordinary)(fst state)) as [after|] eqn:Hstep; try discriminate.
   inversion Hnext; subst; cbn [fst snd].
   eapply(@order_nonwriter_preserves_flags (fun _=>Some ordinary) (fst state) after ordinary); eauto.
 - unfold word_memory_next in Hnext; destruct(word_memory_instruction_admitted access); try discriminate.
   destruct(WordMemory.checked_word_index _ _ _); try discriminate.
   destruct(word_memory_effect_of access); inversion Hnext; reflexivity.
Qed.
Lemma memory_retirement_preserves_flags p model state core index next retired occurrence :
 cfg_identity_coherent core -> In occurrence(branch_pending_occurrences(round_core_slots core)) ->
 branch_supported(memory_pipeline_order_image p)(occurrence_address occurrence)=true ->
 memory_pipeline_flags_clear p (occurrence_number occurrence)core=true ->
 memory_pipeline_retirement p model state core index=Some(next,retired) -> order_flags(fst state)=order_flags(fst next).
Proof.
 intros Hid Hin Hbranch Hclear Hr.
 destruct(memory_retirement_source _ _ _ _ _ _ _ Hr) as [task [Hslot [Hmem Hpc]]].
 pose proof(memory_retirement_oldest _ _ _ _ _ _ _ _ Hslot Hr) as Hold.
 assert(Htask:In(round_core_task_occurrence task)(branch_pending_occurrences(round_core_slots core))).
 { apply branch_pending_active; eapply nth_error_In;exact Hslot. }
 unfold comparison_retirement_oldest in Hold; apply forallb_forall with(x:=occurrence) in Hold; auto.
 apply Nat.leb_le in Hold.
 assert(Hstep:memory_cfg_next p state=Some next) by(eapply memory_pipeline_retirement_architectural;exact Hr).
 destruct(Nat.eq_dec(occurrence_number(round_core_task_occurrence task))(occurrence_number occurrence)) as [Heq|Hneq].
 - pose proof(Hid _ _ Htask Hin Heq) as Haddress.
   unfold branch_supported,memory_pipeline_order_image in Hbranch.
   destruct(memory_cfg_image p (occurrence_address occurrence)) as [[[base|condition target]|access]|] eqn:Hi; try discriminate.
   eapply(@memory_next_nonwriter_flags p state next (MemoryCfgOrder(OrderBranch condition target))); [|reflexivity|exact Hstep].
   setoid_rewrite Hpc; rewrite Haddress; exact Hi.
 - rewrite memory_flags_as_pending in Hclear; apply forallb_forall with(x:=round_core_task_occurrence task) in Hclear; auto.
   unfold memory_flag_clear_one in Hclear.
   assert(E:(occurrence_number(round_core_task_occurrence task)<?occurrence_number occurrence)%nat=true) by(apply Nat.ltb_lt;lia).
   rewrite E in Hclear.
   destruct(memory_cfg_image p (occurrence_address(round_core_task_occurrence task))) as [ins|] eqn:Hi; try discriminate.
   eapply(@memory_next_nonwriter_flags p state next ins); [setoid_rewrite Hpc;exact Hi| |exact Hstep].
   destruct ins; [apply negb_true_iff;exact Hclear|reflexivity].
Qed.
Theorem memory_prepare_preserves_branch_flags p parameters state core published prepared occurrence :
 cfg_identity_coherent core -> In occurrence(branch_pending_occurrences(round_core_slots core)) ->
 branch_supported(memory_pipeline_order_image p)(occurrence_address occurrence)=true ->
 memory_pipeline_flags_clear p (occurrence_number occurrence)core=true ->
 memory_pipeline_prepare p parameters state core=RoundCoreSuccess(published,prepared) -> order_flags(fst state)=order_flags(fst published).
Proof.
 intros Hid Hin Hbranch Hclear H; unfold memory_pipeline_prepare in H.
 match type of H with context[if ?guard then _ else _]=>destruct guard end; try discriminate.
 destruct(machine_round_find_slot cfg_mem (machine_round_slot_list(round_core_slots core)) 0) as [index|].
 - destruct(memory_pipeline_retirement p (comparison_round_model(memory_pipeline_order_image p)parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
   pose proof(memory_pipeline_assemble_architecture _ _ _ _ _ _ _ _ _ _ H) as ->; eapply memory_retirement_preserves_flags; eauto.
 - pose proof(memory_pipeline_assemble_architecture _ _ _ _ _ _ _ _ _ _ H) as ->; reflexivity.
Qed.
