(* SPDX-License-Identifier: BSD-3-Clause
   Supported non-retiring stages have a successor, including genuine stalls. *)
From Stdlib Require Import List Bool ZArith Lia.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineInstructions MachineRetirement MachineRoundCore ComparisonRound CfgRound
 CfgTaskAdmission CollectingBranchBoundary BranchControlEffects.
Import ListNotations.
Lemma cfg_regular_numeric r : loop_regular r=true ->
 register_eqb r CPSR=false /\ register_eqb r R15=false.
Proof. destruct r; simpl; intro H; try discriminate; auto. Qed.
Lemma cfg_numeric_constant_total occurrence file operation dst src constant :
 loop_regular dst=true -> loop_regular src=true ->
 (operation=MachineAdd \/ operation=MachineSub) ->
 exists results, machine_eval_concrete occurrence file
 (MachineBinary operation dst src (MachineConstant constant))=Some results.
Proof.
 intros Hd Hs Hop.
 destruct (cfg_regular_numeric _ Hd) as [Hdflags Hdpc].
 destruct (cfg_regular_numeric _ Hs) as [Hsflags Hspc].
 unfold machine_eval_concrete,machine_numeric_admitted,machine_numeric_register,
 machine_operand_admitted,machine_read_concrete,machine_operand_concrete.
 rewrite Hdflags,Hsflags,Hspc; simpl.
 destruct Hop as [Hop|Hop]; subst operation; eexists; reflexivity.
Qed.
Lemma cfg_admitted_fallthrough program task : cfg_task_admitted program task ->
 (0 <= occurrence_address (round_core_task_occurrence task)+4)%Z.
Proof.
 intros [_ Hpc]. unfold occurrence_pc in Hpc.
 destruct ((0 <=? occurrence_address (round_core_task_occurrence task)) &&
 (occurrence_address (round_core_task_occurrence task) <=? 4294967291) &&
 (occurrence_address (round_core_task_occurrence task) mod 4 =? 0))%Z eqn:Hg; try discriminate.
 apply andb_true_iff in Hg as [Hg _]; apply andb_true_iff in Hg as [Hlo _]; apply Z.leb_le in Hlo; lia.
Qed.
Theorem cfg_branch_stage_progress program state core decode index task :
 cfg_task_admitted program task -> cfg_is_branch program task=true ->
 round_core_task_phase task<>RoundMEM ->
 exists output, cfg_branch_stage program state core decode index task=RoundCoreSuccess output /\
 machine_round_output_retirement output=None.
Proof.
 intros Hadmit Hbranch Hphase.
 destruct Hadmit as [[ins [Hlookup Hsupported]] Hpc].
 unfold cfg_is_branch,branch_supported in Hbranch; rewrite Hlookup in Hbranch.
 destruct ins as [base|condition target]; [discriminate|].
 assert (Hfall:(0 <= occurrence_address (round_core_task_occurrence task)+4)%Z).
 { apply (cfg_admitted_fallthrough program task); split; [exists (OrderBranch condition target); auto|exact Hpc]. }
 apply Z.leb_le in Hsupported.
 unfold cfg_branch_stage; destruct (round_core_task_phase task); try contradiction.
 - eexists; split; reflexivity.
 - destruct (machine_round_chosen decode index && BranchFlagDependencies.branch_machine_flags_clear program
   (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)).
   + destruct (@branch_decode_effect_progress program (round_core_task_occurrence task) state condition target Hlookup Hfall Hsupported) as [captured [next Hnext]].
     rewrite Hnext; eexists; split; reflexivity.
   + eexists; split; reflexivity.
 - eexists; split; reflexivity.
Qed.
Lemma cfg_base_nonmem_progress program parameters core decode index task base :
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_fetch_supported (OrderBase base)=true ->
 occurrence_pc (Some (round_core_task_occurrence task))=PcOperand (round_core_task_sequential_pc task) ->
 round_core_task_phase task<>RoundMEM ->
 exists output, comparison_round_base_stage program (comparison_round_model program parameters) core decode index task base=RoundCoreSuccess output /\
 machine_round_output_retirement output=None.
Proof.
 intros Hlookup Hsupported Hpc Hphase.
 unfold comparison_round_fetch_supported in Hsupported.
 destruct (comparison_round_keys (OrderBase base)) as [keys|] eqn:Hkeys; try discriminate.
 unfold comparison_round_base_stage; rewrite Hkeys.
 destruct (order_comparison base) as [cmp|] eqn:Hcmp.
 - unfold comparison_round_comparison_stage; destruct (round_core_task_phase task); try contradiction;
   eexists; split; reflexivity.
 - assert (Hnumeric:exists ins, comparison_round_numeric (OrderBase base)=Some ins).
   { unfold comparison_round_keys in Hkeys; rewrite Hcmp in Hkeys.
     destruct (comparison_round_numeric (OrderBase base)) as [ins|]; try discriminate; eauto. }
   destruct Hnumeric as [ins Hnumeric].
   assert (Hmodel:machine_round_instruction (comparison_round_model program parameters) (round_core_task_occurrence task)=Some ins).
   { unfold machine_round_instruction,comparison_round_model,retirement_lookup; cbn [round_core_model_image].
     rewrite Hpc,Hlookup,Hnumeric.
     destruct base; simpl in Hnumeric; try discriminate;
     destruct (loop_regular destination && loop_regular source) eqn:Hregs; try discriminate;
     inversion Hnumeric; subst; destruct destination,source; simpl in Hregs; try discriminate; reflexivity. }
   assert (Heval:exists results,machine_eval_concrete (Some (round_core_task_occurrence task)) (round_core_task_operands task) ins=Some results).
   { destruct base; simpl in Hnumeric; try discriminate;
     destruct (loop_regular destination && loop_regular source) eqn:Hregs; try discriminate;
     inversion Hnumeric; subst; apply andb_true_iff in Hregs as [Hd Hs];
     eapply cfg_numeric_constant_total; eauto. }
   destruct (round_core_task_phase task) eqn:Hstage; try contradiction.
   + unfold machine_round_advance_slot; rewrite Hmodel,Hstage; eexists; split; reflexivity.
   + eexists; split; reflexivity.
   + unfold machine_round_advance_slot; rewrite Hmodel,Hstage.
     destruct Heval as [results Heval]; rewrite Heval; eexists; split; reflexivity.
Qed.
Theorem cfg_nonretiring_slot_progress program parameters state core index task :
 cfg_task_admitted program task -> round_core_task_phase task<>RoundMEM ->
 exists output, cfg_slot program (comparison_round_model program parameters) state core None None index (RoundActive task)=RoundCoreSuccess output /\
 machine_round_output_retirement output=None.
Proof.
 intros Hadmit Hphase. unfold cfg_slot; cbn [machine_round_chosen].
 destruct (cfg_is_branch program task) eqn:Hbranch.
 - eapply cfg_branch_stage_progress; eauto.
 - destruct Hadmit as [[ins [Hlookup Hsupported]] Hpc].
   destruct ins as [base|condition target].
   + destruct (cfg_base_nonmem_progress program parameters core (machine_round_decode_index (round_core_slots core)) index task base
       Hlookup Hsupported Hpc Hphase) as [output [Hstage Hretire]].
     exists output; split; [|exact Hretire].
     unfold comparison_round_other_slot; rewrite Hlookup,Hstage,Hretire; reflexivity.
   + unfold cfg_is_branch,branch_supported in Hbranch; rewrite Hlookup in Hbranch; discriminate.
Qed.

(* Absence of a fetch is independent of the ability to construct a PC operand
   for an instruction. No cache access, occurrence or request is introduced. *)
Theorem cfg_absent_source_issue program model core :
 program (round_core_fetch_pc core)=None ->
 comparison_round_issue program model core = RoundCoreSuccess
 (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache core) (round_core_fetch_pc core)).
Proof. intro H; unfold comparison_round_issue; rewrite H; reflexivity. Qed.

Theorem cfg_supported_source_issue_progress program model core instruction sequential :
 program (round_core_fetch_pc core)=Some instruction ->
 occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core)
 (round_core_fetch_pc core)))=PcOperand sequential ->
 comparison_round_fetch_supported instruction=true ->
 exists issue, comparison_round_issue program model core=RoundCoreSuccess issue.
Proof.
 intros Hsource Hpc Hsupported. unfold comparison_round_issue.
 rewrite Hsource,Hpc,Hsupported; eexists; reflexivity.
Qed.

(* The assembly immediate is mathematical Z; the machine decoder wraps it.
   These identities justify the bridge without assuming nonwrapping operands. *)
Lemma cfg_word_wrap_periodic x q :
 Word32.word_wrap (x + Word32.word_modulus*q)=Word32.word_wrap x.
Proof.
 unfold Word32.word_wrap.
 replace (x + Word32.word_modulus*q - Word32.word_minimum)%Z with
 ((x-Word32.word_minimum)+q*Word32.word_modulus)%Z by ring.
 rewrite Z.mod_add by (unfold Word32.word_modulus; discriminate). reflexivity.
Qed.
Lemma cfg_word_add_wrapped_immediate x k :
 Word32.word_wrap (x+Word32.word_wrap k)=Word32.word_wrap (x+k).
Proof.
 rewrite (Word32.word_wrap_bucket k).
 replace (x+(k-Word32.word_modulus*Word32.word_bucket k))%Z with
 ((x+k)+Word32.word_modulus*(-Word32.word_bucket k))%Z by ring.
 apply cfg_word_wrap_periodic.
Qed.
Lemma cfg_word_sub_wrapped_immediate x k :
 Word32.word_wrap (x-Word32.word_wrap k)=Word32.word_wrap (x-k).
Proof.
 rewrite (Word32.word_wrap_bucket k).
 replace (x-(k-Word32.word_modulus*Word32.word_bucket k))%Z with
 ((x-k)+Word32.word_modulus*Word32.word_bucket k)%Z by ring.
 apply cfg_word_wrap_periodic.
Qed.
Theorem cfg_numeric_immediate_semantics occurrence file dst src k operation :
 loop_regular dst=true -> loop_regular src=true ->
 (operation=MachineAdd \/ operation=MachineSub) ->
 machine_eval_concrete occurrence file
 (MachineBinary operation dst src (MachineConstant k)) =
 Some [(dst, match operation with
 | MachineAdd=>Word32.word_wrap (register_read file src+k)
 | _=>Word32.word_wrap (register_read file src-k) end)].
Proof.
 intros Hd Hs Hop.
 destruct (cfg_regular_numeric _ Hd) as [Hdflags Hdpc].
 destruct (cfg_regular_numeric _ Hs) as [Hsflags Hspc].
 unfold machine_eval_concrete,machine_numeric_admitted,machine_numeric_register,
 machine_operand_admitted,machine_read_concrete,machine_operand_concrete.
 rewrite Hdflags,Hsflags,Hspc; simpl.
 destruct Hop as [Hop|Hop]; subst operation; cbn [machine_binary_concrete];
 rewrite ?cfg_word_add_wrapped_immediate,?cfg_word_sub_wrapped_immediate; reflexivity.
Qed.
