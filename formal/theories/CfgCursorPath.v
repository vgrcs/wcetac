(* SPDX-License-Identifier: BSD-3-Clause
   Architectural cursor relation for an ordered live-occurrence queue.
   A pending branch cuts the sequential obligation: younger fetches need not
   describe the eventual path. The queue is proof data, not loop-count evidence.
   The remaining physical-slot adapter must establish the queue updates. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore ComparisonRound CfgRound CfgOperandProtection CollectingBranchBoundary.
Import ListNotations.
Open Scope Z_scope.
Inductive cfg_cursor_path (program:order_program) : Z -> list instruction_occurrence -> Z -> Prop :=
| CfgCursorEmpty pc : cfg_cursor_path program pc [] pc
| CfgCursorSequential pc occurrence rest fetch :
 occurrence_address occurrence=pc -> branch_supported program pc=false ->
 cfg_cursor_path program (pc+4) rest fetch ->
 cfg_cursor_path program pc (occurrence::rest) fetch
| CfgCursorBranch pc occurrence rest fetch :
 occurrence_address occurrence=pc -> branch_supported program pc=true ->
 cfg_cursor_path program pc (occurrence::rest) fetch.
Theorem cfg_cursor_head_address program pc first rest fetch :
 cfg_cursor_path program pc (first::rest) fetch -> occurrence_address first=pc.
Proof. intro H; inversion H; assumption. Qed.
Theorem cfg_cursor_empty_agreement program pc fetch :
 cfg_cursor_path program pc [] fetch -> pc=fetch.
Proof. intro H; inversion H; reflexivity. Qed.
Theorem cfg_cursor_fetch_append program pc queue fetch occurrence :
 cfg_cursor_path program pc queue fetch -> occurrence_address occurrence=fetch ->
 cfg_cursor_path program pc (queue++[occurrence]) (fetch+4).
Proof.
 intros Hpath Haddress. induction Hpath.
 - simpl. destruct (branch_supported program pc) eqn:Hbranch.
   + apply CfgCursorBranch; assumption.
   + apply CfgCursorSequential; auto. constructor.
 - simpl. apply CfgCursorSequential; auto.
 - simpl. apply CfgCursorBranch; auto.
Qed.
Theorem cfg_cursor_sequential_retire program pc first rest fetch :
 cfg_cursor_path program pc (first::rest) fetch -> branch_supported program pc=false ->
 cfg_cursor_path program (pc+4) rest fetch.
Proof. intros Hpath Hbranch; inversion Hpath; subst; congruence || assumption. Qed.
Theorem cfg_cursor_selected_branch_flush program pc first rest fetch :
 cfg_cursor_path program pc (first::rest) fetch -> branch_supported program pc=true ->
 cfg_cursor_path program pc [first] fetch.
Proof. intros Hpath Hbranch. apply CfgCursorBranch; auto. eapply cfg_cursor_head_address; eauto. Qed.
Theorem cfg_cursor_branch_retire program target : cfg_cursor_path program target [] target.
Proof. constructor. Qed.

(* These are the possible queue effects, separately from task phase changes.
   They are not a replacement machine semantics or a supplied certificate. *)
Inductive cfg_cursor_update program : (Z * list instruction_occurrence * Z) ->
 (Z * list instruction_occurrence * Z) -> Prop :=
| CfgCursorHold pc queue fetch : cfg_cursor_update program (pc,queue,fetch) (pc,queue,fetch)
| CfgCursorFetch pc queue fetch occurrence : occurrence_address occurrence=fetch ->
 cfg_cursor_update program (pc,queue,fetch) (pc,queue++[occurrence],fetch+4)
| CfgCursorRetire pc first rest fetch : branch_supported program pc=false ->
 cfg_cursor_update program (pc,first::rest,fetch) (pc+4,rest,fetch)
| CfgCursorRetireFetch pc first rest fetch occurrence :
 branch_supported program pc=false -> occurrence_address occurrence=fetch ->
 cfg_cursor_update program (pc,first::rest,fetch) (pc+4,rest++[occurrence],fetch+4)
| CfgCursorFlush pc first rest fetch : branch_supported program pc=true ->
 cfg_cursor_update program (pc,first::rest,fetch) (pc,[first],fetch)
| CfgCursorRedirect pc first rest fetch target : branch_supported program pc=true ->
 cfg_cursor_update program (pc,first::rest,fetch) (target,[],target).
Definition cfg_cursor_configuration program (s:Z * list instruction_occurrence * Z) :=
 cfg_cursor_path program (fst (fst s)) (snd (fst s)) (snd s).
Theorem cfg_cursor_update_preserves program before after :
 cfg_cursor_update program before after -> cfg_cursor_configuration program before ->
 cfg_cursor_configuration program after.
Proof.
 intro H; induction H; unfold cfg_cursor_configuration; simpl; intro Hpath.
 - exact Hpath.
 - eapply cfg_cursor_fetch_append; eauto.
 - eapply cfg_cursor_sequential_retire; eauto.
 - apply cfg_cursor_fetch_append; auto. eapply cfg_cursor_sequential_retire; eauto.
 - eapply cfg_cursor_selected_branch_flush; eauto.
 - constructor.
Qed.

(* Actual issue supplies the append parameters, including the address+4 rule. *)
Theorem cfg_issue_cursor_effect program model core issue :
 comparison_round_issue program model core=RoundCoreSuccess issue ->
 (machine_round_issue_slot issue=RoundReusable RoundReady /\
 machine_round_issue_occurrence issue=None /\ machine_round_issue_next_pc issue=round_core_fetch_pc core) \/
 exists task, machine_round_issue_slot issue=RoundActive task /\
 machine_round_issue_occurrence issue=Some (round_core_task_occurrence task) /\
 occurrence_address (round_core_task_occurrence task)=round_core_fetch_pc core /\
 machine_round_issue_next_pc issue=round_core_fetch_pc core+4.
Proof.
 unfold comparison_round_issue.
 destruct (program (round_core_fetch_pc core)); [|intro H; inversion H; left; auto].
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))) eqn:Hpc; try discriminate.
 assert (Hword:word=round_core_fetch_pc core+4).
 { unfold occurrence_pc in Hpc; simpl in Hpc.
   destruct ((0 <=? round_core_fetch_pc core) && (round_core_fetch_pc core <=? 4294967291) &&
   (round_core_fetch_pc core mod 4 =? 0)); inversion Hpc; reflexivity. }
 destruct (comparison_round_fetch_supported o); try discriminate.
 intro H; inversion H; right; eexists; repeat split; simpl; auto.
Qed.
Lemma cfg_base_branch_not_numeric program parameters task base :
 program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base) ->
 comparison_round_numeric (OrderBase base)=None ->
 machine_round_instruction (comparison_round_model program parameters) (round_core_task_occurrence task)=None.
Proof.
 intros Hlookup Hnumeric. unfold machine_round_instruction,comparison_round_model,MachineRetirement.retirement_lookup.
 cbn [round_core_model_image]. destruct (occurrence_pc (Some (round_core_task_occurrence task))); try reflexivity.
 rewrite Hlookup,Hnumeric; reflexivity.
Qed.
Theorem cfg_retirement_sequential_cursor program parameters state core index next retired :
 cfg_retirement program (comparison_round_model program parameters) state core index=Some (next,retired) ->
 branch_supported program (order_pc state)=false -> order_pc next=order_pc state+4.
Proof.
 intros Hr Hbranch. pose proof (@cfg_retirement_architectural program _ state core index next retired Hr) as Hnext.
 destruct (cfg_retirement_source program _ state core index next retired Hr) as [task [Hslot [Hphase Hpc]]].
 unfold order_step,order_next in Hnext.
 destruct (program (order_pc state)) as [[base|condition target]|] eqn:Hlookup; try discriminate.
 2:{ unfold branch_supported in Hbranch; rewrite Hlookup in Hbranch; discriminate. }
 assert (Hlookup_task:program (occurrence_address (round_core_task_occurrence task))=Some (OrderBase base)) by congruence.
 destruct base; cbn [loop_next order_after order_comparison] in Hnext;
 try (destruct (loop_regular destination && loop_regular source); [inversion Hnext; reflexivity|discriminate]);
 try (destruct (loop_regular source); [inversion Hnext; reflexivity|discriminate]).
 all: assert (Hi:machine_round_instruction (comparison_round_model program parameters) (round_core_task_occurrence task)=None)
 by (eapply cfg_base_branch_not_numeric; [exact Hlookup_task|reflexivity]).
 all: unfold cfg_retirement in Hr; rewrite Hslot,Hphase,Hpc,Z.eqb_refl in Hr; simpl in Hr;
 destruct (MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)); try discriminate.
 all: rewrite Hlookup_task in Hr; simpl in Hr; unfold machine_round_advance_slot in Hr; rewrite Hi in Hr;
 destruct (order_next program state); discriminate.
Qed.

(* Actual flush/publication adapters retain a branch alone until retirement,
   then install the target as the fetch cursor with an empty live queue. *)
Lemma cfg_flush_live_single slots index task :
 nth_error (machine_round_slot_list slots) index=Some (RoundActive task) ->
 BranchFlagDependencies.branch_pending_occurrences (cfg_flush_slots (Some index) slots)=[round_core_task_occurrence task].
Proof.
 destruct slots as [a b c]; destruct index as [|[|[|index]]]; simpl; intro H;
 try (destruct index; discriminate); inversion H; subst; reflexivity.
Qed.
Lemma cfg_flush_retired_empty slots index reuse :
 nth_error (machine_round_slot_list slots) index=Some (RoundReusable reuse) ->
 BranchFlagDependencies.branch_pending_occurrences (cfg_flush_slots (Some index) slots)=[].
Proof.
 destruct slots as [a b c]; destruct index as [|[|[|index]]]; simpl; intro H;
 try (destruct index; discriminate); inversion H; subst; reflexivity.
Qed.
Theorem cfg_control_wait_cursor program state prepared index task rest fetch :
 nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (RoundActive task) ->
 cfg_cursor_path program (order_pc state) (round_core_task_occurrence task::rest) fetch ->
 branch_supported program (order_pc state)=true ->
 round_core_fetch_pc (machine_round_prepared_after prepared)=fetch ->
 cfg_cursor_path program (order_pc state)
 (BranchFlagDependencies.branch_pending_occurrences (round_core_slots
 (machine_round_prepared_after (cfg_control_finish (Some index) None state prepared))))
 (round_core_fetch_pc (machine_round_prepared_after (cfg_control_finish (Some index) None state prepared))).
Proof.
 intros Hslot Hpath Hbranch Hfetch. cbn [cfg_control_finish machine_round_prepared_after round_core_slots round_core_fetch_pc].
 rewrite (cfg_flush_live_single _ _ _ Hslot),Hfetch. eapply cfg_cursor_selected_branch_flush; eauto.
Qed.
Theorem cfg_control_redirect_cursor program next prepared index reuse :
 nth_error (machine_round_slot_list (round_core_slots (machine_round_prepared_after prepared))) index=Some (RoundReusable reuse) ->
 cfg_cursor_path program (order_pc next)
 (BranchFlagDependencies.branch_pending_occurrences (round_core_slots
 (machine_round_prepared_after (cfg_control_finish (Some index) (Some index) next prepared))))
 (round_core_fetch_pc (machine_round_prepared_after (cfg_control_finish (Some index) (Some index) next prepared))).
Proof.
 intro Hslot. cbn [cfg_control_finish machine_round_prepared_after round_core_slots round_core_fetch_pc machine_round_chosen].
 rewrite Nat.eqb_refl,(cfg_flush_retired_empty _ _ _ Hslot). constructor.
Qed.
