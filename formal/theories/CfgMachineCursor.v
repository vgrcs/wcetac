(* SPDX-License-Identifier: BSD-3-Clause
   Relating the architectural cursor to the actual live occurrences.
   The ordered list is a Prop witness, not producer-supplied scheduling data. *)
From Stdlib Require Import List Bool Arith Lia ZArith Sorting.Permutation Sorting.Sorted.
From WcetProof Require Import RegisterIdentity MachineRoundCore AssemblyOrderSemantics
 CfgRound CfgCursorPath CfgLiveAccounting CfgLiveUniqueness CfgPipelineOrder
 BranchFlagDependencies MachineComparisonCommit.
Import ListNotations.
Local Open Scope nat_scope.
Definition cfg_issue_before first second :=
 occurrence_number first < occurrence_number second.
Definition cfg_machine_cursor program state core := exists queue,
 Permutation (branch_pending_occurrences (round_core_slots core)) queue /\
 StronglySorted cfg_issue_before queue /\
 cfg_cursor_path program (order_pc state) queue (round_core_fetch_pc core).
Theorem cfg_initial_machine_cursor program model file entry state :
 order_pc state=entry -> cfg_machine_cursor program state (machine_round_initial model file entry).
Proof.
 intro Hpc; exists []; split; [constructor|]. split; [constructor|].
 simpl; rewrite Hpc; constructor.
Qed.
Lemma cfg_sorted_minimum_head queue occurrence :
 StronglySorted cfg_issue_before queue -> In occurrence queue ->
 (forall other, In other queue -> occurrence_number occurrence <= occurrence_number other) ->
 exists rest, queue=occurrence::rest.
Proof.
 intros Hsorted Hin Hmin. destruct queue as [|first rest]; [contradiction|].
 destruct Hin as [<-|Hin]; [eauto|].
 inversion Hsorted as [|? ? Htail Hall]; subst.
 rewrite Forall_forall in Hall. specialize (Hall occurrence Hin).
 specialize (Hmin first (or_introl eq_refl)). unfold cfg_issue_before in Hall; lia.
Qed.
Theorem cfg_cursor_oldest_address program state core task :
 cfg_machine_cursor program state core ->
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 comparison_retirement_oldest task (round_core_slots core)=true ->
 occurrence_address (round_core_task_occurrence task)=order_pc state.
Proof.
 intros [queue [Hperm [Hsorted Hcursor]]] Hin Hold.
 assert (Hocc:In (round_core_task_occurrence task) queue).
 { eapply Permutation_in; [exact Hperm|apply branch_pending_active; exact Hin]. }
 assert (Hmin:forall other, In other queue ->
 occurrence_number (round_core_task_occurrence task)<=occurrence_number other).
 { intros other Hother. unfold comparison_retirement_oldest in Hold.
   rewrite forallb_forall in Hold. apply Nat.leb_le,Hold.
   eapply Permutation_in; [apply Permutation_sym; exact Hperm|exact Hother]. }
 destruct (cfg_sorted_minimum_head _ _ Hsorted Hocc Hmin) as [rest ->].
 eapply cfg_cursor_head_address; exact Hcursor.
Qed.
Theorem cfg_cursor_mem_address program state core task :
 cfg_machine_cursor program state core -> cfg_pipeline_order_invariant core ->
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 round_core_task_phase task=RoundMEM ->
 order_pc state=occurrence_address (round_core_task_occurrence task).
Proof.
 intros Hcursor [_ [Horder [_ Hmem]]] Hin Hphase; symmetry.
 eapply cfg_cursor_oldest_address; eauto. eapply cfg_ordered_mem_oldest; eauto.
Qed.

(* A branch retirement closes the complete cursor relation, including the
   physical output slots. No drained-input premise is required. *)
Lemma cfg_accounting_selected_retired_empty core after index fresh :
 (exists task, nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task)) ->
 cfg_live_accounting core (Some index) (Some index) fresh after ->
 branch_pending_occurrences (round_core_slots after)=[].
Proof.
 intros [task Hslot] Haccount.
 pose proof (MachineRoundStructure.machine_round_reuse_never_selects_active _ _ _ Hslot) as Hreuse.
 unfold cfg_live_accounting in Haccount.
 destruct (round_core_slots core) as [a b c].
 destruct index as [|[|[|index]]]; simpl in Hslot; try (destruct index; discriminate).
 all: unfold cfg_live_after in Haccount; simpl in Haccount; rewrite Hreuse in Haccount; simpl in Haccount.
 all: destruct (round_core_slots after) as [x y z]; destruct x,y,z;
 simpl in Haccount |- *; try discriminate; reflexivity.
Qed.
Lemma cfg_assemble_redirect_fetch program model state core next index retired published prepared :
 cfg_assemble program model state core next (Some index) retired (Some index)=RoundCoreSuccess (published,prepared) ->
 round_core_fetch_pc (machine_round_prepared_after prepared)=order_pc published.
Proof.
 unfold cfg_assemble.
 destruct (cfg_slot program model state core (Some index) retired 0 (round_core_slot0 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core (Some index) retired 1 (round_core_slot1 (round_core_slots core))); try discriminate.
 destruct (cfg_slot program model state core (Some index) retired 2 (round_core_slot2 (round_core_slots core))); try discriminate.
 intro H; inversion H; subst.
 cbn [cfg_control_finish machine_round_prepared_after round_core_fetch_pc machine_round_chosen].
 rewrite Nat.eqb_refl; reflexivity.
Qed.
Theorem cfg_prepare_control_retirement_cursor program parameters state core published prepared selected retiring :
 cfg_live_unique core -> cfg_selected_control program state core=Some selected ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=Some retiring ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor program published (machine_round_prepared_after prepared).
Proof.
 intros Hunique Hselected Hretiring Hstep.
 assert (E:selected=retiring) by (eapply cfg_selected_retirement_same_slot; eauto). subst retiring.
 destruct (cfg_selected_control_oldest _ _ _ _ _ _ _ Hselected Hstep) as [task [Hslot Hold]].
 destruct (cfg_prepare_live_exact _ _ _ _ _ _ Hstep) as [fresh [_ Haccount]].
 rewrite Hselected,Hretiring in Haccount.
 assert (Hempty:branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))=[]).
 { eapply cfg_accounting_selected_retired_empty; [exists task; exact Hslot|exact Haccount]. }
 assert (Hfetch:round_core_fetch_pc (machine_round_prepared_after prepared)=order_pc published).
 { unfold cfg_prepare in Hstep; rewrite Hselected,Hslot,Hold,Hretiring in Hstep.
   destruct (cfg_retirement program (ComparisonRound.comparison_round_model program parameters) state core selected)
   as [[next retired]|]; try discriminate.
   eapply cfg_assemble_redirect_fetch; exact Hstep. }
 exists []; rewrite Hempty,Hfetch; repeat split; constructor.
Qed.
Lemma cfg_selected_control_source program state core index :
 cfg_selected_control program state core=Some index ->
 exists task, nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) /\
 cfg_is_branch program task=true /\ occurrence_address (round_core_task_occurrence task)=order_pc state.
Proof.
 unfold cfg_selected_control. destruct (round_core_slots core) as [a b c].
 cbn [machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2 machine_round_find_slot].
 destruct a as [ra|ta],b as [rb|tb],c as [rc|tc]; simpl;
 repeat match goal with |- context [if ?b then _ else _] => destruct b eqn:? end;
 intro H; try discriminate; inversion H; subst index.
 all: eexists; split; [reflexivity|].
 all: match goal with H : _ && _ = true |- _ => apply andb_true_iff in H as [Hbranch Hpc] end.
 all: split; [exact Hbranch|apply Z.eqb_eq; exact Hpc].
Qed.
Lemma cfg_accounting_selected_wait_single core after index fresh task :
 nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) ->
 cfg_live_accounting core (Some index) None fresh after ->
 branch_pending_occurrences (round_core_slots after)=[round_core_task_occurrence task].
Proof.
 intros Hslot Haccount.
 pose proof (MachineRoundStructure.machine_round_reuse_never_selects_active _ _ _ Hslot) as Hreuse.
 unfold cfg_live_accounting in Haccount.
 destruct (round_core_slots core) as [a b c].
 destruct index as [|[|[|index]]]; simpl in Hslot; try (destruct index; discriminate).
 all: inversion Hslot; subst.
 all: unfold cfg_live_after in Haccount; simpl in Haccount; rewrite Hreuse in Haccount; simpl in Haccount.
 all: destruct (round_core_slots after) as [x y z]; destruct x,y,z;
 simpl in Haccount |- *; try discriminate; inversion Haccount; reflexivity.
Qed.
Theorem cfg_prepare_control_wait_cursor program parameters state core published prepared selected :
 cfg_selected_control program state core=Some selected ->
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0=None ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor program published (machine_round_prepared_after prepared).
Proof.
 intros Hselected Hretiring Hstep.
 destruct (cfg_selected_control_source _ _ _ _ Hselected) as [task [Hslot [Hbranch Hpc]]].
 destruct (cfg_prepare_live_exact _ _ _ _ _ _ Hstep) as [fresh [_ Haccount]].
 rewrite Hselected,Hretiring in Haccount.
 assert (Hsingle:branch_pending_occurrences (round_core_slots (machine_round_prepared_after prepared))=[round_core_task_occurrence task]).
 { eapply cfg_accounting_selected_wait_single; eauto. }
 assert (Hpublished:published=state).
 { unfold cfg_prepare in Hstep; rewrite Hselected,Hslot in Hstep.
   destruct (comparison_retirement_oldest task (round_core_slots core)); try discriminate.
   rewrite Hretiring in Hstep. eapply cfg_assemble_architecture; exact Hstep. }
 subst published. exists [round_core_task_occurrence task]; rewrite Hsingle.
 split; [apply Permutation_refl|]. split; [repeat constructor|].
 apply CfgCursorBranch; [exact Hpc|]. unfold cfg_is_branch in Hbranch; rewrite Hpc in Hbranch; exact Hbranch.
Qed.
Theorem cfg_prepare_selected_control_cursor program parameters state core published prepared selected :
 cfg_live_unique core -> cfg_selected_control program state core=Some selected ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 cfg_machine_cursor program published (machine_round_prepared_after prepared).
Proof.
 intros Hunique Hselected Hstep.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|] eqn:Hr.
 - eapply cfg_prepare_control_retirement_cursor; eauto.
 - eapply cfg_prepare_control_wait_cursor; eauto.
Qed.
