(* SPDX-License-Identifier: BSD-3-Clause
   Order-preserving occurrence coordinates for the integrated CFG transition.
   Source addresses, architectural state, buffered effects and clocks are not
   renamed. No traversal evidence or producer origin is a premise. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineOwnership MachineInstructions
 MachineRoundCore MachineOccurrenceNames MachineOccurrenceArbitration MachineOccurrenceTransition
 AssemblyValueSemantics AssemblyOrderSemantics ComparisonRound MachineComparisonCommit
 BranchControlEffects BranchFlagDependencies CollectingBranchBoundary CollectingNormalized CfgRound.
Import ListNotations.
Set Implicit Arguments.

Lemma cfg_forallb_map A B (f:A->B) p xs : forallb p (map f xs) = forallb (fun x=>p (f x)) xs.
Proof. induction xs; simpl; congruence. Qed.
Lemma cfg_forallb_ext A (p q:A->bool) xs :
 (forall x, In x xs -> p x = q x) -> forallb p xs = forallb q xs.
Proof. intro H. induction xs; simpl; auto. rewrite H by now left. rewrite IHxs; auto. intros; apply H; now right. Qed.
Lemma cfg_rename_slot_list f slots :
 machine_round_slot_list (round_rename_slots f slots) = map (round_rename_slot f) (machine_round_slot_list slots).
Proof. reflexivity. Qed.
Lemma cfg_rename_pending f slots :
 branch_pending_occurrences (round_rename_slots f slots) =
 map (rename_occurrence f) (branch_pending_occurrences slots).
Proof.
 unfold branch_pending_occurrences. rewrite cfg_rename_slot_list.
 induction (machine_round_slot_list slots) as [|slot rest IH]; simpl; auto.
 destruct slot; simpl; rewrite IH; reflexivity.
Qed.
Lemma cfg_pending_name core occurrence :
 In occurrence (branch_pending_occurrences (round_core_slots core)) ->
 In (occurrence_number occurrence) (round_naming_support core).
Proof.
 intro H. right. unfold round_live_names.
 unfold branch_pending_occurrences in H. apply in_flat_map in H as [slot [Hin Hocc]].
 destruct slot as [reuse|task]; simpl in Hocc; [contradiction|].
 destruct Hocc as [E|[]]; subst occurrence.
 apply in_flat_map. exists (RoundActive task). simpl; auto.
Qed.
Lemma cfg_live_name core task :
 In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 In (occurrence_number (round_core_task_occurrence task)) (round_naming_support core).
Proof. intro H; apply cfg_pending_name. now apply branch_pending_active. Qed.
Lemma cfg_order_ltb f core i j : round_name_order f core ->
 In i (round_naming_support core) -> In j (round_naming_support core) ->
 (f i <? f j)%nat = (i <? j)%nat.
Proof.
 intros H Hi Hj. destruct (Nat.lt_ge_cases i j) as [Hlt|Hge].
 - pose proof (H i j Hi Hj Hlt) as Hf. apply Nat.ltb_lt in Hlt,Hf. now rewrite Hlt,Hf.
 - assert (Hf:(f j <= f i)%nat).
   { destruct (Nat.eq_dec i j); [subst; lia|pose proof (H j i Hj Hi ltac:(lia)); lia]. }
   apply Nat.ltb_ge in Hge,Hf. now rewrite Hge,Hf.
Qed.
Lemma cfg_rename_flags_clear program f core selected :
 round_name_order f core -> In selected (round_naming_support core) ->
 branch_machine_flags_clear program (f selected) (round_rename_slots f (round_core_slots core)) =
 branch_machine_flags_clear program selected (round_core_slots core).
Proof.
 intros Ho Hselected. unfold branch_machine_flags_clear,branch_flags_clear.
 rewrite cfg_rename_pending,cfg_forallb_map.
 apply cfg_forallb_ext. intros occurrence Hin.
 unfold branch_flag_clear_one; cbn [rename_occurrence occurrence_number occurrence_address].
 rewrite (cfg_order_ltb Ho (cfg_pending_name core occurrence Hin) Hselected). reflexivity.
Qed.
Lemma cfg_rename_oldest f core task :
 round_name_order f core -> In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 comparison_retirement_oldest (round_rename_task f task) (round_rename_slots f (round_core_slots core)) =
 comparison_retirement_oldest task (round_core_slots core).
Proof.
 intros Ho Htask. unfold comparison_retirement_oldest.
 rewrite cfg_rename_pending,cfg_forallb_map. apply cfg_forallb_ext. intros occurrence Hin.
 cbn [round_rename_task round_core_task_occurrence rename_occurrence occurrence_number].
 eapply arbitration_leb; [exact Ho|now apply cfg_live_name|now apply cfg_pending_name].
Qed.

Lemma cfg_rename_reservations program f slot :
 comparison_round_reservations program (round_rename_slot f slot) = comparison_round_reservations program slot.
Proof. destruct slot as [reuse|task]; [reflexivity|]. unfold comparison_round_reservations.
 cbn [round_rename_slot round_rename_task round_core_task_phase round_core_task_occurrence rename_occurrence occurrence_address]. reflexivity. Qed.
Lemma cfg_rename_clear program f core keys :
 comparison_round_clear program (round_rename_core f core) keys = comparison_round_clear program core keys.
Proof.
 unfold comparison_round_clear. cbn [round_rename_core round_core_slots].
 rewrite cfg_rename_slot_list,cfg_forallb_map. apply cfg_forallb_ext. intros slot _.
 now rewrite cfg_rename_reservations.
Qed.
Lemma cfg_rename_branch_effect program f occurrence state :
 branch_decode_effect program (rename_occurrence f occurrence) state = branch_decode_effect program occurrence state.
Proof. unfold branch_decode_effect,branch_capture. reflexivity. Qed.

Theorem cfg_rename_branch_stage program f state core decode index task :
 round_name_order f core -> In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
 cfg_branch_stage program state (round_rename_core f core) decode index (round_rename_task f task) =
 round_result_map (round_rename_output f) (cfg_branch_stage program state core decode index task).
Proof.
 intros Ho Htask. unfold cfg_branch_stage.
 cbn [round_rename_task round_rename_core round_core_task_phase round_core_task_occurrence round_core_slots rename_occurrence occurrence_number].
 rewrite cfg_rename_flags_clear by (auto using cfg_live_name).
 destruct (round_core_task_phase task); try reflexivity.
 destruct (machine_round_chosen decode index && branch_machine_flags_clear program
 (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)); [|reflexivity].
 rewrite cfg_rename_branch_effect.
 destruct (branch_decode_effect program (round_core_task_occurrence task) state) as [[captured next]|]; [|reflexivity].
 cbn [round_result_map round_rename_output machine_round_output_slot machine_round_output_retirement round_rename_slot].
 rewrite round_rename_capture. reflexivity.
Qed.

Lemma cfg_rename_comparison_stage program f core decode index task keys :
 comparison_round_comparison_stage program (round_rename_core f core) decode index (round_rename_task f task) keys =
 round_result_map (round_rename_output f) (comparison_round_comparison_stage program core decode index task keys).
Proof.
 unfold comparison_round_comparison_stage; cbn [round_rename_task round_core_task_phase].
 rewrite cfg_rename_clear. destruct (round_core_task_phase task); try reflexivity.
 destruct (machine_round_chosen decode index && comparison_round_clear program core keys); [|reflexivity].
 unfold machine_round_task_decoded; cbn [round_rename_task round_core_task_occurrence].
 rewrite round_rename_capture. reflexivity.
Qed.
Lemma cfg_rename_base_stage program model f core decode index task ins :
 comparison_round_base_stage program model (round_rename_core f core) decode index (round_rename_task f task) ins =
 round_result_map (round_rename_output f) (comparison_round_base_stage program model core decode index task ins).
Proof.
 unfold comparison_round_base_stage. destruct (comparison_round_keys (OrderBase ins)); [|reflexivity].
 destruct (order_comparison ins); [apply cfg_rename_comparison_stage|].
 cbn [round_rename_task round_core_task_phase]. destruct (round_core_task_phase task);
 try apply (round_rename_advance model f core decode index (RoundActive task)).
 rewrite cfg_rename_clear. destruct (machine_round_chosen decode index && comparison_round_clear program core l); [|reflexivity].
 unfold machine_round_task_decoded; cbn [round_rename_task round_core_task_occurrence].
 rewrite round_rename_capture. reflexivity.
Qed.
Lemma cfg_rename_other_slot program model f core decode index slot :
 round_name_order f core -> In slot (machine_round_slot_list (round_core_slots core)) ->
 comparison_round_other_slot program model (round_rename_core f core) decode index (round_rename_slot f slot) =
 round_result_map (round_rename_output f) (comparison_round_other_slot program model core decode index slot).
Proof.
 intros Ho Hin. unfold comparison_round_other_slot. destruct slot as [reuse|task]; [reflexivity|].
 cbn [round_rename_slot round_rename_task round_core_task_occurrence rename_occurrence occurrence_address round_core_task_phase].
 destruct (program (occurrence_address (round_core_task_occurrence task))) as [[ins|condition target]|]; [| |reflexivity].
 - rewrite cfg_rename_base_stage. destruct (comparison_round_base_stage program model core decode index task ins); [|reflexivity].
   cbn [round_result_map round_rename_output machine_round_output_retirement].
   destruct (machine_round_output_retirement value); reflexivity.
 - cbn [rename_occurrence occurrence_number round_rename_core round_core_slots]. rewrite cfg_rename_flags_clear by (auto using cfg_live_name).
   destruct (round_core_task_phase task); try reflexivity.
   destruct (branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence task)) (round_core_slots core)); reflexivity.
Qed.
Theorem cfg_rename_slot program model f state core retiring retired index slot :
 round_name_order f core -> In slot (machine_round_slot_list (round_core_slots core)) ->
 cfg_slot program model state (round_rename_core f core) retiring
 (option_map (round_rename_retirement f) retired) index (round_rename_slot f slot) =
 round_result_map (round_rename_output f) (cfg_slot program model state core retiring retired index slot).
Proof.
 intros Ho Hin. unfold cfg_slot. destruct (machine_round_chosen retiring index); [reflexivity|].
 destruct slot as [reuse|task]; [reflexivity|].
 cbn [round_rename_slot round_rename_core round_core_slots].
 rewrite round_rename_decode by exact Ho.
 unfold cfg_is_branch; cbn [round_rename_task round_core_task_occurrence rename_occurrence occurrence_address].
 destruct (branch_supported program (occurrence_address (round_core_task_occurrence task))).
 - now apply cfg_rename_branch_stage.
 - exact (@cfg_rename_other_slot program model f core _ index (RoundActive task) Ho Hin).
Qed.
Lemma cfg_rename_find predicate f slots index :
 (forall slot, predicate (round_rename_slot f slot) = predicate slot) ->
 machine_round_find_slot predicate (map (round_rename_slot f) slots) index =
 machine_round_find_slot predicate slots index.
Proof.
 intro H. revert index. induction slots; intro index; simpl; auto.
 rewrite H. destruct (predicate a); auto.
Qed.
Lemma cfg_rename_selected program f state core :
 cfg_selected_control program state (round_rename_core f core) = cfg_selected_control program state core.
Proof.
 unfold cfg_selected_control; cbn [round_rename_core round_core_slots]. rewrite cfg_rename_slot_list.
 apply cfg_rename_find. intros [reuse|task]; reflexivity.
Qed.
Lemma cfg_rename_flush f keep slots :
 cfg_flush_slots keep (round_rename_slots f slots) = round_rename_slots f (cfg_flush_slots keep slots).
Proof. unfold cfg_flush_slots; simpl. destruct (machine_round_chosen keep 0), (machine_round_chosen keep 1), (machine_round_chosen keep 2); reflexivity. Qed.
Lemma cfg_rename_finish f selected retiring next prepared :
 cfg_control_finish selected retiring next (round_rename_prepared f prepared) =
 round_rename_prepared f (cfg_control_finish selected retiring next prepared).
Proof. destruct selected; [|reflexivity]. unfold cfg_control_finish; simpl. rewrite cfg_rename_flush. reflexivity. Qed.
Lemma cfg_rename_issue program model f core :
 comparison_round_issue program model (round_rename_core f core) =
 round_result_map (round_rename_issue f) (comparison_round_issue program model core).
Proof.
 unfold comparison_round_issue; cbn [round_rename_core round_core_next_issue round_core_fetch_pc].
 destruct (program (round_core_fetch_pc core)); [|reflexivity].
 change (InstructionOccurrence (f (round_core_next_issue core)) (round_core_fetch_pc core)) with
 (rename_occurrence f (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))).
 rewrite rename_preserves_pc. destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); [|reflexivity].
 destruct (comparison_round_fetch_supported o); [|reflexivity].
 rewrite round_rename_capture. reflexivity.
Qed.

Theorem cfg_rename_assemble program model f state core next retiring retired selected :
 round_name_order f core -> f (S (round_core_next_issue core)) = S (f (round_core_next_issue core)) ->
 cfg_assemble program model state (round_rename_core f core) next retiring
   (option_map (round_rename_retirement f) retired) selected =
 round_result_map (fun result=>(fst result,round_rename_prepared f (snd result)))
   (cfg_assemble program model state core next retiring retired selected).
Proof.
 intros Ho Hfresh. unfold cfg_assemble.
 cbn [round_rename_core round_core_slots]. rewrite round_rename_reuse.
 assert (Hi: match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model (round_rename_core f core)
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache (round_rename_core f core)) (round_core_fetch_pc (round_rename_core f core))) end =
 round_result_map (round_rename_issue f) (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache core) (round_core_fetch_pc core)) end)).
 { destruct selected; destruct (machine_round_reuse_index (round_core_slots core)); try reflexivity. apply cfg_rename_issue. }
 rewrite Hi. cbn [round_rename_slots round_core_slot0 round_core_slot1 round_core_slot2].
 rewrite !cfg_rename_slot by (auto; unfold machine_round_slot_list; simpl; auto).
 destruct (match selected,machine_round_reuse_index (round_core_slots core) with
 | None,Some _=>comparison_round_issue program model core
 | _,_=>RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true (round_core_cache core) (round_core_fetch_pc core)) end); [|reflexivity].
 destruct (cfg_slot program model state core retiring retired 0 (round_core_slot0 (round_core_slots core)));
 destruct (cfg_slot program model state core retiring retired 1 (round_core_slot1 (round_core_slots core)));
 destruct (cfg_slot program model state core retiring retired 2 (round_core_slot2 (round_core_slots core))); try reflexivity.
 cbn [round_result_map fst snd]. rewrite round_rename_publish by exact Hfresh.
 rewrite cfg_rename_finish. reflexivity.
Qed.
Lemma cfg_rename_task_commit program f task state :
 comparison_task_commit program (round_rename_task f task) state = comparison_task_commit program task state.
Proof. unfold comparison_task_commit,comparison_publish. reflexivity. Qed.
Lemma cfg_rename_replace f slots index :
 comparison_replace_slot (round_rename_slots f slots) index = option_map (round_rename_slots f) (comparison_replace_slot slots index).
Proof. destruct index as [|[|[|index]]]; reflexivity. Qed.
Lemma cfg_rename_nth f slots index :
 nth_error (machine_round_slot_list (round_rename_slots f slots)) index =
 option_map (round_rename_slot f) (nth_error (machine_round_slot_list slots) index).
Proof. rewrite cfg_rename_slot_list,nth_error_map; reflexivity. Qed.
Lemma cfg_rename_comparison_commit program f state core index :
 round_name_order f core ->
 machine_comparison_commit program state (round_rename_core f core) index =
 option_map (fun result=>let '(next,after,event):=result in (next,round_rename_core f after,round_rename_event f event))
 (machine_comparison_commit program state core index).
Proof.
 intro Ho. unfold machine_comparison_commit. cbn [round_rename_core round_core_slots].
 rewrite cfg_rename_nth,cfg_rename_replace.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try reflexivity.
 cbn [option_map round_rename_slot]. rewrite cfg_rename_oldest by (auto; now apply nth_error_In in Hslot).
 destruct (comparison_replace_slot (round_core_slots core) index); [|reflexivity].
 rewrite cfg_rename_task_commit. destruct (comparison_retirement_oldest task (round_core_slots core)); [|reflexivity].
 destruct (comparison_task_commit program task state); reflexivity.
Qed.
Lemma cfg_rename_retired_pc f retired next :
 cfg_retired_pc_agrees (round_rename_retirement f retired) next = cfg_retired_pc_agrees retired next.
Proof. unfold cfg_retired_pc_agrees; simpl. destruct (machine_round_retired_event retired); reflexivity. Qed.
Theorem cfg_rename_retirement program model f state core index :
 round_name_order f core ->
 cfg_retirement program model state (round_rename_core f core) index =
 option_map (fun result=>(fst result,round_rename_retirement f (snd result)))
 (cfg_retirement program model state core index).
Proof.
 intro Ho. unfold cfg_retirement. cbn [round_rename_core round_core_slots]. rewrite cfg_rename_nth.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try reflexivity.
 cbn [option_map round_rename_slot]. rewrite cfg_rename_oldest by (auto; now apply nth_error_In in Hslot).
 cbn [round_rename_task round_core_task_phase round_core_task_occurrence rename_occurrence occurrence_address].
 destruct (machine_round_phase_eqb (round_core_task_phase task) RoundMEM && comparison_retirement_oldest task (round_core_slots core) && Z.eqb (order_pc state) (occurrence_address (round_core_task_occurrence task))); [|reflexivity].
 destruct (program (order_pc state)) as [[ins|condition target]|]; [| |reflexivity].
 - destruct (order_comparison ins).
   + rewrite cfg_rename_comparison_commit by exact Ho.
     destruct (machine_comparison_commit program state core index) as [[[next after] event]|]; reflexivity.
   + change (RoundActive (round_rename_task f task)) with (round_rename_slot f (RoundActive task)). rewrite (round_rename_advance model f core None index (RoundActive task)).
     destruct (order_next program state); [|reflexivity].
     destruct (machine_round_advance_slot model core None index (RoundActive task)); [|reflexivity].
     cbn [round_result_map round_rename_output machine_round_output_retirement option_map].
     destruct (machine_round_output_retirement value); [|reflexivity].
     cbn [option_map]. rewrite cfg_rename_retired_pc. cbn [round_rename_retirement machine_round_retired_registers].
     destruct (cfg_registers_agree (loop_registers (order_core o)) (machine_round_retired_registers m) && cfg_retired_pc_agrees m o); reflexivity.
 - cbn [round_rename_task round_core_task_results]. destruct (order_next program state); [|reflexivity].
   destruct (round_core_task_results task) as [|[reg pc] rest]; [|destruct reg; destruct rest]; try reflexivity.
   destruct (Z.eqb pc (order_pc o)); reflexivity.
Qed.

Lemma cfg_rename_control_safe f core selected : round_name_order f core ->
 (match selected with None=>true | Some index=>
  match nth_error (machine_round_slot_list (round_core_slots (round_rename_core f core))) index with
  | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots (round_rename_core f core))
  | _=>false end end) =
 (match selected with None=>true | Some index=>
  match nth_error (machine_round_slot_list (round_core_slots core)) index with
  | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
  | _=>false end end).
Proof.
 intro Ho. destruct selected as [index|]; [|reflexivity].
 cbn [round_rename_core round_core_slots]. rewrite cfg_rename_nth.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try reflexivity.
 cbn [option_map round_rename_slot]. apply cfg_rename_oldest; auto. now apply nth_error_In in Hslot.
Qed.
Lemma cfg_rename_retiring f core :
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots (round_rename_core f core))) 0 =
 machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0.
Proof.
 cbn [round_rename_core round_core_slots]. rewrite cfg_rename_slot_list.
 apply cfg_rename_find. intros [reuse|task]; reflexivity.
Qed.
Theorem cfg_rename_prepare program parameters f state core :
 round_name_order f core -> f (S (round_core_next_issue core)) = S (f (round_core_next_issue core)) ->
 cfg_prepare program parameters state (round_rename_core f core) =
 round_result_map (fun result=>(fst result,round_rename_prepared f (snd result)))
   (cfg_prepare program parameters state core).
Proof.
 intros Ho Hfresh. unfold cfg_prepare. rewrite cfg_rename_selected.
 rewrite cfg_rename_control_safe by exact Ho. rewrite cfg_rename_retiring.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
  match nth_error (machine_round_slot_list (round_core_slots core)) index with
  | Some (RoundActive task)=>comparison_retirement_oldest task (round_core_slots core)
  | _=>false end end); [|reflexivity].
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - rewrite cfg_rename_retirement by exact Ho.
   destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|]; [|reflexivity].
   cbn [option_map fst snd].
   change (Some (round_rename_retirement f retired)) with (option_map (round_rename_retirement f) (Some retired)).
   now apply cfg_rename_assemble.
 - change (@None machine_round_retirement) with (option_map (round_rename_retirement f) None) at 1.
   now apply cfg_rename_assemble.
Qed.

Lemma cfg_rename_slot_ext f g slot :
 (forall n, In n (machine_round_slot_id slot) -> f n = g n) ->
 round_rename_slot f slot = round_rename_slot g slot.
Proof.
 destruct slot as [reuse|task]; [reflexivity|]. intro H.
 specialize (H (occurrence_number (round_core_task_occurrence task)) (or_introl eq_refl)).
 unfold round_rename_slot,round_rename_task,rename_occurrence. rewrite H; reflexivity.
Qed.
Lemma cfg_rename_core_ext f g core :
 (forall n, In n (round_naming_support core) -> f n = g n) ->
 round_rename_core f core = round_rename_core g core.
Proof.
 intro H. unfold round_rename_core. rewrite (H _ (or_introl eq_refl)).
 assert (Hslots:round_rename_slots f (round_core_slots core)=round_rename_slots g (round_core_slots core)).
 { unfold round_rename_slots. f_equal; apply cfg_rename_slot_ext; intros n Hin; apply H; right;
   unfold round_live_names,machine_round_slot_list; cbn [flat_map];
   change (In n (machine_round_slot_id (round_core_slot0 (round_core_slots core)) ++ machine_round_slot_id (round_core_slot1 (round_core_slots core)) ++ machine_round_slot_id (round_core_slot2 (round_core_slots core)) ++ []));
   repeat rewrite in_app_iff; auto. }
 now rewrite Hslots.
Qed.
Theorem cfg_normalize_prepare program parameters state core :
 (forall n, In n (round_live_names core) -> (n < round_core_next_issue core)%nat) ->
 let extended := round_extend_names (round_canonical_names core) (round_core_next_issue core) in
 cfg_prepare program parameters state (round_normalize_names core) =
 round_result_map (fun result=>(fst result,round_rename_prepared extended (snd result)))
   (cfg_prepare program parameters state core).
Proof.
 intros Hbounded extended.
 assert (E:round_normalize_names core=round_rename_core extended core).
 { unfold round_normalize_names. apply cfg_rename_core_ext. intros n [<-|Hin].
   - unfold extended. rewrite round_extend_existing by apply Nat.le_refl. reflexivity.
   - unfold extended. rewrite round_extend_existing by (specialize (Hbounded n Hin); lia). reflexivity. }
 rewrite E. apply cfg_rename_prepare.
 - intros i j Hi Hj Hlt. unfold extended. apply (round_extend_order (@round_canonical_order core) Hbounded); auto; now right.
 - unfold extended. rewrite round_extend_fresh,round_extend_existing by apply Nat.le_refl. reflexivity.
Qed.

(* The naming coordinates do not translate the source PC or elapsed/service
   state. Success and Unknown are both preserved by the complete transition. *)
Theorem cfg_normalize_architecture core :
 round_core_registers (round_normalize_names core) = round_core_registers core /\
 round_core_fetch_pc (round_normalize_names core) = round_core_fetch_pc core /\
 round_core_cache (round_normalize_names core) = round_core_cache core /\
 round_core_service (round_normalize_names core) = round_core_service core /\
 round_core_next_request (round_normalize_names core) = round_core_next_request core.
Proof. repeat split; reflexivity. Qed.
