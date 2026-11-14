(* SPDX-License-Identifier: BSD-3-Clause
   Comparison retirement over actual three-slot machine storage. Saved operands
   determine flags; publication keeps current registers. This checked operation
   is a component of a round, not an entire round or a latency assignment.
   Scheduler preservation must establish that its admission checks succeed. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyOrderSemantics
 MachineRoundCore BranchFlagDependencies BranchControlEffects CollectingBranchBoundary.
Import ListNotations.
Open Scope Z_scope.
Set Implicit Arguments.

Definition comparison_publish task state r immediate :=
 let x := register_read (round_core_task_operands task) r in
 let k := immediate in
 OrderState (LoopState (occurrence_address (round_core_task_occurrence task)+4)
   (loop_registers (order_core state)) (Z.eqb x k))
   (Z.ltb x k) (Z.ltb (word_unsigned x) (word_unsigned k)).

Definition comparison_task_commit program task state :=
 match round_core_task_phase task with
 | RoundMEM =>
   match program (occurrence_address (round_core_task_occurrence task)) with
   | Some (OrderBase base) =>
     match order_comparison base with
     | None => None
     | Some (r,k) =>
       if loop_regular r &&
          Z.eqb (order_pc state) (occurrence_address (round_core_task_occurrence task)) &&
          Z.eqb (register_read (round_core_task_operands task) r)
                (register_read (loop_registers (order_core state)) r)
       then Some (comparison_publish task state r k) else None
     end
   | _ => None end
 | _ => None end.

Theorem comparison_task_commit_sound program task state next :
 comparison_task_commit program task state = Some next -> order_step program state next.
Proof.
 unfold comparison_task_commit. destruct (round_core_task_phase task); try discriminate.
 destruct (program (occurrence_address (round_core_task_occurrence task))) as [[base|condition target]|] eqn:Hi; try discriminate.
 destruct base; cbn [order_comparison]; try discriminate;
 destruct (loop_regular source && (order_pc state =? occurrence_address (round_core_task_occurrence task)) &&
 (register_read (round_core_task_operands task) source =? register_read (loop_registers (order_core state)) source)) eqn:Hcheck; try discriminate;
 intro H; inversion H; subst; apply andb_true_iff in Hcheck as [Hcheck Hr];
 apply andb_true_iff in Hcheck as [Hregular Hpc]; apply Z.eqb_eq in Hpc,Hr;
 unfold order_step,order_next; rewrite Hpc,Hi; cbn [loop_next]; rewrite Hregular;
 unfold comparison_publish; rewrite Hr;
 cbn [order_after order_comparison option_map order_core loop_registers loop_pc loop_zero];
 unfold order_pc in Hpc; rewrite Hpc; reflexivity.
Qed.

Theorem comparison_task_preserves_registers program task state next :
 comparison_task_commit program task state = Some next ->
 loop_registers (order_core next) = loop_registers (order_core state).
Proof.
 unfold comparison_task_commit. destruct (round_core_task_phase task); try discriminate.
 destruct (program (occurrence_address (round_core_task_occurrence task))) as [[base|condition target]|]; try discriminate.
 destruct (order_comparison base) as [[r k]|]; try discriminate.
 destruct (loop_regular r && (order_pc state =? occurrence_address (round_core_task_occurrence task)) &&
 (register_read (round_core_task_operands task) r =? register_read (loop_registers (order_core state)) r)); try discriminate.
 intro H; inversion H; reflexivity.
Qed.

Definition comparison_replace_slot slots index := match index with
 | O => Some (MachineRoundSlots (RoundReusable RoundOldDone) (round_core_slot1 slots) (round_core_slot2 slots))
 | S O => Some (MachineRoundSlots (round_core_slot0 slots) (RoundReusable RoundOldDone) (round_core_slot2 slots))
 | S (S O) => Some (MachineRoundSlots (round_core_slot0 slots) (round_core_slot1 slots) (RoundReusable RoundOldDone))
 | _ => None end.
Definition comparison_retirement_oldest task slots :=
 forallb (fun other=> (occurrence_number (round_core_task_occurrence task) <=? occurrence_number other)%nat)
 (branch_pending_occurrences slots).
Definition comparison_publish_core core slots retired_pc := MachineRoundCore
 (register_write (round_core_registers core) R15 (word_wrap retired_pc)) (round_core_fetch_pc core) slots
 (round_core_next_issue core) (round_core_next_request core) (round_core_cache core) (round_core_service core).

Definition machine_comparison_commit program state core index :=
 match nth_error (machine_round_slot_list (round_core_slots core)) index,
       comparison_replace_slot (round_core_slots core) index with
 | Some (RoundActive task), Some slots =>
   if comparison_retirement_oldest task (round_core_slots core) then
   match comparison_task_commit program task state with
   | Some next => Some (next,comparison_publish_core core slots (order_pc next),
      RoundRetireObservation (round_core_task_occurrence task) (order_pc next) (round_core_task_cache task))
   | None => None end else None
 | _,_ => None end.

Theorem machine_comparison_commit_sound program state core index next after event :
 machine_comparison_commit program state core index = Some (next,after,event) ->
 order_step program state next /\
 loop_registers (order_core next) = loop_registers (order_core state) /\
 round_core_registers after = register_write (round_core_registers core) R15 (word_wrap (order_pc next)) /\
 round_core_cache after = round_core_cache core /\
 round_core_service after = round_core_service core /\
 round_core_fetch_pc after = round_core_fetch_pc core /\
 round_core_next_issue after = round_core_next_issue core /\
 round_core_next_request after = round_core_next_request core.
Proof.
 unfold machine_comparison_commit.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|]; try discriminate;
 destruct (comparison_replace_slot (round_core_slots core) index) as [slots|]; try discriminate;
 destruct (comparison_retirement_oldest task (round_core_slots core)); try discriminate;
 destruct (comparison_task_commit program task state) as [result|] eqn:Hcommit; try discriminate;
 intro H; inversion H; subst; simpl.
 split; [eapply comparison_task_commit_sound; eauto|].
 split; [eapply comparison_task_preserves_registers; eauto|]. repeat split; reflexivity.
Qed.

Theorem machine_comparison_commit_once program state core index next after event :
 machine_comparison_commit program state core index = Some (next,after,event) ->
 forall later, machine_comparison_commit program later after index = None.
Proof.
 unfold machine_comparison_commit.
 destruct index as [|[|[|index]]]; try destruct index; simpl; try discriminate;
 destruct (round_core_slot0 (round_core_slots core)) as [reuse0|task0] eqn:E0;
 destruct (round_core_slot1 (round_core_slots core)) as [reuse1|task1] eqn:E1;
 destruct (round_core_slot2 (round_core_slots core)) as [reuse2|task2] eqn:E2; simpl; try discriminate;
 repeat match goal with |- context [if ?b then _ else _] => destruct b end; try discriminate;
 repeat match goal with |- context [comparison_task_commit ?p ?t ?s] => destruct (comparison_task_commit p t s) end; try discriminate;
 intros H later; inversion H; subst; reflexivity.
Qed.

(* Decode reads an actual DI slot, not a certificate-supplied occurrence.
   This is a decode decision only: it does not flush pending arithmetic work. *)
Definition machine_branch_decode_slot program state core index :=
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task) => match round_core_task_phase task with
   | RoundDI => Some (branch_decode_with_dependencies program
       (round_core_task_occurrence task) state (round_core_slots core))
   | _ => None end
 | _ => None end.

Definition machine_comparison_then_branch program state core retire_index decode_index :=
 match machine_comparison_commit program state core retire_index with
 | Some (next,after,event) =>
   match machine_branch_decode_slot program next after decode_index with
   | Some status => Some (next,after,event,status)
   | None => None end
 | None => None end.

Theorem machine_branch_decode_slot_checked program state core index captured next :
 machine_branch_decode_slot program state core index = Some (BranchDecoded captured next) ->
 exists task,
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) /\
 round_core_task_phase task = RoundDI /\
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence task)) (round_core_slots core) = true /\
 branch_decode_effect program (round_core_task_occurrence task) state = Some (captured,next).
Proof.
 unfold machine_branch_decode_slot.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try discriminate.
 destruct (round_core_task_phase task) eqn:Hphase; try discriminate.
 intro H; inversion H.
 exists task. split; [reflexivity|]. split; [exact Hphase|].
 eapply branch_decode_with_dependencies_checked; eauto.
Qed.

Theorem machine_comparison_then_branch_checked program state core retire_index decode_index
 published after event captured target :
 machine_comparison_then_branch program state core retire_index decode_index =
 Some (published,after,event,BranchDecoded captured target) ->
 order_step program state published /\
 machine_comparison_commit program state core retire_index = Some (published,after,event) /\
 machine_branch_decode_slot program published after decode_index = Some (BranchDecoded captured target).
Proof.
 unfold machine_comparison_then_branch.
 destruct (machine_comparison_commit program state core retire_index) as [[[s c] e]|] eqn:Hcommit; try discriminate.
 destruct (machine_branch_decode_slot program s c decode_index) as [status|] eqn:Hdecode; try discriminate.
 intro H; inversion H; subst. split.
 - apply (proj1 (machine_comparison_commit_sound program state core retire_index Hcommit)).
 - auto.
Qed.

Lemma comparison_branch_capture_at_cursor occurrence state :
 order_pc state = occurrence_address occurrence -> branch_capture occurrence state = state.
Proof.
 destruct state as [[pc registers zero] signed unsigned]. simpl.
 unfold order_pc; simpl. intro H. subst pc. reflexivity.
Qed.

Theorem machine_comparison_then_branch_architecture program state core retire_index decode_index
 published after event captured target :
 machine_comparison_then_branch program state core retire_index decode_index =
 Some (published,after,event,BranchDecoded captured target) ->
 order_pc captured = order_pc published ->
 order_step program state published /\ order_step program published target /\
 captured = published /\
 loop_registers (order_core published) = loop_registers (order_core state).
Proof.
 intros Hrun Hcursor.
 destruct (machine_comparison_then_branch_checked program state core retire_index decode_index Hrun)
   as [Hcompare [Hcommit Hdecode]].
 destruct (machine_branch_decode_slot_checked program published after decode_index Hdecode)
   as [task [Hslot [Hphase [Hclear Heffect]]]].
 destruct (branch_decode_effect_sound program (round_core_task_occurrence task) published Heffect)
   as [Hcapture [Hsupported [Hbranch Hnonnegative]]].
 assert (Hpc : order_pc published = occurrence_address (round_core_task_occurrence task)).
 { rewrite <- Hcursor,Hcapture. reflexivity. }
 rewrite (comparison_branch_capture_at_cursor (round_core_task_occurrence task) published Hpc) in Hcapture. subst captured.
 split; [exact Hcompare|]. split; [exact Hbranch|]. split; [reflexivity|].
 pose proof (machine_comparison_commit_sound program state core retire_index Hcommit) as [_ [Hregisters _]].
 exact Hregisters.
Qed.

(* Decode status is total for a DI task. Waiting is a retained task, never an
   absent successor. Unsupported instructions/addresses are separately reported. *)
Theorem machine_branch_decode_di_total program state core index task :
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) ->
 round_core_task_phase task = RoundDI ->
 exists status, machine_branch_decode_slot program state core index = Some status.
Proof. intros Hslot Hphase. unfold machine_branch_decode_slot.
 rewrite Hslot,Hphase. eauto. Qed.

Theorem machine_branch_decode_di_waits program state core index task :
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) ->
 round_core_task_phase task = RoundDI ->
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence task)) (round_core_slots core) = false ->
 machine_branch_decode_slot program state core index = Some BranchWaitForFlags.
Proof. intros Hslot Hphase Hclear. unfold machine_branch_decode_slot.
 rewrite Hslot,Hphase. unfold branch_decode_with_dependencies. now rewrite Hclear. Qed.

Theorem machine_branch_decode_di_progress program state core index task condition target :
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) ->
 round_core_task_phase task = RoundDI ->
 branch_machine_flags_clear program (occurrence_number (round_core_task_occurrence task)) (round_core_slots core) = true ->
 program (occurrence_address (round_core_task_occurrence task)) = Some (OrderBranch condition target) ->
 0 <= occurrence_address (round_core_task_occurrence task) + 4 -> 0 <= target ->
 exists captured next,
 machine_branch_decode_slot program state core index = Some (BranchDecoded captured next).
Proof.
 intros Hslot Hphase Hclear Hlookup Hfall Htarget.
 destruct (branch_decode_effect_progress program (round_core_task_occurrence task) state
 Hlookup Hfall Htarget) as [captured [next Heffect]].
 exists captured,next. unfold machine_branch_decode_slot. rewrite Hslot,Hphase.
 unfold branch_decode_with_dependencies. now rewrite Hclear,Heffect.
Qed.

(* Older non-flag effects may still be pending at decode. Their retirement can
   change registers and architectural PC, but cannot change the selected target.
   This is not permission to flush those older effects. *)
Theorem machine_branch_decoded_target_stable program state core index captured next final :
 machine_branch_decode_slot program state core index = Some (BranchDecoded captured next) ->
 forall task,
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) ->
 branch_older_retirements program (occurrence_number (round_core_task_occurrence task))
 (branch_pending_occurrences (round_core_slots core)) state final ->
 branch_target_observation program (round_core_task_occurrence task) final = Some (order_pc next).
Proof.
 intros Hdecode task Hslot Hrun.
 destruct (machine_branch_decode_slot_checked program state core index Hdecode)
 as [decoded [Hdecoded [Hphase [Hclear Heffect]]]].
 rewrite Hslot in Hdecoded. inversion Hdecoded; subst decoded.
 destruct (branch_decode_effect_sound program (round_core_task_occurrence task) state Heffect)
 as [Hcapture [Hsupported [Hstep Hnonnegative]]].
 assert (Hsupported' : branch_supported program (occurrence_address (round_core_task_occurrence task)) = true).
 { rewrite Hcapture in Hsupported. exact Hsupported. }
 pose proof (@branch_capture_decision_stable program (round_core_task_occurrence task)
 (branch_pending_occurrences (round_core_slots core)) state final Hsupported' Hclear Hrun) as Hstable.
 rewrite <- Hstable. unfold branch_target_observation.
 rewrite <- Hcapture. unfold order_step in Hstep. now rewrite Hstep.
Qed.

(* The retirement scheduler must establish these facts from its invariant.
   They describe provenance and ordering, not a successful execution result. *)
Definition comparison_retirement_ready program state core index :=
 exists task base r k,
 nth_error (machine_round_slot_list (round_core_slots core)) index = Some (RoundActive task) /\
 round_core_task_phase task = RoundMEM /\
 program (occurrence_address (round_core_task_occurrence task)) = Some (OrderBase base) /\
 order_comparison base = Some (r,k) /\ loop_regular r = true /\
 order_pc state = occurrence_address (round_core_task_occurrence task) /\
 register_read (round_core_task_operands task) r = register_read (loop_registers (order_core state)) r /\
 (forall other, In other (branch_pending_occurrences (round_core_slots core)) ->
 (occurrence_number (round_core_task_occurrence task) <= occurrence_number other)%nat).

Theorem machine_comparison_commit_progress program state core index :
 comparison_retirement_ready program state core index ->
 exists next after event, machine_comparison_commit program state core index = Some (next,after,event).
Proof.
 intros [task [base [r [k [Hslot [Hphase [Hlookup [Hcompare [Hregular [Hpc [Hoperand Holder]]]]]]]]]]].
 assert (Hreplace : exists slots, comparison_replace_slot (round_core_slots core) index = Some slots).
 { destruct index as [|[|[|index]]]; simpl; try eauto.
   cbn [machine_round_slot_list nth_error] in Hslot.
   destruct index; discriminate. }
 destruct Hreplace as [slots Hreplace].
 assert (Hold : comparison_retirement_oldest task (round_core_slots core) = true).
 { unfold comparison_retirement_oldest. apply forallb_forall. intros other Hin.
   apply Nat.leb_le. auto. }
 unfold machine_comparison_commit. rewrite Hslot,Hreplace,Hold.
 unfold comparison_task_commit. rewrite Hphase,Hlookup,Hcompare,Hregular,Hpc,Hoperand,!Z.eqb_refl.
 simpl. eauto.
Qed.
