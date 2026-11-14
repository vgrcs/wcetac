(* SPDX-License-Identifier: BSD-3-Clause
   Collecting comparison publication, with live pipeline slots preserved.
   This is a retirement component, not a whole round. Concrete enablement is
   a separate obligation; successful publication is never used to infer it. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
 MachineRoundCore CollectingSlots CollectingBranchBoundary MachineComparisonCommit.
Import ListNotations.
Open Scope Z_scope.
Set Implicit Arguments.
Definition collecting_comparison_replace slots index := match index with
 | O => Some (CollectingSlots (CollectingReusable RoundOldDone) (collecting_slot1 slots) (collecting_slot2 slots))
 | S O => Some (CollectingSlots (collecting_slot0 slots) (CollectingReusable RoundOldDone) (collecting_slot2 slots))
 | S (S O) => Some (CollectingSlots (collecting_slot0 slots) (collecting_slot1 slots) (CollectingReusable RoundOldDone))
 | _ => None end.
Definition collecting_comparison_publish core slots pc := CollectingCore
 (register_write (collecting_registers core) R15 (machine_singleton pc))
 (collecting_fetch_pc core) slots (collecting_next_issue core)
 (collecting_next_request core) (collecting_cache core).
Definition collecting_comparison_commit program (a : branch_abstract_state) index :=
 match nth_error (collecting_slot_list (collecting_core_slots (snd a))) index,
       collecting_comparison_replace (collecting_core_slots (snd a)) index with
 | Some (CollectingActive task),Some slots =>
   match collecting_task_phase task with
   | RoundMEM =>
     if Z.eqb (branch_value_pc (fst a)) (occurrence_address (collecting_task_occurrence task)) then
     match program (branch_value_pc (fst a)) with
     | Some (OrderBase base) => match order_comparison base with
       | Some _ => match order_successors program (fst a) with
         | Some outputs => Some (map (fun b =>
           (b,collecting_comparison_publish (snd a) slots (branch_value_pc b))) outputs)
         | None => None end
       | None => None end
     | _ => None end else None
   | _ => None end
 | _,_ => None end.

Lemma collecting_comparison_replace_contains a c index a' c' :
 collecting_slots_gamma a c ->
 collecting_comparison_replace a index = Some a' ->
 comparison_replace_slot c index = Some c' -> collecting_slots_gamma a' c'.
Proof.
 intros [H0 H1 H2]. destruct index as [|[|[|index]]]; cbn; try discriminate;
 intros Ha Hc; inversion Ha; inversion Hc; subst; constructor; simpl; auto using CollectingReusableContains.
Qed.
Lemma collecting_comparison_publish_contains a c slots actual pc :
 collecting_core_gamma a c -> collecting_slots_gamma slots actual ->
 collecting_core_gamma (collecting_comparison_publish a slots pc) (comparison_publish_core c actual pc).
Proof.
 intros [Hr Hpc Hslots Hi Hq Hcache] Hnew. constructor; simpl; auto.
 apply machine_register_write_contains; auto using machine_singleton_contains.
Qed.

Theorem collecting_comparison_commit_contains program a state core index outputs next after event :
 branch_gamma a (state,core) ->
 collecting_comparison_commit program a index = Some outputs ->
 machine_comparison_commit program state core index = Some (next,after,event) ->
 exists output, In output outputs /\ branch_gamma output (next,after).
Proof.
 intros [Hv Hcore] Houtputs Hcommit.
 pose proof (proj1 (machine_comparison_commit_sound program state core index Hcommit)) as Hstep.
 unfold collecting_comparison_commit in Houtputs.
 destruct (nth_error (collecting_slot_list (collecting_core_slots (snd a))) index)
 as [[reuse|task]|]; try discriminate.
 destruct (collecting_comparison_replace (collecting_core_slots (snd a)) index) as [slots|] eqn:Hslots; try discriminate.
 destruct (collecting_task_phase task); try discriminate.
 destruct (Z.eqb (branch_value_pc (fst a)) (occurrence_address (collecting_task_occurrence task))); try discriminate.
 destruct (program (branch_value_pc (fst a))) as [[base|condition target]|]; try discriminate.
 destruct (order_comparison base) as [[r k]|]; try discriminate.
 destruct (order_successors program (fst a)) as [values|] eqn:Hvalues; try discriminate.
 inversion Houtputs; subst outputs.
 destruct (order_successors_sound program (fst a) state next values Hv Hvalues Hstep)
 as [value [Hin Hvalue]].
 unfold machine_comparison_commit in Hcommit.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|actual]|]; try discriminate.
 destruct (comparison_replace_slot (round_core_slots core) index) as [actualslots|] eqn:Hactualslots; try discriminate.
 destruct (comparison_retirement_oldest actual (round_core_slots core)); try discriminate.
 destruct (comparison_task_commit program actual state) as [published|]; try discriminate.
 inversion Hcommit; subst.
 exists (value,collecting_comparison_publish (snd a) slots (branch_value_pc value)). split.
 - apply in_map_iff. exists value. auto.
 - split; [exact Hvalue|]. simpl. rewrite (branch_pc_same Hvalue).
   apply collecting_comparison_publish_contains; auto.
   eapply collecting_comparison_replace_contains; eauto using collecting_core_slots_contain.
Qed.

Theorem collecting_comparison_commit_coverage_and_progress program a state core index outputs :
 branch_gamma a (state,core) ->
 comparison_retirement_ready program state core index ->
 collecting_comparison_commit program a index = Some outputs ->
 exists next after event output,
 machine_comparison_commit program state core index = Some (next,after,event) /\
 In output outputs /\ branch_gamma output (next,after).
Proof.
 intros Hgamma Hready Houtputs.
 destruct (@machine_comparison_commit_progress program state core index Hready)
 as [next [after [event Hcommit]]].
 destruct (@collecting_comparison_commit_contains program a state core index outputs next after event Hgamma Houtputs Hcommit)
 as [output [Hin Hcovered]].
 exists next,after,event,output. auto.
Qed.
