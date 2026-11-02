(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Operand lifetime for the ordinary numeric blocking-machine fragment.
   Every active EX/MEM instruction reads its captured sources as the current
   architectural file, with its immutable occurrence determining PC. This is
   stronger than buffer self-consistency and weaker than equality of entire
   register snapshots. The local law quantifies over arbitrary admitted
   states satisfying the invariant, without a reachability or producer premise.
   Complete source-language/CFG and cache-snapshot provenance remain separate. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  MachineRoundCore MachineRoundFacts MachineRoundOrdering MachineOperandProvenance
  MachineRoundReservations MachineBlocking MachineBlockingPreservation.
Import ListNotations.
Local Open Scope Z_scope.

Definition machine_round_operands_current model core := forall task instruction,
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  (round_core_task_phase task=RoundEX \/ round_core_task_phase task=RoundMEM) ->
  machine_round_instruction model (round_core_task_occurrence task)=Some instruction ->
  forall name, In name (machine_source_names instruction) ->
  machine_read_concrete (Some(round_core_task_occurrence task)) (round_core_task_operands task) name =
  machine_read_concrete (Some(round_core_task_occurrence task)) (round_core_registers core) name.

Definition machine_round_mem_key_untouched model core key := forall task instruction,
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase task=RoundMEM ->
  machine_round_instruction model (round_core_task_occurrence task)=Some instruction ->
  ~ In key (machine_write_keys instruction).

Lemma machine_round_retirement_untouched_frame model core chosen index slot output retired key :
  machine_round_slot_admitted model core slot=true ->
  In slot (machine_round_slot_list (round_core_slots core)) ->
  machine_round_mem_key_untouched model core key -> key<>register_key R15 ->
  machine_round_advance_slot model core chosen index slot=RoundCoreSuccess output ->
  machine_round_output_retirement output=Some retired ->
  machine_round_retired_registers retired key=round_core_registers core key.
Proof.
  intros Hadmitted Hin Hframe Hnotpc Hadvance Hretired.
  destruct(machine_round_retirement_source _ _ _ _ _ _ _ Hadvance Hretired)
    as[task[instruction[Hslot[Hphase[Hi Hfile]]]]]. subst slot.
  cbn [machine_round_slot_admitted] in Hadmitted.
  pose proof(machine_round_admitted_buffer_writes _ _ _ _ Hadmitted Hphase Hi) as Hwrites.
  rewrite Hfile. unfold register_write.
  assert(Hpc : Nat.eqb key (register_key R15)=false) by (apply Nat.eqb_neq; exact Hnotpc).
  rewrite Hpc; apply machine_commit_frame.
  replace (map (fun result=>register_key(fst result)) (round_core_task_results task)) with
    (map register_key (map fst (round_core_task_results task))) by (rewrite map_map; reflexivity).
  rewrite Hwrites. intros Hwritten. apply (Hframe task instruction Hin Hphase Hi).
  unfold machine_write_keys,machine_register_keys; rewrite nodup_In; exact Hwritten.
Qed.

Theorem machine_prepare_round_untouched_frame model core prepared key :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_mem_key_untouched model core key -> key<>register_key R15 ->
  round_core_registers (machine_round_prepared_after prepared) key=round_core_registers core key.
Proof.
  intros Hprepare Hframe Hnotpc.
  pose proof(proj1(proj2(machine_prepare_round_inputs _ _ _ Hprepare))) as Hadmitted.
  pose proof(machine_round_admitted_slots _ _ Hadmitted) as Hslots; rewrite forallb_forall in Hslots.
  destruct(machine_prepare_round_execution _ _ _ Hprepare)
    as[chosen[issue[first[second[third[retirement
      [Hchosen[Hissue[Hfirst[Hsecond[Hthird[Hretired Hpub]]]]]]]]]]]].
  assert(Hframes : Forall(fun retired=>machine_round_retired_registers retired key=round_core_registers core key)
    (machine_round_retirements first second third)).
  { unfold machine_round_retirements; rewrite !Forall_app; repeat split.
    - destruct(machine_round_output_retirement first) as [r|] eqn:Hr; constructor; [|constructor].
      eapply machine_round_retirement_untouched_frame with (output:=first) (index:=0%nat)
        (slot:=round_core_slot0 (round_core_slots core)); eauto;
        apply Hslots || idtac; unfold machine_round_slot_list; simpl; auto.
    - destruct(machine_round_output_retirement second) as [r|] eqn:Hr; constructor; [|constructor].
      eapply machine_round_retirement_untouched_frame with (output:=second) (index:=1%nat)
        (slot:=round_core_slot1 (round_core_slots core)); eauto;
        apply Hslots || idtac; unfold machine_round_slot_list; simpl; auto.
    - destruct(machine_round_output_retirement third) as [r|] eqn:Hr; constructor; [|constructor].
      eapply machine_round_retirement_untouched_frame with (output:=third) (index:=2%nat)
        (slot:=round_core_slot2 (round_core_slots core)); eauto;
        apply Hslots || idtac; unfold machine_round_slot_list; simpl; auto. }
  rewrite Hpub. cbn [machine_round_publish_preparation machine_round_prepared_after round_core_registers].
  destruct retirement as [retired|]; [|reflexivity].
  rewrite Hretired in Hframes; inversion Hframes; assumption.
Qed.

Theorem machine_prepare_round_ex_read_frame model core prepared executing instruction name :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_reservations_separated model core ->
  In (RoundActive executing) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase executing=RoundEX ->
  machine_round_instruction model (round_core_task_occurrence executing)=Some instruction ->
  In name (machine_source_names instruction) ->
  machine_read_concrete (Some(round_core_task_occurrence executing))
    (round_core_registers (machine_round_prepared_after prepared)) name =
  machine_read_concrete (Some(round_core_task_occurrence executing)) (round_core_registers core) name.
Proof.
  intros Hprepare Hseparated Hin Hex Hi Hname. unfold machine_read_concrete.
  destruct(register_eqb name CPSR); [reflexivity|].
  destruct(register_eqb name R15) eqn:Hpc; [reflexivity|].
  unfold register_read; f_equal. eapply machine_prepare_round_untouched_frame; [exact Hprepare| |].
  - intros task memory Htask Hmem Hmemory Hwrite.
    apply (Hseparated executing task instruction memory Hin Htask Hex Hmem Hi Hmemory (register_key name)).
    + apply machine_read_is_dependency. unfold machine_read_keys,machine_register_keys.
      rewrite nodup_In; apply in_map; exact Hname.
    + apply machine_write_is_dependency; exact Hwrite.
  - unfold register_eqb in Hpc; now apply Nat.eqb_neq.
Qed.

Lemma machine_round_advance_mem_source model core chosen index before output after :
  machine_round_advance_slot model core chosen index (RoundActive before)=RoundCoreSuccess output ->
  machine_round_output_slot output=RoundActive after -> round_core_task_phase after=RoundMEM ->
  exists instruction results, round_core_task_phase before=RoundEX /\
    machine_round_instruction model (round_core_task_occurrence before)=Some instruction /\
    machine_eval_concrete (Some(round_core_task_occurrence before)) (round_core_task_operands before)
      instruction=Some results /\ after=machine_round_task_executed before results.
Proof.
  unfold machine_round_advance_slot.
  destruct(machine_round_instruction model (round_core_task_occurrence before)) as [instruction|] eqn:Hi;
    [|discriminate].
  destruct(round_core_task_phase before) eqn:Hp.
  - intros H; inversion H; subst; simpl; intros Ha; inversion Ha; discriminate.
  - destruct(_ && _) eqn:Hclear; intros H; inversion H; subst; simpl; intros Ha; inversion Ha; subst;
      [discriminate|now rewrite Hp].
  - destruct(machine_eval_concrete _ _ _) as [results|] eqn:Heval; [|discriminate].
    intros H; inversion H; subst; simpl; intros Ha; inversion Ha; subst. intros _; exists instruction,results; repeat split; assumption || reflexivity.
  - intros H; inversion H; discriminate.
Qed.

Theorem machine_prepare_round_preserves_operands_current model core prepared :
  machine_round_operands_current model core -> machine_round_reservations_separated model core ->
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_operands_current model (machine_round_prepared_after prepared).
Proof.
  intros Hcurrent Hseparated Hprepare task instruction Hin Hphase Hi name Hname.
  destruct(machine_prepare_round_active_origin _ _ _ _ Hprepare Hin) as [Hsurvivor|[_ Hfresh]].
  2:{ destruct Hphase as [Hphase|Hphase]; rewrite Hphase in Hfresh; simpl in Hfresh; lia. }
  destruct Hsurvivor as [index [before [output [Hslot [Hadvance Hafter]]]]].
  assert(Hbefore : In (RoundActive before) (machine_round_slot_list(round_core_slots core)))
    by (eapply nth_error_In; exact Hslot).
  destruct Hphase as [Hex|Hmem].
  - destruct(machine_round_advance_ex_source _ _ _ _ _ _ _ Hadvance Hafter Hex)
      as [decoded [Hdi [Hdecoded [Hclear Eafter]]]]. subst task.
    cbn [machine_round_task_decoded round_core_task_occurrence round_core_task_operands] in Hi |- *.
    rewrite Hdecoded in Hi; inversion Hi; subst decoded.
    eapply machine_round_capture_postretirement_reads; eauto.
    apply machine_read_is_dependency. unfold machine_read_keys,machine_register_keys.
    rewrite nodup_In; apply in_map; exact Hname.
  - destruct(machine_round_advance_mem_source _ _ _ _ _ _ _ Hadvance Hafter Hmem)
      as [executed [results [Hex [Hexecuted [Heval Eafter]]]]]. subst task.
    cbn [machine_round_task_executed round_core_task_occurrence round_core_task_operands] in Hi |- *.
    rewrite Hexecuted in Hi; inversion Hi; subst executed.
    rewrite (Hcurrent before instruction Hbefore (or_introl Hex) Hexecuted name Hname).
    symmetry; eapply machine_prepare_round_ex_read_frame; eauto.
Qed.

Theorem machine_round_initial_operands_current model registers entry :
  machine_round_operands_current model (machine_round_initial model registers entry).
Proof. intros task instruction Hin; simpl in Hin; intuition discriminate. Qed.
Theorem machine_round_set_service_operands_current model core service :
  machine_round_operands_current model (machine_round_set_service core service) <->
  machine_round_operands_current model core.
Proof. reflexivity. Qed.

Lemma machine_round_admitted_buffer_evaluation model core task instruction :
  machine_round_task_admitted model core task=true -> round_core_task_phase task=RoundMEM ->
  machine_round_instruction model (round_core_task_occurrence task)=Some instruction ->
  machine_eval_concrete (Some(round_core_task_occurrence task)) (round_core_task_operands task)
    instruction=Some(round_core_task_results task).
Proof.
  unfold machine_round_task_admitted. intros Hadmitted Hphase Hi.
  apply andb_true_iff in Hadmitted as [_ Hadmitted].
  destruct(occurrence_pc (Some(round_core_task_occurrence task))); [|discriminate].
  apply andb_true_iff in Hadmitted as [_ Hadmitted]. rewrite Hi,Hphase in Hadmitted.
  apply andb_true_iff in Hadmitted as [_ Hadmitted].
  destruct(machine_eval_concrete _ _ _) as [expected|] eqn:Heval; [|discriminate].
  destruct(list_eq_dec machine_round_result_eq_dec (round_core_task_results task) expected)
    as [Heq|Hdifferent]; [now rewrite Heq|discriminate].
Qed.

Theorem machine_round_mem_current_evaluation model core task instruction :
  machine_round_core_admitted model core=true -> machine_round_operands_current model core ->
  In (RoundActive task) (machine_round_slot_list(round_core_slots core)) ->
  round_core_task_phase task=RoundMEM ->
  machine_round_instruction model (round_core_task_occurrence task)=Some instruction ->
  machine_eval_concrete (Some(round_core_task_occurrence task)) (round_core_registers core)
    instruction=Some(round_core_task_results task).
Proof.
  intros Hadmitted Hcurrent Hin Hmem Hi.
  pose proof(machine_round_admitted_slots _ _ Hadmitted) as Hslots; rewrite forallb_forall in Hslots.
  pose proof(machine_round_admitted_buffer_evaluation _ _ _ _ (Hslots _ Hin) Hmem Hi) as Heval.
  rewrite <- Heval. symmetry; apply machine_evaluation_source_extensional.
  intros name Hname; exact(Hcurrent task instruction Hin (or_intror Hmem) Hi name Hname).
Qed.

Theorem machine_round_mem_retirement_matches_current model core chosen index task instruction :
  machine_round_core_admitted model core=true -> machine_round_operands_current model core ->
  In (RoundActive task) (machine_round_slot_list(round_core_slots core)) ->
  round_core_task_phase task=RoundMEM ->
  machine_round_instruction model (round_core_task_occurrence task)=Some instruction ->
  exists results,
    machine_eval_concrete (Some(round_core_task_occurrence task)) (round_core_registers core)
      instruction=Some results /\
    machine_round_advance_slot model core chosen index (RoundActive task)=
      RoundCoreSuccess (MachineRoundSlotOutput (RoundReusable RoundOldDone)
        (Some(MachineRoundRetirement
          (retirement_registers(retirement_finish_concrete(machine_commit(round_core_registers core)results)
            (round_core_task_sequential_pc task)))
          (RoundRetireObservation (round_core_task_occurrence task) (round_core_task_sequential_pc task)
            (round_core_task_cache task))))).
Proof.
  intros Hadmitted Hcurrent Hin Hmem Hi. exists(round_core_task_results task). split.
  - eapply machine_round_mem_current_evaluation; eauto.
  - unfold machine_round_advance_slot; rewrite Hi,Hmem; reflexivity.
Qed.

Print Assumptions machine_prepare_round_preserves_operands_current.
Print Assumptions machine_round_mem_current_evaluation.
Print Assumptions machine_round_mem_retirement_matches_current.
