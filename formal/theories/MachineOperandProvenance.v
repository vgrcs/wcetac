(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Local operand provenance at simultaneous decode/retirement. A successful
   dependency check protects exactly the current instruction's source keys
   from all simultaneous explicit retirement writes. PC operands are read
   from their immutable occurrence, not from the retired PC register.
   Irrelevant captured keys may differ. This theorem is a local bridge, not
   complete sequential architectural or snapshot provenance. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  MachineRoundCore MachineRoundFacts.
Import ListNotations.
Local Open Scope Z_scope.

Lemma machine_round_clear_key_unreserved model core instruction key :
  machine_round_dependencies_clear model core instruction=true ->
  In key (machine_dependency_keys instruction) ->
  ~In key (machine_round_reservations model core).
Proof.
  unfold machine_round_dependencies_clear; rewrite forallb_forall.
  intros Hclear Hkey Hreserved. specialize(Hclear key Hkey).
  apply negb_true_iff in Hclear.
  assert (Hexists : existsb (Nat.eqb key) (machine_round_reservations model core)=true).
  { apply existsb_exists; exists key; split; [exact Hreserved|apply Nat.eqb_refl]. }
  congruence.
Qed.

Lemma machine_round_mem_write_reserved model core task instruction key :
  In (RoundActive task) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase task=RoundMEM ->
  machine_round_instruction model (round_core_task_occurrence task)=Some instruction ->
  In key (machine_write_keys instruction) -> In key (machine_round_reservations model core).
Proof.
  intros Hin Hphase Hi Hkey. unfold machine_round_reservations.
  apply in_flat_map; exists(RoundActive task); split; [exact Hin|].
  unfold machine_round_slot_reservations; rewrite Hphase,Hi.
  now apply machine_write_is_dependency.
Qed.

Lemma machine_round_retirement_source model core chosen index slot output retired :
  machine_round_advance_slot model core chosen index slot=RoundCoreSuccess output ->
  machine_round_output_retirement output=Some retired ->
  exists task instruction,
    slot=RoundActive task /\ round_core_task_phase task=RoundMEM /\
    machine_round_instruction model (round_core_task_occurrence task)=Some instruction /\
    machine_round_retired_registers retired=
      register_write (machine_commit (round_core_registers core) (round_core_task_results task))
        R15 (word_wrap (round_core_task_sequential_pc task)).
Proof.
  destruct slot as [reuse|task]; cbn [machine_round_advance_slot].
  - intros H; inversion H; intros; discriminate.
  - destruct(machine_round_instruction model (round_core_task_occurrence task)) as [instruction|] eqn:Hi;
      [|discriminate].
    destruct(round_core_task_phase task) eqn:Hphase;
      try(intros H; inversion H; intros; discriminate).
    + destruct(machine_eval_concrete _ _ _); [|discriminate].
      intros H; inversion H; intros; discriminate.
    + intros H; inversion H; intros Hr; inversion Hr; subst retired.
      exists task,instruction; repeat split; assumption || reflexivity.
Qed.

Theorem machine_round_retirement_dependency_frame model core chosen index slot output retired instruction key :
  machine_round_slot_admitted model core slot=true ->
  In slot (machine_round_slot_list (round_core_slots core)) ->
  machine_round_dependencies_clear model core instruction=true ->
  In key (machine_dependency_keys instruction) -> key<>register_key R15 ->
  machine_round_advance_slot model core chosen index slot=RoundCoreSuccess output ->
  machine_round_output_retirement output=Some retired ->
  machine_round_retired_registers retired key=round_core_registers core key.
Proof.
  intros Hadmitted Hin Hclear Hkey Hnotpc Hadvance Hretired.
  destruct(machine_round_retirement_source _ _ _ _ _ _ _ Hadvance Hretired)
    as[task[retiring[Hslot[Hphase[Hi Hfile]]]]]. subst slot.
  cbn [machine_round_slot_admitted] in Hadmitted.
  pose proof(machine_round_admitted_buffer_writes _ _ _ _ Hadmitted Hphase Hi) as Hwrites.
  rewrite Hfile. unfold register_write.
  assert(Hpc : Nat.eqb key (register_key R15)=false) by (apply Nat.eqb_neq; exact Hnotpc).
  rewrite Hpc; apply machine_commit_frame.
  replace (map (fun result=>register_key(fst result)) (round_core_task_results task)) with
    (map register_key (map fst (round_core_task_results task))) by (rewrite map_map; reflexivity).
  rewrite Hwrites. intros Hwritten.
  apply(machine_round_clear_key_unreserved _ _ _ _ Hclear Hkey).
  eapply machine_round_mem_write_reserved; eauto.
  unfold machine_write_keys,machine_register_keys; rewrite nodup_In; exact Hwritten.
Qed.

Theorem machine_prepare_round_dependency_frame model core prepared instruction key :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_dependencies_clear model core instruction=true ->
  In key (machine_dependency_keys instruction) -> key<>register_key R15 ->
  round_core_registers (machine_round_prepared_after prepared) key=round_core_registers core key.
Proof.
  intros Hprepare Hclear Hkey Hnotpc.
  pose proof(proj1(proj2(machine_prepare_round_inputs _ _ _ Hprepare))) as Hadmitted.
  pose proof(machine_round_admitted_slots _ _ Hadmitted) as Hslots; rewrite forallb_forall in Hslots.
  destruct(machine_prepare_round_execution _ _ _ Hprepare)
    as[chosen[issue[first[second[third[retirement
      [Hchosen[Hissue[Hfirst[Hsecond[Hthird[Hretired Hpub]]]]]]]]]]]].
  assert(Hframes : Forall(fun retired=>machine_round_retired_registers retired key=round_core_registers core key)
    (machine_round_retirements first second third)).
  { unfold machine_round_retirements; rewrite !Forall_app; repeat split.
    - destruct(machine_round_output_retirement first) as [r|] eqn:Hr; constructor; [|constructor].
      eapply machine_round_retirement_dependency_frame with (output:=first) (index:=0%nat)
        (slot:=round_core_slot0 (round_core_slots core)); eauto;
        apply Hslots || idtac; unfold machine_round_slot_list; simpl; auto.
    - destruct(machine_round_output_retirement second) as [r|] eqn:Hr; constructor; [|constructor].
      eapply machine_round_retirement_dependency_frame with (output:=second) (index:=1%nat)
        (slot:=round_core_slot1 (round_core_slots core)); eauto;
        apply Hslots || idtac; unfold machine_round_slot_list; simpl; auto.
    - destruct(machine_round_output_retirement third) as [r|] eqn:Hr; constructor; [|constructor].
      eapply machine_round_retirement_dependency_frame with (output:=third) (index:=2%nat)
        (slot:=round_core_slot2 (round_core_slots core)); eauto;
        apply Hslots || idtac; unfold machine_round_slot_list; simpl; auto. }
  rewrite Hpub. cbn [machine_round_publish_preparation machine_round_prepared_after round_core_registers].
  destruct retirement as [retired|]; [|reflexivity].
  rewrite Hretired in Hframes; inversion Hframes; assumption.
Qed.

Lemma machine_round_capture_reads core occurrence name :
  machine_read_concrete (Some occurrence) (machine_round_capture core occurrence) name =
    machine_read_concrete (Some occurrence) (round_core_registers core) name.
Proof.
  unfold machine_read_concrete; destruct(register_eqb name CPSR); [reflexivity|].
  destruct(register_eqb name R15) eqn:Hpc; [reflexivity|].
  unfold machine_round_capture. destruct(occurrence_pc (Some occurrence)); [|reflexivity].
  unfold register_read,register_write. unfold register_eqb in Hpc; now rewrite Hpc.
Qed.

Theorem machine_prepare_round_read_dependency_frame model core prepared instruction occurrence name :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_dependencies_clear model core instruction=true ->
  In (register_key name) (machine_dependency_keys instruction) ->
  machine_read_concrete occurrence (round_core_registers (machine_round_prepared_after prepared)) name =
    machine_read_concrete occurrence (round_core_registers core) name.
Proof.
  intros Hprepare Hclear Hkey. unfold machine_read_concrete.
  destruct(register_eqb name CPSR); [reflexivity|].
  destruct(register_eqb name R15) eqn:Hpc; [reflexivity|].
  unfold register_read; f_equal. eapply machine_prepare_round_dependency_frame; eauto.
  unfold register_eqb in Hpc; apply Nat.eqb_neq; exact Hpc.
Qed.

Theorem machine_round_capture_postretirement_reads model core prepared instruction occurrence name :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_dependencies_clear model core instruction=true ->
  In (register_key name) (machine_dependency_keys instruction) ->
  machine_read_concrete (Some occurrence) (machine_round_capture core occurrence) name =
    machine_read_concrete (Some occurrence) (round_core_registers (machine_round_prepared_after prepared)) name.
Proof.
  intros Hprepare Hclear Hkey; rewrite machine_round_capture_reads.
  symmetry; eapply machine_prepare_round_read_dependency_frame; eauto.
Qed.

Lemma machine_evaluation_source_extensional occurrence first second instruction :
  (forall name, In name (machine_source_names instruction) ->
    machine_read_concrete occurrence first name=machine_read_concrete occurrence second name) ->
  machine_eval_concrete occurrence first instruction=machine_eval_concrete occurrence second instruction.
Proof.
  intros Hreads; unfold machine_eval_concrete.
  destruct(machine_numeric_admitted instruction); [|reflexivity].
  destruct instruction; cbn [machine_source_names] in Hreads;
    try destruct rhs; try destruct source; cbn [machine_operand_concrete machine_operand_names] in Hreads |- *;
    repeat match goal with
    | |- context [machine_read_concrete occurrence first ?name] =>
        rewrite(Hreads name ltac:(simpl; auto))
    end; reflexivity.
Qed.

Theorem machine_round_capture_postretirement_evaluation model core prepared instruction occurrence :
  machine_prepare_round model core=RoundCoreSuccess prepared ->
  machine_round_dependencies_clear model core instruction=true ->
  machine_eval_concrete (Some occurrence) (machine_round_capture core occurrence) instruction =
    machine_eval_concrete (Some occurrence) (round_core_registers (machine_round_prepared_after prepared)) instruction.
Proof.
  intros Hprepare Hclear. apply machine_evaluation_source_extensional.
  intros name Hname. eapply machine_round_capture_postretirement_reads; eauto.
  apply machine_read_is_dependency. unfold machine_read_keys,machine_register_keys.
  rewrite nodup_In; apply in_map; exact Hname.
Qed.

Print Assumptions machine_prepare_round_dependency_frame.
Print Assumptions machine_round_capture_postretirement_reads.
Print Assumptions machine_round_capture_postretirement_evaluation.
