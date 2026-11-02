(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Simultaneously decoded live instructions reserve disjoint dependency
   sets. This local scheduling invariant follows from the actual decode guard
   and simultaneous phase updates. It is stronger than phase ordering and
   contiguous ownership, neither of which checks resource overlap. No past
   or future schedule is supplied. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineRoundCore
  MachineRoundFacts MachineRoundOrdering MachineRoundPrefix MachineOperandProvenance
  MachineBlocking MachineBlockingSoundness MachineBlockingPreservation.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_round_reservations_separated model core := forall executing pending execution memory,
  In (RoundActive executing) (machine_round_slot_list (round_core_slots core)) ->
  In (RoundActive pending) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase executing = RoundEX -> round_core_task_phase pending = RoundMEM ->
  machine_round_instruction model (round_core_task_occurrence executing) = Some execution ->
  machine_round_instruction model (round_core_task_occurrence pending) = Some memory ->
  forall key, In key (machine_dependency_keys execution) -> ~ In key (machine_dependency_keys memory).

Lemma machine_round_advance_ex_source model core chosen index before output after :
  machine_round_advance_slot model core chosen index (RoundActive before) = RoundCoreSuccess output ->
  machine_round_output_slot output = RoundActive after -> round_core_task_phase after = RoundEX ->
  exists instruction, round_core_task_phase before = RoundDI /\
    machine_round_instruction model (round_core_task_occurrence before) = Some instruction /\
    machine_round_dependencies_clear model core instruction = true /\
    after = machine_round_task_decoded core before.
Proof.
  unfold machine_round_advance_slot.
  destruct (machine_round_instruction model (round_core_task_occurrence before)) as [instruction|] eqn:Hi;
    [|discriminate].
  destruct (round_core_task_phase before) eqn:Hp;
    try destruct (machine_eval_concrete _ _ _);
    try (intros H; inversion H; subst; simpl; intros Ha; inversion Ha; subst; discriminate).
  destruct (_ && _) eqn:Hclear; intros H; inversion H; subst; simpl; intros Ha; inversion Ha; subst.
  - intros _. apply andb_true_iff in Hclear as [_ Hclear]. eauto.
  - now rewrite Hp.
Qed.

Lemma machine_round_survivor_mem_source model core after :
  machine_round_survivor model core after -> round_core_task_phase after = RoundMEM ->
  exists before, In (RoundActive before) (machine_round_slot_list (round_core_slots core)) /\
    round_core_task_phase before = RoundEX /\
    round_core_task_occurrence after = round_core_task_occurrence before.
Proof.
  intros [index [before [output [Hin [Hadvance Hafter]]]]] Hmem.
  destruct (machine_round_advance_active_shape _ _ _ _ _ _ _ Hadvance Hafter) as [Ho Hp].
  exists before. split; [eapply nth_error_In; exact Hin|]. split; [|exact Ho].
  destruct (round_core_task_phase before); try contradiction; try congruence.
  destruct Hp as [Hp|[Hp _]]; congruence.
Qed.

Theorem machine_prepare_round_reservations_separated model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_reservations_separated model (machine_round_prepared_after prepared).
Proof.
  intros Hprepare executing pending execution memory Hinex Hinmem Hex Hmem Hexecution Hmemory key Hkey Hshared.
  destruct (machine_prepare_round_active_origin _ _ _ _ Hprepare Hinex) as [Sex|[_ Pex]];
    [|rewrite Hex in Pex; simpl in Pex; lia].
  destruct (machine_prepare_round_active_origin _ _ _ _ Hprepare Hinmem) as [Smem|[_ Pmem]];
    [|rewrite Hmem in Pmem; simpl in Pmem; lia].
  destruct Sex as [index [before [output [Hslot [Hadvance Hafter]]]]].
  destruct (machine_round_advance_ex_source _ _ _ _ _ _ _ Hadvance Hafter Hex)
    as [instruction [Hp [Hi [Hclear Eafter]]]].
  subst executing. cbn [machine_round_task_decoded round_core_task_occurrence] in Hex,Hexecution.
  rewrite Hi in Hexecution. inversion Hexecution; subst instruction.
  destruct (machine_round_survivor_mem_source _ _ _ Smem Hmem) as [old [Hold [Pold Oold]]].
  rewrite Oold in Hmemory.
  apply (machine_round_clear_key_unreserved _ _ _ _ Hclear Hkey).
  unfold machine_round_reservations. apply in_flat_map. exists (RoundActive old). split; [exact Hold|].
  unfold machine_round_slot_reservations. now rewrite Pold,Hmemory.
Qed.

Theorem machine_round_initial_reservations_separated model registers entry :
  machine_round_reservations_separated model (machine_round_initial model registers entry).
Proof. intros executing pending execution memory Hin; simpl in Hin; intuition discriminate. Qed.

Theorem machine_round_set_service_reservations_separated model core service :
  machine_round_reservations_separated model (machine_round_set_service core service) <->
  machine_round_reservations_separated model core.
Proof. reflexivity. Qed.

Corollary machine_round_separated_read_write model core executing pending execution memory key :
  machine_round_reservations_separated model core ->
  In (RoundActive executing) (machine_round_slot_list (round_core_slots core)) ->
  In (RoundActive pending) (machine_round_slot_list (round_core_slots core)) ->
  round_core_task_phase executing = RoundEX -> round_core_task_phase pending = RoundMEM ->
  machine_round_instruction model (round_core_task_occurrence executing) = Some execution ->
  machine_round_instruction model (round_core_task_occurrence pending) = Some memory ->
  In key (machine_read_keys execution) -> ~ In key (machine_write_keys memory).
Proof.
  intros Hseparated Hinex Hinmem Hex Hmem Hexecute Hmemory Hread Hwrite.
  apply (Hseparated executing pending execution memory Hinex Hinmem Hex Hmem Hexecute Hmemory key).
  - now apply machine_read_is_dependency.
  - now apply machine_write_is_dependency.
Qed.

Theorem machine_begin_preserves_reservations_separated model core state :
  machine_round_reservations_separated model core ->
  machine_begin_round model core = RoundCoreSuccess state ->
  machine_round_reservations_separated model (machine_blocking_core state).
Proof.
  intros Hseparated Hbegin. destruct state as [after|after].
  - destruct (machine_round_begin_completed_preparation _ _ _ Hbegin) as [prepared [service [Hp ->]]].
    apply machine_round_set_service_reservations_separated.
    eapply machine_prepare_round_reservations_separated; eauto.
  - unfold machine_begin_round in Hbegin.
    destruct (machine_prepare_round model core) as [prepared|reason]; [|discriminate].
    destruct (machine_round_prepared_request prepared); [|discriminate].
    inversion Hbegin; subst; exact Hseparated.
Qed.

Theorem machine_resume_reservations_separated model core departure after :
  machine_resume_round model core departure = Some after ->
  machine_round_reservations_separated model after.
Proof.
  intros Hresume.
  destruct (machine_round_resume_completed_preparation _ _ _ _ Hresume) as [prepared [service [Hp ->]]].
  apply machine_round_set_service_reservations_separated.
  eapply machine_prepare_round_reservations_separated; eauto.
Qed.

Theorem machine_transition_preserves_reservations_separated model input before after :
  machine_round_reservations_separated model (machine_blocking_core before) ->
  machine_transition model input before = RoundCoreSuccess (Some after) ->
  machine_round_reservations_separated model (machine_blocking_core after).
Proof.
  destruct input as [departure|], before as [core|core]; cbn [machine_transition machine_blocking_core];
    intros Hseparated; try discriminate.
  - destruct (machine_resume_round model core departure) as [next|] eqn:Hresume; [|discriminate].
    intros H; inversion H; subst. eapply machine_resume_reservations_separated; eauto.
  - destruct (machine_begin_round model core) as [next|reason] eqn:Hbegin; [|discriminate].
    intros H; inversion H; subst. eapply machine_begin_preserves_reservations_separated; eauto.
Qed.

Theorem machine_admitted_run_preserves_reservations_separated
    model departures history core events final_history after :
  machine_round_reservations_separated model core ->
  machine_admitted_run model departures history core events final_history after ->
  machine_round_reservations_separated model after.
Proof.
  intros Hseparated Hrun. revert Hseparated. induction Hrun; intros Hseparated; [exact Hseparated|].
  apply IHHrun. destruct (machine_admitted_round_executable _ _ _ _ _ _ _ H)
    as [Hbegin|[_ [departure [_ Hresume]]]].
  - eapply machine_begin_preserves_reservations_separated with (state:=MachineBoundary middle); eauto.
  - eapply machine_resume_reservations_separated; eauto.
Qed.

Print Assumptions machine_round_advance_ex_source.
Print Assumptions machine_prepare_round_reservations_separated.
Print Assumptions machine_round_separated_read_write.
Print Assumptions machine_transition_preserves_reservations_separated.
Print Assumptions machine_admitted_run_preserves_reservations_separated.
