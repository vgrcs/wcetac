(* SPDX-License-Identifier: BSD-3-Clause
   Initial phase inventory for residual ordinary scheduling. A seed describes
   the current live tasks, not a fictitious executed prefix. Initial EX/MEM
   tasks need no supplied decode timestamp; their remaining progress is fixed
   by their phase. This interface does not yet prove two-schedule domination. *)
From Stdlib Require Import List Bool Arith Lia.
From WcetProof Require Import RegisterIdentity MachineInstructions MachineOwnership
  MachineRoundCore MachineRoundFacts MachineRoundStructure MachineRoundOrdering
  MachineRoundPrefix MachineRoundOwnership MachineRoundPreservation.
Import ListNotations.
Local Open Scope nat_scope.

Definition machine_residual_seed_entry := (nat * machine_round_phase)%type.
Definition machine_residual_slot slot : list machine_residual_seed_entry :=
  match slot with
  | RoundReusable _ => []
  | RoundActive task => [(machine_round_task_serial task, round_core_task_phase task)] end.
Definition machine_residual_seed core :=
  flat_map machine_residual_slot (machine_round_slot_list (round_core_slots core)).
Definition machine_residual_seed_interval (seed : list machine_residual_seed_entry) retired issued :=
  retired <= issued /\ forall serial,
    (exists phase, In (serial,phase) seed) <-> retired <= serial /\ serial < issued.

(* A live undecoded task is ready now (DI) or after one completed round (FI).
   Already decoded instructions instead have a residual retirement round:
   MEM retires in the first completed round, EX in the following round. *)
Definition machine_residual_decode_ready phase : option nat :=
  match phase with RoundMissFI => Some 1 | RoundDI => Some 0 | _ => None end.
Definition machine_residual_retirement_round phase : option nat :=
  match phase with RoundMEM => Some 0 | RoundEX => Some 1 | _ => None end.

Lemma machine_residual_seed_member core serial phase :
  In (serial,phase) (machine_residual_seed core) <-> exists task,
    In (RoundActive task) (machine_round_slot_list (round_core_slots core)) /\
    machine_round_task_serial task = serial /\ round_core_task_phase task = phase.
Proof.
  unfold machine_residual_seed. rewrite in_flat_map. split.
  - intros [slot [Hin Hentry]]. destruct slot as [reuse|task]; [contradiction|].
    simpl in Hentry. destruct Hentry as [Hentry|Hentry]; [|contradiction].
    inversion Hentry; subst. exists task. auto.
  - intros [task [Hin [Hserial Hphase]]]. exists (RoundActive task). split; [exact Hin|].
    simpl. left. now rewrite Hserial,Hphase.
Qed.
Lemma machine_residual_seed_ids core :
  map fst (machine_residual_seed core) =
  flat_map machine_round_slot_id (machine_round_slot_list (round_core_slots core)).
Proof.
  unfold machine_residual_seed. generalize (machine_round_slot_list (round_core_slots core)).
  intro slots. induction slots as [|[reuse|task] slots IH]; simpl; unfold machine_round_task_serial in *; congruence.
Qed.
Theorem machine_residual_seed_unique model core :
  machine_round_core_admitted model core = true ->
  NoDup (map fst (machine_residual_seed core)).
Proof.
  intro Hadmitted. rewrite machine_residual_seed_ids. apply frame_nodupb_spec.
  unfold machine_round_core_admitted in Hadmitted. rewrite !andb_true_iff in Hadmitted. tauto.
Qed.
Theorem machine_residual_seed_owns_interval core retired :
  machine_round_live_interval core retired ->
  machine_residual_seed_interval (machine_residual_seed core) retired (round_core_next_issue core).
Proof.
  intros [Hbound Hlive]. split; [exact Hbound|]. intro serial; rewrite <- Hlive.
  split.
  - intros [phase Hin]. apply machine_residual_seed_member in Hin as [task [Hin [Hserial _]]].
    exists task; auto.
  - intros [task [Hin Hserial]]. exists (round_core_task_phase task).
    apply machine_residual_seed_member. exists task; auto.
Qed.
Theorem machine_residual_seed_phase_order core older younger olderphase youngerphase :
  machine_round_ordered core ->
  In (older,olderphase) (machine_residual_seed core) ->
  In (younger,youngerphase) (machine_residual_seed core) -> older < younger ->
  machine_round_phase_rank youngerphase <= machine_round_phase_rank olderphase.
Proof.
  intros Horder Hold Hyoung Hlt.
  apply machine_residual_seed_member in Hold as [ot [Hot [Eot Pot]]].
  apply machine_residual_seed_member in Hyoung as [yt [Hyt [Eyt Pyt]]].
  subst older younger olderphase youngerphase. exact (Horder ot yt Hot Hyt Hlt).
Qed.
Theorem machine_residual_seed_service_independent core service :
  machine_residual_seed (machine_round_set_service core service) = machine_residual_seed core.
Proof. reflexivity. Qed.

(* The first residual retirement is derived from the actual preparation. No
   selected successor, timing schedule or producer fact is a premise. *)
Theorem machine_residual_first_retirement model core prepared serial :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  (In (serial,RoundMEM) (machine_residual_seed core) <->
   exists occurrence, In occurrence (machine_round_observed_retires prepared) /\
     occurrence_number occurrence = serial).
Proof.
  intro Hprepare. split.
  - intro Hentry. apply machine_residual_seed_member in Hentry as [task [Hin [Hserial Hphase]]].
    exists (round_core_task_occurrence task). split; [|exact Hserial].
    apply (proj2 (machine_round_observed_retire_source _ _ _ _ Hprepare)).
    exists task; auto.
  - intros [occurrence [Hin Hserial]].
    destruct (proj1 (machine_round_observed_retire_source _ _ _ _ Hprepare) Hin)
      as [task [Htask [Hphase Hoccurrence]]].
    apply machine_residual_seed_member. exists task. split; [exact Htask|].
    split; [unfold machine_round_task_serial; congruence|exact Hphase].
Qed.

Print Assumptions machine_residual_seed_unique.
Print Assumptions machine_residual_seed_owns_interval.
Print Assumptions machine_residual_first_retirement.

Theorem machine_residual_unconditional_phase_progress model core prepared serial phase next :
  (phase = RoundMissFI /\ next = RoundDI) \/ (phase = RoundEX /\ next = RoundMEM) ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In (serial,phase) (machine_residual_seed core) ->
  In (serial,next) (machine_residual_seed (machine_round_prepared_after prepared)).
Proof.
  intros Hprogress Hprepare Hentry.
  apply machine_residual_seed_member in Hentry as [task [Hin [Hserial Hphase]]].
  apply In_nth_error in Hin as [index Hslot].
  destruct (machine_round_prepare_advance_at _ _ _ _ _ Hprepare Hslot) as [output Hadvance].
  assert (Hnonmem : round_core_task_phase task <> RoundMEM) by
    (rewrite Hphase; destruct Hprogress as [[-> _]|[-> _]]; discriminate).
  destruct (machine_round_advance_nonmem_active _ _ _ _ _ _ Hadvance Hnonmem)
    as [after [Hafter Hoccurrence]].
  pose proof (machine_round_active_advance_visible _ _ _ _ _ _ Hprepare Hslot Hadvance) as Hvisible.
  rewrite Hafter in Hvisible. apply machine_residual_seed_member. exists after.
  split; [eapply nth_error_In; exact Hvisible|]. split.
  - unfold machine_round_task_serial in *; now rewrite Hoccurrence.
  - destruct (machine_round_advance_active_shape _ _ _ _ _ _ _ Hadvance Hafter) as [_ Hshape].
    rewrite Hphase in Hshape. destruct Hprogress as [[-> ->]|[-> ->]]; exact Hshape.
Qed.
Theorem machine_residual_ex_retires_second model core first second serial :
  machine_prepare_round model core = RoundCoreSuccess first ->
  machine_prepare_round model (machine_round_prepared_after first) = RoundCoreSuccess second ->
  In (serial,RoundEX) (machine_residual_seed core) ->
  exists occurrence, In occurrence (machine_round_observed_retires second) /\
    occurrence_number occurrence = serial.
Proof.
  intros Hfirst Hsecond Hentry. apply (proj1 (machine_residual_first_retirement _ _ _ _ Hsecond)).
  eapply machine_residual_unconditional_phase_progress; [right; split; reflexivity|exact Hfirst|exact Hentry].
Qed.
Print Assumptions machine_residual_unconditional_phase_progress.
Print Assumptions machine_residual_ex_retires_second.

Theorem machine_residual_seed_phase_unique model core serial first second :
  machine_round_core_admitted model core = true ->
  In (serial,first) (machine_residual_seed core) ->
  In (serial,second) (machine_residual_seed core) -> first = second.
Proof.
  intros Hadmitted Hfirst Hsecond.
  apply machine_residual_seed_member in Hfirst as [firstTask [Hfirst [Sfirst Pfirst]]].
  apply machine_residual_seed_member in Hsecond as [secondTask [Hsecond [Ssecond Psecond]]].
  assert (firstTask=secondTask) by (eapply machine_round_admitted_serial_unique; eauto; congruence).
  congruence.
Qed.
Theorem machine_residual_nonmem_not_retired_first model core prepared serial phase :
  machine_round_core_admitted model core = true ->
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  In (serial,phase) (machine_residual_seed core) -> phase <> RoundMEM ->
  ~ exists occurrence, In occurrence (machine_round_observed_retires prepared) /\
      occurrence_number occurrence = serial.
Proof.
  intros Hadmitted Hprepare Hentry Hphase Hretire. apply Hphase.
  eapply machine_residual_seed_phase_unique; [exact Hadmitted|exact Hentry|].
  apply (proj2 (machine_residual_first_retirement _ _ _ _ Hprepare)); exact Hretire.
Qed.
Print Assumptions machine_residual_seed_phase_unique.
Print Assumptions machine_residual_nonmem_not_retired_first.
