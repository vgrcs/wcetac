(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Actual simultaneous MEM/EX execution preserves used operand values.
   Buffer self-consistency alone admits stale sources; separation is needed
   to keep current operands stable across another instruction's retirement. *)
From Stdlib Require Import List Bool ZArith QArith.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions MachineRetirement
  LRSemantics MachineRoundCore MachineRoundReservations MachineOperandInvariant
  MachineOperandProvenanceTests.
Import ListNotations.
Local Open Scope Z_scope.

Definition moi_ex := MachineRoundTask (InstructionOccurrence 1 4) 8 RoundEX
  mop_registers [] (fun _=>None).
Definition moi_core := MachineRoundCore mop_registers 8
  (MachineRoundSlots (RoundActive mop_mem) (RoundActive moi_ex) (RoundReusable RoundReady))
  2 0 (fun _=>None) (lr_service_initial 1).
Definition moi_prepared instruction := match machine_prepare_round (mop_model instruction) moi_core with
  | RoundCoreSuccess prepared=>prepared | _=>MachineRoundPrepared moi_core moi_core None [] end.
Definition moi_after instruction := machine_round_prepared_after(moi_prepared instruction).
Definition moi_mem instruction := match round_core_slot1(round_core_slots(moi_after instruction)) with
  | RoundActive task=>task | _=>moi_ex end.

Example moi_initial_current model registers entry :
  machine_round_operands_current model (machine_round_initial model registers entry).
Proof. apply machine_round_initial_operands_current. Qed.

Lemma moi_incoming_current instruction :
  machine_round_operands_current (mop_model instruction) moi_core.
Proof.
  intros task decoded Hin Hphase Hi name Hname.
  cbn [moi_core round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2] in Hin.
  destruct Hin as [Htask|[Htask|[Himpossible|Himpossible]]]; try contradiction; try discriminate;
    inversion Htask; subst task; reflexivity.
Qed.

Example moi_actual_ex_mem_prepare :
  machine_round_core_admitted (mop_model mop_new) moi_core=true /\
  machine_prepare_round (mop_model mop_new) moi_core=RoundCoreSuccess(moi_prepared mop_new).
Proof. vm_compute; split; reflexivity. Qed.

Lemma moi_new_reservations_separated :
  machine_round_reservations_separated (mop_model mop_new) moi_core.
Proof.
  intros executing pending execution memory Hinex Hinmem Hex Hmem Hi Hm key Hkey.
  cbn [moi_core round_core_slots machine_round_slot_list round_core_slot0 round_core_slot1 round_core_slot2] in Hinex,Hinmem.
  destruct Hinex as [He|[He|[He|He]]]; try contradiction; try discriminate;
    inversion He; subst executing; try discriminate.
  destruct Hinmem as [Hmemb|[Hmemb|[Hmemb|Hmemb]]]; try contradiction; try discriminate;
    inversion Hmemb; subst pending; try discriminate.
  vm_compute in Hi,Hm; inversion Hi; inversion Hm; subst execution memory.
  vm_compute in Hkey |- *. intuition congruence.
Qed.

Example moi_ex_mem_lifetime_preserved :
  machine_round_operands_current (mop_model mop_new) (moi_after mop_new).
Proof.
  eapply machine_prepare_round_preserves_operands_current.
  - apply moi_incoming_current.
  - exact moi_new_reservations_separated.
  - exact (proj2 moi_actual_ex_mem_prepare).
Qed.

Example moi_irrelevant_snapshot_entry_can_stay_stale :
  register_read (round_core_task_operands(moi_mem mop_new)) SL=3 /\
  register_read (round_core_registers(moi_after mop_new)) R10=7 /\
  machine_read_concrete (Some(round_core_task_occurrence(moi_mem mop_new)))
    (round_core_task_operands(moi_mem mop_new)) R1=Some 5 /\
  machine_read_concrete (Some(round_core_task_occurrence(moi_mem mop_new)))
    (round_core_registers(moi_after mop_new)) R1=Some 5.
Proof. vm_compute; repeat split; reflexivity. Qed.

Example moi_mem_buffer_equals_current_instruction :
  machine_eval_concrete (Some(round_core_task_occurrence(moi_mem mop_new)))
    (round_core_registers(moi_after mop_new)) mop_new=Some(round_core_task_results(moi_mem mop_new)).
Proof.
  eapply machine_round_mem_current_evaluation with (model:=mop_model mop_new).
  - vm_compute; reflexivity.
  - exact moi_ex_mem_lifetime_preserved.
  - right; left; reflexivity.
  - reflexivity.
  - reflexivity.
Qed.

Example moi_current_retirement_commits_result_and_sequential_pc :
  machine_round_advance_slot (mop_model mop_new) (moi_after mop_new) None 1 (RoundActive(moi_mem mop_new))=
    RoundCoreSuccess(MachineRoundSlotOutput (RoundReusable RoundOldDone)
      (Some(MachineRoundRetirement
        (register_write(machine_commit(round_core_registers(moi_after mop_new))[(R0,6)])R15 8)
        (RoundRetireObservation (InstructionOccurrence 1 4) 8 (fun _=>None))))).
Proof. vm_compute; reflexivity. Qed.

Example moi_alias_overlap_exposes_missing_separation :
  machine_round_core_admitted (mop_model mop_alias_read) moi_core=true /\
  machine_round_operands_current (mop_model mop_alias_read) moi_core /\
  ~ machine_round_reservations_separated (mop_model mop_alias_read) moi_core.
Proof.
  split; [vm_compute; reflexivity|]. split; [apply moi_incoming_current|].
  intros Hsep. apply(Hsep moi_ex mop_mem mop_alias_read mop_old
    (or_intror(or_introl eq_refl)) (or_introl eq_refl) eq_refl eq_refl eq_refl eq_refl 10%nat);
    vm_compute; auto.
Qed.

Example moi_omitting_separation_loses_source_freshness :
  ~ machine_round_operands_current (mop_model mop_alias_read) (moi_after mop_alias_read).
Proof.
  intros Hcurrent.
  specialize(Hcurrent (moi_mem mop_alias_read) mop_alias_read
    (or_intror(or_introl eq_refl)) (or_intror eq_refl) eq_refl R10 (or_introl eq_refl)).
  vm_compute in Hcurrent; discriminate.
Qed.

Example moi_bad_overlap_has_stale_result :
  round_core_task_results(moi_mem mop_alias_read)=[(R0,3)] /\
  machine_eval_concrete (Some(InstructionOccurrence 1 4))
    (round_core_registers(moi_after mop_alias_read)) mop_alias_read=Some[(R0,7)].
Proof. vm_compute; split; reflexivity. Qed.

Definition moi_stale := MachineRoundTask (InstructionOccurrence 0 4) 8 RoundEX
  (fun _=>0) [] (fun _=>None).
Definition moi_stale_core := MachineRoundCore mop_registers 8
  (MachineRoundSlots (RoundActive moi_stale) (RoundReusable RoundReady) (RoundReusable RoundReady))
  1 0 (fun _=>None) (lr_service_initial 1).
Example moi_core_admission_does_not_establish_operands :
  machine_round_core_admitted (mop_model mop_new) moi_stale_core=true /\
  ~ machine_round_operands_current (mop_model mop_new) moi_stale_core.
Proof.
  split; [vm_compute; reflexivity|]. intros Hcurrent.
  specialize(Hcurrent moi_stale mop_new (or_introl eq_refl) (or_introl eq_refl) eq_refl R1 (or_introl eq_refl)).
  vm_compute in Hcurrent; discriminate.
Qed.

Example moi_pc_operand_uses_occurrence_through_execution :
  register_read (round_core_registers(moi_after mop_pc_read)) PC=4 /\
  machine_read_concrete (Some(round_core_task_occurrence(moi_mem mop_pc_read)))
    (round_core_task_operands(moi_mem mop_pc_read)) PC=Some 8 /\
  machine_read_concrete (Some(round_core_task_occurrence(moi_mem mop_pc_read)))
    (round_core_registers(moi_after mop_pc_read)) R15=Some 8 /\
  round_core_task_results(moi_mem mop_pc_read)=[(R0,8)].
Proof. vm_compute; repeat split; reflexivity. Qed.

Print Assumptions moi_ex_mem_lifetime_preserved.
Print Assumptions moi_mem_buffer_equals_current_instruction.
Print Assumptions moi_omitting_separation_loses_source_freshness.
