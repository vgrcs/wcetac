(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Executable preparation facts shared by the preservation proof. These
   decompose successful computation without assuming an admitted successor,
   reachability, a producer-origin state, or any external schedule. *)
From Stdlib Require Import List Bool QArith.
From WcetProof Require Import MachineRoundCore.
Import ListNotations.

Theorem machine_prepare_round_inputs model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  machine_round_model_admitted model = true /\
  machine_round_core_admitted model core = true /\
  machine_round_prepare_valid model core = RoundCoreSuccess prepared.
Proof.
  unfold machine_prepare_round.
  destruct (machine_round_model_admitted model) eqn:Hmodel; [|discriminate].
  destruct (machine_round_core_admitted model core) eqn:Hcore; [|discriminate].
  intros H; auto.
Qed.

Theorem machine_prepare_round_execution model core prepared :
  machine_prepare_round model core = RoundCoreSuccess prepared ->
  exists chosen issue first second third retirement,
    chosen = machine_round_reuse_index (round_core_slots core) /\
    (match chosen with Some _ => machine_round_prepare_issue model core
      | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
          (round_core_cache core) (round_core_fetch_pc core)) end) = RoundCoreSuccess issue /\
    machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
      0%nat (round_core_slot0 (round_core_slots core)) = RoundCoreSuccess first /\
    machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
      1%nat (round_core_slot1 (round_core_slots core)) = RoundCoreSuccess second /\
    machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
      2%nat (round_core_slot2 (round_core_slots core)) = RoundCoreSuccess third /\
    machine_round_retirements first second third =
      (match retirement with None => [] | Some retired => [retired] end) /\
    prepared = machine_round_publish_preparation model core chosen issue first second third retirement.
Proof.
  intros H. destruct (machine_prepare_round_inputs _ _ _ H) as [_ [_ Hvalid]].
  unfold machine_round_prepare_valid in Hvalid.
  remember (machine_round_reuse_index (round_core_slots core)) as chosen.
  destruct (match chosen with Some _ => machine_round_prepare_issue model core
    | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
        (round_core_cache core) (round_core_fetch_pc core)) end) as [issue|reason] eqn:Hissue;
    [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    0%nat (round_core_slot0 (round_core_slots core))) as [first|reason] eqn:Hfirst; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    1%nat (round_core_slot1 (round_core_slots core))) as [second|reason] eqn:Hsecond; [|discriminate].
  destruct (machine_round_advance_slot model core (machine_round_decode_index (round_core_slots core))
    2%nat (round_core_slot2 (round_core_slots core))) as [third|reason] eqn:Hthird; [|discriminate].
  destruct (machine_round_retirements first second third) as [|retired rest] eqn:Hretired.
  - inversion Hvalid; subst prepared.
    exists chosen,issue,first,second,third,None; repeat split; assumption || reflexivity.
  - destruct rest; [|discriminate]. inversion Hvalid; subst prepared.
    exists chosen,issue,first,second,third,(Some retired); repeat split; assumption || reflexivity.
Qed.

Theorem machine_round_admitted_registers model core :
  machine_round_core_admitted model core = true ->
  machine_round_file_admitted (round_core_registers core) = true.
Proof. unfold machine_round_core_admitted. rewrite !andb_true_iff. tauto. Qed.

Theorem machine_round_admitted_slots model core :
  machine_round_core_admitted model core = true ->
  forallb (machine_round_slot_admitted model core)
    (machine_round_slot_list (round_core_slots core)) = true.
Proof. unfold machine_round_core_admitted. rewrite !andb_true_iff. tauto. Qed.

Print Assumptions machine_prepare_round_inputs.
Print Assumptions machine_prepare_round_execution.
