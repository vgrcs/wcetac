(* SPDX-License-Identifier: BSD-3-Clause
   Register protection in the unified CFG round. The shared resource check
   protects decode against simultaneous retirement. Full operand lifetime also
   needs preservation of separation between already decoded tasks. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
 AssemblyValueSemantics AssemblyOrderSemantics MachineRoundCore ComparisonRound
 CfgRound CfgCollectingSound MachineOperandProvenance.
Import ListNotations.
Lemma cfg_order_dependency_frame program state next ins occupied key :
 program (order_pc state)=Some ins -> comparison_round_keys ins=Some occupied ->
 order_next program state=Some next -> ~ In key occupied ->
 loop_registers (order_core next) key=loop_registers (order_core state) key.
Proof.
 intros Hlookup Hkeys Hnext Hfree. unfold order_next in Hnext. rewrite Hlookup in Hnext.
 destruct ins as [base|condition target]; [|inversion Hnext; reflexivity].
 destruct base; cbn [comparison_round_keys order_comparison comparison_round_numeric] in Hkeys;
 cbn [loop_next order_after order_comparison] in Hnext;
 try (inversion Hnext; reflexivity).
 all: try (destruct (loop_regular destination && loop_regular source) eqn:Hregular; [|discriminate]).
 all: try (destruct (loop_regular source); [|discriminate]).
 all: inversion Hkeys; subst occupied; inversion Hnext; subst next; simpl.
 all: try reflexivity.
 all: unfold register_write; destruct (Nat.eqb key (register_key destination)) eqn:Heq; [|reflexivity].
 all: apply Nat.eqb_eq in Heq; subst key; exfalso; apply Hfree;
 unfold machine_dependency_keys,machine_register_keys; rewrite nodup_In; simpl; auto.
Qed.
Lemma cfg_retirement_source program model state core index next retired :
 cfg_retirement program model state core index=Some (next,retired) ->
 exists task, nth_error (machine_round_slot_list (round_core_slots core)) index=Some (RoundActive task) /\
 round_core_task_phase task=RoundMEM /\
 order_pc state=occurrence_address (round_core_task_occurrence task).
Proof.
 unfold cfg_retirement.
 destruct (nth_error (machine_round_slot_list (round_core_slots core)) index) as [[reuse|task]|] eqn:Hslot; try discriminate.
 destruct (machine_round_phase_eqb (round_core_task_phase task) RoundMEM &&
 MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core) &&
 Z.eqb (order_pc state) (occurrence_address (round_core_task_occurrence task))) eqn:Hg; try discriminate.
 intros _. apply andb_true_iff in Hg as [Hg Hpc]. apply andb_true_iff in Hg as [Hp _].
 apply Z.eqb_eq in Hpc. exists task. split; [reflexivity|]. split; [|exact Hpc].
 destruct (round_core_task_phase task); discriminate || reflexivity.
Qed.
Theorem cfg_retirement_dependency_frame program model state core index next retired keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers (order_core state) k) ->
 comparison_round_clear program core keys=true -> In key keys -> (key<15)%nat ->
 cfg_retirement program model state core index=Some (next,retired) ->
 machine_round_retired_registers retired key=round_core_registers core key.
Proof.
 intros Hcoherent Hclear Hkey Hgp Hretire.
 destruct (cfg_retirement_source program model state core index next retired Hretire)
 as [task [Hslot [Hphase Hpc]]].
 assert (Hin:In (RoundActive task) (machine_round_slot_list (round_core_slots core)))
 by (eapply nth_error_In; exact Hslot).
 pose proof Hclear as Hchecked. unfold comparison_round_clear in Hchecked.
 apply forallb_forall with (x:=RoundActive task) in Hchecked; auto.
 unfold comparison_round_reservations in Hchecked. rewrite Hphase in Hchecked.
 destruct (program (occurrence_address (round_core_task_occurrence task))) as [ins|] eqn:Hlookup; try discriminate.
 destruct (comparison_round_keys ins) as [occupied|] eqn:Hkeys; try discriminate.
 assert (Hfree:~In key occupied).
 { eapply comparison_round_clear_excludes; eauto.
   unfold comparison_round_reservations; rewrite Hphase,Hlookup,Hkeys; reflexivity. }
 rewrite (@cfg_retirement_gp_coherent program model state core index next retired Hcoherent Hretire key Hgp), Hcoherent by exact Hgp.
 eapply cfg_order_dependency_frame; eauto using cfg_retirement_architectural.
 rewrite Hpc; exact Hlookup.
 exact (@cfg_retirement_architectural program model state core index next retired Hretire).
Qed.
Theorem cfg_prepare_dependency_frame program parameters state core published prepared keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers (order_core state) k) ->
 comparison_round_clear program core keys=true -> In key keys -> (key<15)%nat ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 round_core_registers (machine_round_prepared_after prepared) key=round_core_registers core key.
Proof.
 intros Hcoherent Hclear Hkey Hgp. unfold cfg_prepare.
 destruct (match cfg_selected_control program state core with None=>true | Some index=>
 match nth_error (machine_round_slot_list (round_core_slots core)) index with
 | Some (RoundActive task)=>MachineComparisonCommit.comparison_retirement_oldest task (round_core_slots core)
 | _=>false end end); try discriminate.
 destruct (machine_round_find_slot cfg_mem (machine_round_slot_list (round_core_slots core)) 0) as [index|].
 - destruct (cfg_retirement program (comparison_round_model program parameters) state core index) as [[next retired]|] eqn:Hr; try discriminate.
   intro H. rewrite (@cfg_assemble_registers program _ state core next (Some index) (Some retired) _ published prepared H).
   eapply cfg_retirement_dependency_frame; eauto.
 - intro H. rewrite (@cfg_assemble_registers program _ state core state None None _ published prepared H). reflexivity.
Qed.
Lemma cfg_capture_regular core occurrence key : (key<15)%nat ->
 machine_round_capture core occurrence key=round_core_registers core key.
Proof.
 intro Hkey. unfold machine_round_capture. destruct (occurrence_pc (Some occurrence)); [|reflexivity].
 unfold register_write; replace (register_key R15) with 15%nat by reflexivity. destruct (Nat.eqb key 15) eqn:E; [apply Nat.eqb_eq in E; lia|reflexivity].
Qed.
Theorem cfg_capture_after_simultaneous_retirement program parameters state core published prepared keys key occurrence :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers (order_core state) k) ->
 comparison_round_clear program core keys=true -> In key keys -> (key<15)%nat ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 machine_round_capture core occurrence key=round_core_registers (machine_round_prepared_after prepared) key.
Proof.
 intros Hcoherent Hclear Hkey Hgp Hstep. rewrite cfg_capture_regular by exact Hgp.
 symmetry. eapply cfg_prepare_dependency_frame; eauto.
Qed.

(* Extract the actual successful decode guard; it is not supplied as evidence. *)
Lemma cfg_base_decode_source program model core decode index before base output after :
 round_core_task_phase before=RoundDI ->
 comparison_round_base_stage program model core decode index before base=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> round_core_task_phase after=RoundEX ->
 exists keys, comparison_round_keys (OrderBase base)=Some keys /\
 comparison_round_clear program core keys=true /\ after=machine_round_task_decoded core before.
Proof.
 intro Hphase. unfold comparison_round_base_stage.
 destruct (comparison_round_keys (OrderBase base)) as [keys|] eqn:Hkeys; try discriminate.
 destruct (order_comparison base); [unfold comparison_round_comparison_stage|]; rewrite Hphase.
 all: destruct (machine_round_chosen decode index && comparison_round_clear program core keys) eqn:Hguard;
 intros H Hout Hex; inversion H; subst output; simpl in Hout; inversion Hout; subst after.
 all: try (rewrite Hphase in Hex; discriminate).
 all: apply andb_true_iff in Hguard as [_ Hclear]; exists keys; auto.
Qed.
Theorem cfg_base_decode_operands_current program parameters state core published prepared decode index before base output after keys key :
 (forall k,(k<15)%nat -> round_core_registers core k=loop_registers (order_core state) k) ->
 cfg_prepare program parameters state core=RoundCoreSuccess (published,prepared) ->
 round_core_task_phase before=RoundDI ->
 comparison_round_base_stage program (comparison_round_model program parameters) core decode index before base=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> round_core_task_phase after=RoundEX ->
 comparison_round_keys (OrderBase base)=Some keys -> In key keys -> (key<15)%nat ->
 round_core_task_operands after key=round_core_registers (machine_round_prepared_after prepared) key.
Proof.
 intros Hcoherent Hstep Hdi Hstage Hout Hex Hkeys Hin Hgp.
 destruct (cfg_base_decode_source program _ core decode index before base output after Hdi Hstage Hout Hex)
 as [actual [Hactual [Hclear ->]]]. rewrite Hkeys in Hactual; inversion Hactual; subst actual.
 cbn [machine_round_task_decoded round_core_task_operands].
 eapply cfg_capture_after_simultaneous_retirement; eauto.
Qed.
Theorem cfg_slot_base_decode_source program parameters state core retiring retired index before base output after :
 program (occurrence_address (round_core_task_occurrence before))=Some (OrderBase base) ->
 round_core_task_phase before=RoundDI ->
 cfg_slot program (comparison_round_model program parameters) state core retiring retired index (RoundActive before)=RoundCoreSuccess output ->
 machine_round_output_slot output=RoundActive after -> round_core_task_phase after=RoundEX ->
 exists keys, comparison_round_keys (OrderBase base)=Some keys /\
 comparison_round_clear program core keys=true /\ after=machine_round_task_decoded core before.
Proof.
 intros Hlookup Hphase. unfold cfg_slot.
 destruct (machine_round_chosen retiring index).
 - intro H; inversion H; discriminate.
 - unfold cfg_is_branch,CollectingBranchBoundary.branch_supported. rewrite Hlookup.
   unfold comparison_round_other_slot. rewrite Hlookup.
   destruct (comparison_round_base_stage program (comparison_round_model program parameters) core
    (machine_round_decode_index (round_core_slots core)) index before base) as [out|reason] eqn:Hstage; try discriminate.
   destruct (machine_round_output_retirement out); try discriminate.
   intro H; inversion H; subst output.
   eapply cfg_base_decode_source; eauto.
Qed.
