(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity MachineRoundCore MachineOccurrenceNames.
Import ListNotations.
Set Implicit Arguments.
Definition arbitration_names slots := flat_map (fun slot => match slot with
 | RoundReusable _ => []
 | RoundActive task => [occurrence_number (round_core_task_occurrence task)] end) slots.

Lemma oldest_di_member slots index chosen serial :
 machine_round_oldest_di slots index = Some (chosen,serial) ->
 In serial (arbitration_names slots).
Proof.
 revert index chosen serial; induction slots as [|slot rest IH]; intros index chosen serial H; [discriminate|].
 destruct slot as [reuse|task]; simpl in H |- *.
 - eapply IH; eauto.
 - destruct (round_core_task_phase task); try solve [right; eapply IH; eauto].
   destruct (machine_round_oldest_di rest (S index)) as [[other age]|] eqn:Hr.
   + destruct (occurrence_number (round_core_task_occurrence task) <=? age) eqn:Hle.
     * inversion H; subst; simpl; auto.
     * right; inversion H; subst; eapply IH; exact Hr.
   + inversion H; subst; simpl; auto.
Qed.

Lemma arbitration_leb f names i j :
 (forall x y, In x names -> In y names -> x < y -> f x < f y) ->
 In i names -> In j names -> (f i <=? f j) = (i <=? j).
Proof.
 intros H Hi Hj. destruct (Nat.le_gt_cases i j) as [Hle|Hgt].
 - assert (f i <= f j) by (destruct (Nat.eq_dec i j); [subst; lia|pose proof (H i j Hi Hj ltac:(lia)); lia]).
   apply Nat.leb_le in Hle. apply Nat.leb_le in H0. now rewrite Hle,H0.
 - pose proof (H j i Hj Hi Hgt). assert (i <=? j = false) by (apply Nat.leb_gt; lia).
   assert (f i <=? f j = false) by (apply Nat.leb_gt; lia). now rewrite H1,H2.
Qed.

Theorem oldest_di_rename f slots index :
 (forall i j, In i (arbitration_names slots) -> In j (arbitration_names slots) -> i < j -> f i < f j) ->
 machine_round_oldest_di (map (round_rename_slot f) slots) index =
 option_map (fun pair => (fst pair, f (snd pair))) (machine_round_oldest_di slots index).
Proof.
 revert index; induction slots as [|slot rest IH]; intros index Horder; [reflexivity|].
 assert (Hrest : forall i j, In i (arbitration_names rest) -> In j (arbitration_names rest) -> i < j -> f i < f j).
 { intros i j Hi Hj Hlt. apply Horder; auto; destruct slot; simpl; auto. }
 destruct slot as [reuse|task]; simpl; rewrite IH by exact Hrest; [reflexivity|].
 destruct (round_core_task_phase task); try reflexivity.
 destruct (machine_round_oldest_di rest (S index)) as [[other age]|] eqn:Hr; simpl; [|reflexivity].
 rewrite (arbitration_leb f (arbitration_names (RoundActive task :: rest)) _ _ Horder).
 - destruct (occurrence_number (round_core_task_occurrence task) <=? age); reflexivity.
 - simpl; auto.
 - simpl; right. eapply oldest_di_member; eauto.
Qed.

Theorem round_rename_decode f core : round_name_order f core ->
 machine_round_decode_index (round_rename_slots f (round_core_slots core)) =
 machine_round_decode_index (round_core_slots core).
Proof.
 intro Horder. unfold machine_round_decode_index.
 change (option_map fst (machine_round_oldest_di
 (map (round_rename_slot f) (machine_round_slot_list (round_core_slots core))) 0) =
 option_map fst (machine_round_oldest_di (machine_round_slot_list (round_core_slots core)) 0)).
 rewrite oldest_di_rename.
 - destruct (machine_round_oldest_di (machine_round_slot_list (round_core_slots core)) 0) as [[i n]|]; reflexivity.
 - intros i j Hi Hj Hlt. apply Horder; auto; right; assumption.
Qed.

Theorem round_rename_reuse f slots :
 machine_round_reuse_index (round_rename_slots f slots) = machine_round_reuse_index slots.
Proof.
 destruct slots as [a b c]; destruct a as [a|a], b as [b|b], c as [c|c];
 unfold machine_round_reuse_index, machine_round_slot_list; simpl;
 try destruct a; try destruct b; try destruct c; reflexivity.
Qed.
Print Assumptions round_rename_decode.
Print Assumptions round_rename_reuse.

(* Extend the naming map beyond its current support before advancing the
   fresh counter. The original map need not preserve successor everywhere. *)
Definition round_extend_names f fresh n :=
 if n <=? fresh then f n else f fresh + (n - fresh).
Lemma round_extend_existing f fresh n : n <= fresh ->
 round_extend_names f fresh n = f n.
Proof. intro H; unfold round_extend_names; apply Nat.leb_le in H; now rewrite H. Qed.
Lemma round_extend_fresh f fresh :
 round_extend_names f fresh (S fresh) = S (f fresh).
Proof.
 unfold round_extend_names. assert (S fresh <=? fresh = false) by (apply Nat.leb_gt; lia).
 rewrite H; lia.
Qed.

Definition round_rename_issue f issue := MachineRoundIssue
 (round_rename_slot f (machine_round_issue_slot issue))
 (option_map (MachineOwnership.rename_occurrence f) (machine_round_issue_occurrence issue))
 (machine_round_issue_hit issue) (machine_round_issue_cache issue) (machine_round_issue_next_pc issue).
Definition round_result_map {A B} (f : A -> B) result := match result with
 | RoundCoreSuccess x => RoundCoreSuccess (f x)
 | RoundCoreUnknown reason => RoundCoreUnknown reason end.
Theorem round_rename_prepare_issue model f core :
 machine_round_prepare_issue model (round_rename_core f core) =
 round_result_map (round_rename_issue f) (machine_round_prepare_issue model core).
Proof.
 unfold machine_round_prepare_issue.
 change (let occurrence := MachineOwnership.rename_occurrence f
   (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)) in
 match occurrence_pc (Some occurrence) with
 | PcUnknown _ => RoundCoreUnknown RoundUnsupportedAddress
 | PcOperand sequential =>
 match round_core_model_image model (round_core_fetch_pc core) with
 | None => RoundCoreSuccess (MachineRoundIssue (RoundReusable RoundReady) None true
 (round_core_cache core) (round_core_fetch_pc core))
 | Some _ => match machine_round_instruction model occurrence with
 | None => RoundCoreUnknown RoundUnsupportedInstruction
 | Some instruction =>
 let hit := CacheLRU.cache_hit (round_core_cache core) (round_core_fetch_pc core) in
 let post := CacheLRU.cache_concrete_access Z.eq_dec (round_core_model_capacity model)
 (fun address => address) (round_core_cache core) (round_core_fetch_pc core) in
 RoundCoreSuccess (MachineRoundIssue (RoundActive (MachineRoundTask occurrence sequential
 (if hit then RoundDI else RoundMissFI)
 (machine_round_capture (round_rename_core f core) occurrence) [] post))
 (Some occurrence) hit post sequential)
 end end end = round_result_map (round_rename_issue f) (machine_round_prepare_issue model core)).
 cbn zeta. rewrite MachineOwnership.rename_preserves_pc, round_rename_instruction, round_rename_capture.
 unfold machine_round_prepare_issue.
 destruct (occurrence_pc (Some (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core)))); [|reflexivity].
 destruct (round_core_model_image model (round_core_fetch_pc core)); [|reflexivity].
 destruct (machine_round_instruction model (InstructionOccurrence (round_core_next_issue core) (round_core_fetch_pc core))); reflexivity.
Qed.

Theorem round_extend_order f core : round_name_order f core ->
 (forall n, In n (round_live_names core) -> n < round_core_next_issue core) ->
 forall i j,
 In i (S (round_core_next_issue core) :: round_naming_support core) ->
 In j (S (round_core_next_issue core) :: round_naming_support core) ->
 i < j -> round_extend_names f (round_core_next_issue core) i <
          round_extend_names f (round_core_next_issue core) j.
Proof.
 intros Horder Hbound i j Hi Hj Hlt.
 assert (Hsupport : forall n, In n (round_naming_support core) -> n <= round_core_next_issue core).
 { intros n [<-|Hn]; [lia|specialize (Hbound n Hn); lia]. }
 destruct Hi as [<-|Hi], Hj as [<-|Hj].
 - lia.
 - specialize (Hsupport _ Hj); lia.
 - rewrite round_extend_fresh, round_extend_existing by (apply Hsupport; exact Hi).
   destruct (Nat.eq_dec i (round_core_next_issue core)) as [->|Hneq]; [lia|].
   assert (i < round_core_next_issue core) by (specialize (Hsupport _ Hi); lia).
   pose proof (Horder i (round_core_next_issue core) Hi (or_introl eq_refl) H). lia.
 - rewrite !round_extend_existing by (apply Hsupport; assumption). now apply Horder.
Qed.
Print Assumptions round_rename_prepare_issue.
Print Assumptions round_extend_order.
