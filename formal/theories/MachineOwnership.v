(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Executable structural admission for a three-slot machine frame.  This is
   the ownership/normalization layer, not a complete instruction transition.
   The image-admission and effect functions are parameters for the eventual
   independently decoded immutable program. Slots contain occurrence addresses
   rather than a second authoritative instruction. Their linkage to decoded
   ISA definitions is a separate adapter obligation.
   Idle slots retain cache and finish metadata but own no live snapshot.
   Admission is structural and does not require reachability or production by
   the analyzer. OwnWriteback denotes unsynchronized ownership; an old Done
   slot must be mapped to MachineIdle by the representation adapter.
   Architectural, cache and LR interpretations are separate. Normalization
   covers this frame; external selected IDs, tables and histories require
   coordinated renaming/translation before a whole-machine theorem follows. *)
From Stdlib Require Import List Bool Arith ZArith QArith Lia.
From WcetProof Require Import RegisterIdentity.
Import ListNotations.
Open Scope nat_scope.

Inductive ownership_stage := OwnFetch | OwnDecode | OwnExecute | OwnMemory | OwnWriteback.
Definition ownership_stage_eqb a b :=
  match a,b with
  | OwnFetch,OwnFetch | OwnDecode,OwnDecode | OwnExecute,OwnExecute
  | OwnMemory,OwnMemory | OwnWriteback,OwnWriteback => true
  | _,_ => false
  end.
Definition ownership_reserves stage :=
  match stage with OwnExecute | OwnMemory | OwnWriteback => true | _ => false end.

Inductive machine_slot (Snapshot : Type) :=
| MachineIdle (snapshot : Snapshot) (finish : Q)
| MachineLive (stage : ownership_stage) (occurrence : instruction_occurrence)
    (snapshot : Snapshot) (target : Z) (finish : Q).
Arguments MachineIdle {Snapshot}.
Arguments MachineLive {Snapshot}.

Record machine_frame (Snapshot : Type) := MachineFrame {
  frame_slots : list (machine_slot Snapshot);
  frame_next_issue : nat;
  frame_clock : Q;
  frame_envelope : Q
}.
Arguments MachineFrame {Snapshot}.
Arguments frame_slots {Snapshot}.
Arguments frame_next_issue {Snapshot}.
Arguments frame_clock {Snapshot}.
Arguments frame_envelope {Snapshot}.

Section Frame.
Context {Snapshot : Type}.

Definition slot_occurrences (slot : machine_slot Snapshot) :=
  match slot with MachineIdle _ _ => [] | MachineLive _ o _ _ _ => [o] end.
Definition frame_occurrences slots := flat_map slot_occurrences slots.
Definition frame_numbers slots := map occurrence_number (frame_occurrences slots).
Definition slot_snapshot (slot : machine_slot Snapshot) :=
  match slot with MachineIdle c _ | MachineLive _ _ c _ _ => c end.
Definition slot_finish (slot : machine_slot Snapshot) :=
  match slot with MachineIdle _ f | MachineLive _ _ _ _ f => f end.

Fixpoint frame_nodupb (numbers : list nat) :=
  match numbers with
  | [] => true
  | n :: rest => negb (existsb (Nat.eqb n) rest) && frame_nodupb rest
  end.
Lemma frame_nodupb_spec numbers : frame_nodupb numbers = true <-> NoDup numbers.
Proof.
  induction numbers as [|n rest IH]; simpl.
  - split; constructor.
  - rewrite andb_true_iff, negb_true_iff, IH. split.
    + intros [Hnot Hrest]. constructor; auto.
      intro Hin. assert (existsb (Nat.eqb n) rest = true).
      { apply existsb_exists. exists n. now rewrite Nat.eqb_refl. }
      congruence.
    + intros H. inversion H; subst. split; auto.
      destruct (existsb (Nat.eqb n) rest) eqn:He; auto.
      apply existsb_exists in He as [x [Hin Hx]].
      apply Nat.eqb_eq in Hx. subst. contradiction.
Qed.

Definition occurrence_admitted (image : Z -> bool) next o :=
  (occurrence_number o <? next) && image (occurrence_address o) &&
  match occurrence_pc (Some o) with PcOperand _ => true | PcUnknown _ => false end.
Definition occurrence_wf (image : Z -> bool) next o :=
  occurrence_number o < next /\ image (occurrence_address o) = true /\
  (0 <= occurrence_address o <= 4294967291)%Z /\
  (occurrence_address o mod 4 = 0)%Z.
Lemma occurrence_admitted_spec image next o :
  occurrence_admitted image next o = true <-> occurrence_wf image next o.
Proof.
  unfold occurrence_admitted, occurrence_wf.
  rewrite !andb_true_iff, Nat.ltb_lt. split.
  - intros [[Hn Hi] Hpc]. destruct (occurrence_pc (Some o)) eqn:He; try discriminate.
    destruct (occurrence_pc_rule _ _ He) as [_ [Hr Ha]]. tauto.
  - intros [Hn [Hi [Hr Ha]]]. rewrite occurrence_pc_supported by assumption. auto.
Qed.
Definition stage_count stage (slots : list (machine_slot Snapshot)) :=
  length (filter (fun slot => match slot with
    | MachineLive other _ _ _ _ => ownership_stage_eqb stage other
    | MachineIdle _ _ => false end) slots).
Definition frame_wf image (frame : machine_frame Snapshot) :=
  length (frame_slots frame) = 3 /\
  NoDup (frame_numbers (frame_slots frame)) /\
  Forall (occurrence_wf image (frame_next_issue frame))
    (frame_occurrences (frame_slots frame)) /\
  stage_count OwnExecute (frame_slots frame) <= 1 /\
  stage_count OwnMemory (frame_slots frame) <= 1 /\
  stage_count OwnWriteback (frame_slots frame) <= 1.
Definition frame_admitted image (frame : machine_frame Snapshot) :=
  (length (frame_slots frame) =? 3) &&
  frame_nodupb (frame_numbers (frame_slots frame)) &&
  forallb (occurrence_admitted image (frame_next_issue frame))
    (frame_occurrences (frame_slots frame)) &&
  (stage_count OwnExecute (frame_slots frame) <=? 1) &&
  (stage_count OwnMemory (frame_slots frame) <=? 1) &&
  (stage_count OwnWriteback (frame_slots frame) <=? 1).

Theorem frame_admitted_spec image frame :
  frame_admitted image frame = true <-> frame_wf image frame.
Proof.
  unfold frame_admitted,frame_wf. rewrite !andb_true_iff,
    Nat.eqb_eq,frame_nodupb_spec,!Nat.leb_le.
  assert (forallb (occurrence_admitted image (frame_next_issue frame))
    (frame_occurrences (frame_slots frame)) = true <->
    Forall (occurrence_wf image (frame_next_issue frame))
      (frame_occurrences (frame_slots frame))) as H.
  { rewrite forallb_forall, Forall_forall. setoid_rewrite occurrence_admitted_spec. reflexivity. }
  rewrite H. tauto.
Qed.

Definition initial_frame (cache : Snapshot) : machine_frame Snapshot :=
  MachineFrame [MachineIdle cache 0; MachineIdle cache 0; MachineIdle cache 0] 0 0 0.
Theorem initial_frame_wf image cache : frame_wf image (initial_frame cache).
Proof. unfold frame_wf,initial_frame,frame_numbers,frame_occurrences,stage_count; simpl.
  repeat split; auto; constructor.
Qed.
Theorem initial_frame_admitted image cache : frame_admitted image (initial_frame cache) = true.
Proof. apply frame_admitted_spec,initial_frame_wf. Qed.

(* Reservations are computed from the immutable image's instruction effects;
   no second mask supplied by the certificate is authoritative. *)
Definition slot_reservations (effects : Z -> list register_name) (slot : machine_slot Snapshot) :=
  match slot with
  | MachineLive stage o _ _ _ =>
      if ownership_reserves stage then map register_key (effects (occurrence_address o)) else []
  | MachineIdle _ _ => []
  end.
Definition frame_reservations effects slots := flat_map (slot_reservations effects) slots.
Theorem frame_reservations_canonical effects slots key :
  In key (frame_reservations effects slots) -> key <= 16.
Proof.
  unfold frame_reservations. rewrite in_flat_map.
  intros [slot [Hin Hkey]]. destruct slot; simpl in Hkey; try contradiction.
  destruct (ownership_reserves stage); try contradiction.
  apply in_map_iff in Hkey as [r [<- _]]. apply register_key_bound.
Qed.

Definition flush_slot selected (slot : machine_slot Snapshot) :=
  match slot with
  | MachineLive _ o cache _ finish =>
      if occurrence_number o =? selected then slot else MachineIdle cache finish
  | MachineIdle _ _ => slot
  end.
Definition flush_frame selected frame :=
  MachineFrame (map (flush_slot selected) (frame_slots frame))
    (frame_next_issue frame) (frame_clock frame) (frame_envelope frame).

Lemma flush_occurrences selected slots :
  frame_occurrences (map (flush_slot selected) slots) =
  filter (fun o => occurrence_number o =? selected) (frame_occurrences slots).
Proof.
  induction slots as [|slot rest IH]; simpl; auto.
  destruct slot; simpl; rewrite ?IH; auto.
  destruct (occurrence_number occurrence =? selected); simpl; rewrite ?IH; reflexivity.
Qed.
Lemma flush_numbers selected slots :
  frame_numbers (map (flush_slot selected) slots) =
  filter (Nat.eqb selected) (frame_numbers slots).
Proof.
  unfold frame_numbers. rewrite flush_occurrences.
  induction (frame_occurrences slots) as [|o rest IH]; simpl; auto.
  rewrite Nat.eqb_sym. destruct (selected =? occurrence_number o); simpl; now rewrite IH.
Qed.
Lemma flush_stage_count selected stage slots :
  stage_count stage (map (flush_slot selected) slots) <= stage_count stage slots.
Proof.
  induction slots as [|slot rest IH]; simpl; auto.
  unfold stage_count in *. simpl in *.
  destruct slot; simpl in *; auto.
  destruct (occurrence_number occurrence =? selected),
    (ownership_stage_eqb stage stage0); simpl in *; lia.
Qed.
Theorem flush_frame_wf image frame selected :
  frame_wf image frame -> frame_wf image (flush_frame selected frame).
Proof.
  unfold frame_wf,flush_frame; simpl.
  intros [Hlength [Hunique [Hocc [Hex [Hmem Hwb]]]]].
  rewrite length_map,flush_numbers,flush_occurrences. repeat split; auto.
  - apply NoDup_filter; assumption.
  - apply Forall_forall. intros o Hin. apply filter_In in Hin as [Hin _].
    rewrite Forall_forall in Hocc. auto.
  - eapply Nat.le_trans; [apply flush_stage_count|exact Hex].
  - eapply Nat.le_trans; [apply flush_stage_count|exact Hmem].
  - eapply Nat.le_trans; [apply flush_stage_count|exact Hwb].
Qed.
Theorem flush_frame_history selected frame :
  frame_clock (flush_frame selected frame) = frame_clock frame /\
  frame_envelope (flush_frame selected frame) = frame_envelope frame /\
  map slot_snapshot (frame_slots (flush_frame selected frame)) = map slot_snapshot (frame_slots frame) /\
  map slot_finish (frame_slots (flush_frame selected frame)) = map slot_finish (frame_slots frame).
Proof.
  unfold flush_frame; simpl. repeat split; induction (frame_slots frame) as [|slot rest IH]; simpl; auto;
    destruct slot; simpl; f_equal; auto;
    destruct (occurrence_number occurrence =? selected); reflexivity.
Qed.

Definition rename_occurrence f o := InstructionOccurrence (f (occurrence_number o)) (occurrence_address o).
Definition rename_slot f (slot : machine_slot Snapshot) :=
  match slot with
  | MachineLive stage o cache target finish => MachineLive stage (rename_occurrence f o) cache target finish
  | MachineIdle _ _ => slot
  end.
Definition rename_frame f frame := MachineFrame (map (rename_slot f) (frame_slots frame))
  (f (frame_next_issue frame)) (frame_clock frame) (frame_envelope frame).
Definition frame_renaming f frame := forall i j,
  (In i (frame_numbers (frame_slots frame)) \/ i = frame_next_issue frame) ->
  (In j (frame_numbers (frame_slots frame)) \/ j = frame_next_issue frame) ->
  i < j -> f i < f j.

Lemma rename_occurrences f slots :
  frame_occurrences (map (rename_slot f) slots) = map (rename_occurrence f) (frame_occurrences slots).
Proof. induction slots as [|slot rest IH]; simpl; auto. destruct slot; simpl; now rewrite IH. Qed.
Lemma rename_numbers f slots :
  frame_numbers (map (rename_slot f) slots) = map f (frame_numbers slots).
Proof.
  unfold frame_numbers. rewrite rename_occurrences,map_map,map_map. reflexivity.
Qed.
Lemma rename_stage_count f stage slots :
  stage_count stage (map (rename_slot f) slots) = stage_count stage slots.
Proof.
  induction slots as [|slot rest IH]; simpl; auto. unfold stage_count in *; simpl in *.
  destruct slot; simpl; auto. destruct (ownership_stage_eqb stage stage0); simpl; now rewrite IH.
Qed.
Lemma frame_renaming_injective f frame i j : frame_renaming f frame ->
  In i (frame_numbers (frame_slots frame)) -> In j (frame_numbers (frame_slots frame)) ->
  f i = f j -> i = j.
Proof.
  intros H Hi Hj He. destruct (Nat.lt_trichotomy i j) as [Hlt|[Heq|Hgt]]; auto.
  - specialize (H i j (or_introl Hi) (or_introl Hj) Hlt). lia.
  - specialize (H j i (or_introl Hj) (or_introl Hi) Hgt). lia.
Qed.
Lemma nodup_map_local (f : nat -> nat) numbers : NoDup numbers ->
  (forall i j, In i numbers -> In j numbers -> f i = f j -> i = j) -> NoDup (map f numbers).
Proof.
  intros Hnd. induction Hnd as [|x rest Hnot Hnd IH]; simpl; intros Hinj; constructor.
  - intro Hin. apply in_map_iff in Hin as [y [He Hin]].
    assert (x = y) by (apply Hinj; simpl; auto). subst. contradiction.
  - apply IH. intros i j Hi Hj. apply Hinj; simpl; auto.
Qed.
Theorem rename_frame_wf image frame f :
  frame_wf image frame -> frame_renaming f frame -> frame_wf image (rename_frame f frame).
Proof.
  intros [Hlength [Hunique [Hocc [Hex [Hmem Hwb]]]]] Hren.
  unfold frame_wf,rename_frame; simpl. rewrite length_map,rename_numbers,rename_occurrences,
    !rename_stage_count. repeat split; auto.
  - apply nodup_map_local; auto. intros. eapply frame_renaming_injective; eauto.
  - apply Forall_forall. intros o Hin. apply in_map_iff in Hin as [old [<- Hin]].
    rewrite Forall_forall in Hocc. specialize (Hocc old Hin).
    unfold occurrence_wf,rename_occurrence in *; simpl in *. destruct Hocc as [Hn Hrest].
    split; auto. apply Hren; auto.
    left. unfold frame_numbers. apply in_map. assumption.
Qed.
Theorem rename_frame_reservations effects slots f :
  frame_reservations effects (map (rename_slot f) slots) = frame_reservations effects slots.
Proof.
  induction slots as [|slot rest IH]; simpl; auto. unfold frame_reservations in *; simpl in *.
  destruct slot; simpl; now rewrite IH.
Qed.
Theorem rename_preserves_pc f o : occurrence_pc (Some (rename_occurrence f o)) = occurrence_pc (Some o).
Proof. destruct o. reflexivity. Qed.

(* Time translation does not reset an outstanding LR envelope or per-task
   finish projection.  All clock-valued fields move by the same amount. *)
Definition shift_slot base (slot : machine_slot Snapshot) :=
  match slot with
  | MachineIdle cache finish => MachineIdle cache (finish-base)
  | MachineLive stage o cache target finish => MachineLive stage o cache target (finish-base)
  end.
Definition shift_frame base frame := MachineFrame (map (shift_slot base) (frame_slots frame))
  (frame_next_issue frame) (frame_clock frame-base) (frame_envelope frame-base).
Lemma shift_occurrences base slots : frame_occurrences (map (shift_slot base) slots) = frame_occurrences slots.
Proof. induction slots as [|slot rest IH]; simpl; auto. destruct slot; simpl; now rewrite IH. Qed.
Lemma shift_stage_count base stage slots : stage_count stage (map (shift_slot base) slots) = stage_count stage slots.
Proof.
  induction slots as [|slot rest IH]; simpl; auto. unfold stage_count in *; simpl in *.
  destruct slot; simpl; auto. destruct (ownership_stage_eqb stage stage0); simpl; now rewrite IH.
Qed.
Theorem shift_frame_wf image frame base : frame_wf image frame -> frame_wf image (shift_frame base frame).
Proof.
  unfold frame_wf,shift_frame,frame_numbers; simpl.
  rewrite length_map,shift_occurrences,!shift_stage_count. auto.
Qed.
Theorem shift_preserves_elapsed base before after :
  (frame_clock (shift_frame base after) - frame_clock (shift_frame base before) ==
   frame_clock after-frame_clock before)%Q.
Proof. simpl. ring. Qed.
Theorem shift_preserves_pending base frame :
  (frame_envelope (shift_frame base frame) - frame_clock (shift_frame base frame) ==
   frame_envelope frame-frame_clock frame)%Q.
Proof. simpl. ring. Qed.
Theorem shift_preserves_slot_pending base slot clock :
  (slot_finish (shift_slot base slot) - (clock-base) == slot_finish slot-clock)%Q.
Proof. destruct slot; simpl; ring. Qed.

(* Rank only the live identities.  Requiring a renaming to be strictly
   increasing on all naturals would incorrectly forbid compression of gaps.
   The checked support includes next_issue, so it stays above every live ID. *)
Definition occurrence_rank numbers n := length (filter (fun i => i <? n) numbers).
Lemma occurrence_rank_monotone numbers i j : i <= j ->
  occurrence_rank numbers i <= occurrence_rank numbers j.
Proof.
  intros Hij. induction numbers as [|n rest IH]; unfold occurrence_rank in *; simpl; auto.
  destruct (n <? i) eqn:Hi, (n <? j) eqn:Hj; simpl; try lia.
  apply Nat.ltb_lt in Hi. apply Nat.ltb_ge in Hj. lia.
Qed.
Lemma occurrence_rank_strict numbers i j : In i numbers -> i < j ->
  occurrence_rank numbers i < occurrence_rank numbers j.
Proof.
  induction numbers as [|n rest IH]; intros Hin Hij; simpl in Hin; [contradiction|].
  destruct Hin as [<-|Hin].
  - unfold occurrence_rank; simpl. rewrite Nat.ltb_irrefl.
    assert ((n <? j) = true) as H by (apply Nat.ltb_lt; assumption). rewrite H. simpl.
    pose proof (occurrence_rank_monotone rest n j ltac:(lia)). unfold occurrence_rank in H0. lia.
  - specialize (IH Hin Hij). unfold occurrence_rank in *; simpl.
    destruct (n <? i) eqn:Hi, (n <? j) eqn:Hj; simpl; try lia.
    apply Nat.ltb_lt in Hi. apply Nat.ltb_ge in Hj. lia.
Qed.
Lemma frame_numbers_bounded image frame : frame_wf image frame ->
  forall n, In n (frame_numbers (frame_slots frame)) -> n < frame_next_issue frame.
Proof.
  intros [_ [_ [Hocc _]]] n Hin. unfold frame_numbers in Hin.
  apply in_map_iff in Hin as [o [<- Hin]]. rewrite Forall_forall in Hocc.
  specialize (Hocc o Hin). exact (proj1 Hocc).
Qed.
Theorem occurrence_rank_renaming image frame : frame_wf image frame ->
  frame_renaming (occurrence_rank (frame_numbers (frame_slots frame))) frame.
Proof.
  intros Hwf i j Hi Hj Hij.
  apply occurrence_rank_strict; auto. destruct Hi as [Hi | Heq]; auto. subst i.
  destruct Hj as [Hj | Heq]; [pose proof (frame_numbers_bounded image frame Hwf j Hj)|]; lia.
Qed.
Lemma occurrence_rank_next numbers next : Forall (fun n => n < next) numbers ->
  occurrence_rank numbers next = length numbers.
Proof.
  intros H. induction H as [|n rest Hlt Hall IH]; unfold occurrence_rank in *; simpl; auto.
  assert ((n <? next) = true) as He by (apply Nat.ltb_lt; auto). rewrite He. simpl. now rewrite IH.
Qed.
Definition normalize_frame frame :=
  shift_frame (frame_clock frame)
    (rename_frame (occurrence_rank (frame_numbers (frame_slots frame))) frame).
Theorem normalize_frame_wf image frame : frame_wf image frame ->
  frame_wf image (normalize_frame frame).
Proof.
  intro H. apply shift_frame_wf,rename_frame_wf; auto. now apply occurrence_rank_renaming with image.
Qed.
Theorem normalize_frame_next image frame : frame_wf image frame ->
  frame_next_issue (normalize_frame frame) = length (frame_numbers (frame_slots frame)).
Proof.
  intro H. unfold normalize_frame,shift_frame,rename_frame; simpl. apply occurrence_rank_next.
  apply Forall_forall. intros n Hin. eapply frame_numbers_bounded; eauto.
Qed.
Theorem normalize_frame_zero frame : (frame_clock (normalize_frame frame) == 0)%Q.
Proof. unfold normalize_frame,shift_frame,rename_frame; simpl. ring. Qed.
Theorem normalize_frame_pending frame :
  (frame_envelope (normalize_frame frame)-frame_clock (normalize_frame frame) ==
   frame_envelope frame-frame_clock frame)%Q.
Proof. unfold normalize_frame,shift_frame,rename_frame; simpl. ring. Qed.
Theorem shift_frame_reservations effects slots base :
  frame_reservations effects (map (shift_slot base) slots) = frame_reservations effects slots.
Proof.
  induction slots as [|slot rest IH]; simpl; auto. unfold frame_reservations in *; simpl in *.
  destruct slot; simpl; now rewrite IH.
Qed.
Theorem normalize_frame_reservations effects frame :
  frame_reservations effects (frame_slots (normalize_frame frame)) =
  frame_reservations effects (frame_slots frame).
Proof. unfold normalize_frame,shift_frame,rename_frame; simpl.
  rewrite shift_frame_reservations,rename_frame_reservations. reflexivity.
Qed.

(* Snapshot ownership is a list of bindings, with uniqueness checked above.
   These equalities preserve the pairing, not merely the multiset of caches. *)
Definition slot_bindings (slot : machine_slot Snapshot) :=
  match slot with MachineIdle _ _ => []
  | MachineLive _ o cache _ _ => [(occurrence_number o,cache)] end.
Definition snapshot_bindings slots := flat_map slot_bindings slots.
Theorem snapshot_binding_keys slots : map (@fst nat Snapshot) (snapshot_bindings slots) = frame_numbers slots.
Proof.
  induction slots as [|slot rest IH]; simpl; auto. unfold snapshot_bindings,frame_numbers,frame_occurrences in *.
  destruct slot; simpl; now rewrite IH.
Qed.
Theorem snapshot_owners_unique image frame : frame_wf image frame ->
  NoDup (map (@fst nat Snapshot) (snapshot_bindings (frame_slots frame))).
Proof. rewrite snapshot_binding_keys. intros [_ [H _]]. exact H. Qed.
Theorem rename_snapshot_bindings f slots :
  snapshot_bindings (map (rename_slot f) slots) =
  map (fun binding => (f (fst binding),snd binding)) (snapshot_bindings slots).
Proof.
  induction slots as [|slot rest IH]; simpl; auto. unfold snapshot_bindings in *.
  destruct slot; simpl; now rewrite IH.
Qed.
Theorem flush_snapshot_bindings selected slots :
  snapshot_bindings (map (flush_slot selected) slots) =
  filter (fun binding => fst binding =? selected) (snapshot_bindings slots).
Proof.
  induction slots as [|slot rest IH]; simpl; auto. unfold snapshot_bindings in *.
  destruct slot; simpl; auto. destruct (occurrence_number occurrence =? selected); simpl; now rewrite IH.
Qed.
Theorem shift_snapshot_bindings base slots :
  snapshot_bindings (map (shift_slot base) slots) = snapshot_bindings slots.
Proof.
  induction slots as [|slot rest IH]; simpl; auto. unfold snapshot_bindings in *.
  destruct slot; simpl; now rewrite IH.
Qed.

End Frame.
