(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Finite annotation representation and sufficient inclusion.  These checks
   compare immutable certificate data, never producer origin or reachability.
   List traversals and cache searches are domain-operation costs; they are
   not silently treated as constant-time array operations. Structural machine
   admission remains a separate obligation from this representation admission. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
  MachineRoundCore CacheLRU CollectingSlots CollectingCacheFinite.
Import ListNotations.

Definition collecting_finite_default := SignedInterval word_minimum word_maximum.
Definition collecting_finite_registers := list signed_interval.
Definition collecting_finite_registers_meaning (entries : collecting_finite_registers)
    : register_file signed_interval := fun key => nth key entries collecting_finite_default.

Definition collecting_interval_leb lower upper :=
  Z.leb (interval_lower upper) (interval_lower lower) &&
  Z.leb (interval_upper lower) (interval_upper upper).

Lemma collecting_interval_leb_contains lower upper word :
  collecting_interval_leb lower upper = true ->
  interval_gamma lower word -> interval_gamma upper word.
Proof.
  unfold collecting_interval_leb, interval_gamma.
  rewrite andb_true_iff, !Z.leb_le. intros Hle Hword; split; [tauto|lia].
Qed.

Fixpoint collecting_list_leb {A : Type} (compare : A -> A -> bool) left right :=
  match left, right with
  | [], [] => true
  | x :: xs, y :: ys => compare x y && collecting_list_leb compare xs ys
  | _, _ => false end.

Lemma collecting_list_leb_spec A compare (left right : list A) :
  collecting_list_leb compare left right = true <->
  Forall2 (fun x y => compare x y = true) left right.
Proof.
  revert right; induction left as [|x xs IH]; intros [|y ys]; simpl.
  - split; intros; constructor || reflexivity.
  - split; [discriminate|intros H; inversion H].
  - split; [discriminate|intros H; inversion H].
  - rewrite andb_true_iff, IH. split.
    + intros [Hxy Hrest]; constructor; assumption.
    + intros H; inversion H; auto.
Qed.

Definition collecting_finite_registers_leb := collecting_list_leb collecting_interval_leb.

Lemma collecting_finite_registers_leb_contains lower upper concrete :
  collecting_finite_registers_leb lower upper = true ->
  machine_registers_gamma (collecting_finite_registers_meaning lower) concrete ->
  machine_registers_gamma (collecting_finite_registers_meaning upper) concrete.
Proof.
  intros Hle Hgamma key. unfold collecting_finite_registers_leb in Hle.
  apply collecting_list_leb_spec in Hle.
  specialize (Hgamma key). unfold collecting_finite_registers_meaning in *.
  remember (concrete key) as word; clear Heqword.
  revert key word Hgamma. induction Hle; intros [|key] word Hgamma; simpl in *; auto.
  eapply collecting_interval_leb_contains; eauto.
Qed.

Definition collecting_finite_results_leb :=
  collecting_list_leb (fun lower upper : register_name * signed_interval =>
    if machine_round_register_eq_dec (fst lower) (fst upper)
    then collecting_interval_leb (snd lower) (snd upper) else false).

Lemma collecting_finite_results_leb_contains lower upper concrete :
  collecting_finite_results_leb lower upper = true ->
  machine_results_gamma lower concrete -> machine_results_gamma upper concrete.
Proof.
  unfold collecting_finite_results_leb, machine_results_gamma.
  intros Hle; apply collecting_list_leb_spec in Hle.
  revert concrete; induction Hle; intros concrete Hgamma.
  - inversion Hgamma; constructor.
  - inversion Hgamma; subst. constructor; [|apply IHHle; assumption].
    destruct (machine_round_register_eq_dec (fst x) (fst y)); [|discriminate].
    destruct H2 as [Hname Hinterval]. split; [congruence|].
    eapply collecting_interval_leb_contains; eauto.
Qed.

Record collecting_finite_task := CollectingFiniteTask {
  collecting_finite_task_occurrence : instruction_occurrence;
  collecting_finite_task_sequential_pc : Z;
  collecting_finite_task_phase : machine_round_phase;
  collecting_finite_task_operands : collecting_finite_registers;
  collecting_finite_task_results : machine_results signed_interval;
  collecting_finite_task_cache : collecting_finite_cache
}.
Inductive collecting_finite_slot :=
| CollectingFiniteReusable (reuse : machine_round_reuse)
| CollectingFiniteActive (task : collecting_finite_task).
Record collecting_finite_slots := CollectingFiniteSlots {
  collecting_finite_slot0 : collecting_finite_slot;
  collecting_finite_slot1 : collecting_finite_slot;
  collecting_finite_slot2 : collecting_finite_slot
}.
Record collecting_finite_core := CollectingFiniteCore {
  collecting_finite_registers_state : collecting_finite_registers;
  collecting_finite_fetch_pc : Z;
  collecting_finite_core_slots : collecting_finite_slots;
  collecting_finite_next_issue : nat;
  collecting_finite_next_request : nat;
  collecting_finite_cache_state : collecting_finite_cache
}.

Definition collecting_finite_task_meaning task := CollectingTask
  (collecting_finite_task_occurrence task) (collecting_finite_task_sequential_pc task)
  (collecting_finite_task_phase task)
  (collecting_finite_registers_meaning (collecting_finite_task_operands task))
  (collecting_finite_task_results task)
  (collecting_finite_cache_gamma (collecting_finite_task_cache task)).
Definition collecting_finite_slot_meaning slot := match slot with
| CollectingFiniteReusable reuse => CollectingReusable reuse
| CollectingFiniteActive task => CollectingActive (collecting_finite_task_meaning task) end.
Definition collecting_finite_slots_meaning slots := CollectingSlots
  (collecting_finite_slot_meaning (collecting_finite_slot0 slots))
  (collecting_finite_slot_meaning (collecting_finite_slot1 slots))
  (collecting_finite_slot_meaning (collecting_finite_slot2 slots)).
Definition collecting_finite_core_meaning core := CollectingCore
  (collecting_finite_registers_meaning (collecting_finite_registers_state core))
  (collecting_finite_fetch_pc core)
  (collecting_finite_slots_meaning (collecting_finite_core_slots core))
  (collecting_finite_next_issue core) (collecting_finite_next_request core)
  (collecting_finite_cache_gamma (collecting_finite_cache_state core)).

Definition collecting_occurrence_eq_dec : forall x y : instruction_occurrence, {x=y}+{x<>y}.
Proof. decide equality; auto using Z.eq_dec, Nat.eq_dec. Defined.
Definition collecting_phase_eq_dec : forall x y : machine_round_phase, {x=y}+{x<>y}.
Proof. decide equality. Defined.
Definition collecting_reuse_eq_dec : forall x y : machine_round_reuse, {x=y}+{x<>y}.
Proof. decide equality. Defined.

Definition collecting_finite_task_leb lower upper :=
  if collecting_occurrence_eq_dec (collecting_finite_task_occurrence lower)
      (collecting_finite_task_occurrence upper) then
  if Z.eq_dec (collecting_finite_task_sequential_pc lower)
      (collecting_finite_task_sequential_pc upper) then
  if collecting_phase_eq_dec (collecting_finite_task_phase lower)
      (collecting_finite_task_phase upper) then
  collecting_finite_registers_leb (collecting_finite_task_operands lower)
      (collecting_finite_task_operands upper) &&
  collecting_finite_results_leb (collecting_finite_task_results lower)
      (collecting_finite_task_results upper) &&
  collecting_finite_cache_leb (collecting_finite_task_cache lower)
      (collecting_finite_task_cache upper)
  else false else false else false.

Theorem collecting_finite_task_leb_contains lower upper concrete :
  collecting_finite_task_leb lower upper = true ->
  collecting_task_gamma (collecting_finite_task_meaning lower) concrete ->
  collecting_task_gamma (collecting_finite_task_meaning upper) concrete.
Proof.
  unfold collecting_finite_task_leb.
  destruct (collecting_occurrence_eq_dec _ _) as [Hocc|]; [|discriminate].
  destruct (Z.eq_dec _ _) as [Hpc|]; [|discriminate].
  destruct (collecting_phase_eq_dec _ _) as [Hphase|]; [|discriminate].
  rewrite !andb_true_iff. intros [[Hregs Hresults] Hcache] Hgamma.
  destruct Hgamma. constructor; cbn in *; try congruence.
  - eapply collecting_finite_registers_leb_contains; eauto.
  - eapply collecting_finite_results_leb_contains; eauto.
  - eapply collecting_finite_cache_leb_contains; eauto.
Qed.

Definition collecting_finite_slot_leb lower upper := match lower, upper with
| CollectingFiniteReusable x, CollectingFiniteReusable y =>
    if collecting_reuse_eq_dec x y then true else false
| CollectingFiniteActive x, CollectingFiniteActive y => collecting_finite_task_leb x y
| _, _ => false end.

Theorem collecting_finite_slot_leb_contains lower upper concrete :
  collecting_finite_slot_leb lower upper = true ->
  collecting_slot_gamma (collecting_finite_slot_meaning lower) concrete ->
  collecting_slot_gamma (collecting_finite_slot_meaning upper) concrete.
Proof.
  destruct lower as [lr|lt], upper as [ur|ut]; simpl; try discriminate.
  - destruct (collecting_reuse_eq_dec lr ur) as [->|]; [|discriminate]. auto.
  - intros Hle Hgamma. inversion Hgamma; subst. constructor.
    eapply collecting_finite_task_leb_contains; eauto.
Qed.

Definition collecting_finite_slots_leb lower upper :=
  collecting_finite_slot_leb (collecting_finite_slot0 lower) (collecting_finite_slot0 upper) &&
  collecting_finite_slot_leb (collecting_finite_slot1 lower) (collecting_finite_slot1 upper) &&
  collecting_finite_slot_leb (collecting_finite_slot2 lower) (collecting_finite_slot2 upper).

Theorem collecting_finite_slots_leb_contains lower upper concrete :
  collecting_finite_slots_leb lower upper = true ->
  collecting_slots_gamma (collecting_finite_slots_meaning lower) concrete ->
  collecting_slots_gamma (collecting_finite_slots_meaning upper) concrete.
Proof.
  unfold collecting_finite_slots_leb. rewrite !andb_true_iff.
  intros [[H0 H1] H2] [G0 G1 G2]. constructor; cbn in *;
    eapply collecting_finite_slot_leb_contains; eauto.
Qed.

Definition collecting_finite_core_leb lower upper :=
  if Z.eq_dec (collecting_finite_fetch_pc lower) (collecting_finite_fetch_pc upper) then
  if Nat.eq_dec (collecting_finite_next_issue lower) (collecting_finite_next_issue upper) then
  if Nat.eq_dec (collecting_finite_next_request lower) (collecting_finite_next_request upper) then
  collecting_finite_registers_leb (collecting_finite_registers_state lower)
    (collecting_finite_registers_state upper) &&
  collecting_finite_slots_leb (collecting_finite_core_slots lower) (collecting_finite_core_slots upper) &&
  collecting_finite_cache_leb (collecting_finite_cache_state lower) (collecting_finite_cache_state upper)
  else false else false else false.

Theorem collecting_finite_core_leb_contains lower upper concrete :
  collecting_finite_core_leb lower upper = true ->
  collecting_core_gamma (collecting_finite_core_meaning lower) concrete ->
  collecting_core_gamma (collecting_finite_core_meaning upper) concrete.
Proof.
  unfold collecting_finite_core_leb.
  destruct (Z.eq_dec _ _) as [Hpc|]; [|discriminate].
  destruct (Nat.eq_dec _ _) as [Hissue|]; [|discriminate].
  destruct (Nat.eq_dec _ _) as [Hrequest|]; [|discriminate].
  rewrite !andb_true_iff. intros [[Hregs Hslots] Hcache] Hgamma.
  destruct Hgamma. constructor; cbn in *; try congruence.
  - eapply collecting_finite_registers_leb_contains; eauto.
  - eapply collecting_finite_slots_leb_contains; eauto.
  - eapply collecting_finite_cache_leb_contains; eauto.
Qed.

Definition collecting_finite_registers_admitb entries :=
  Nat.eqb (length entries) 16 && forallb machine_interval_valid entries.
Definition collecting_finite_task_admitb capacity task :=
  collecting_finite_registers_admitb (collecting_finite_task_operands task) &&
  forallb (fun result => machine_interval_valid (snd result)) (collecting_finite_task_results task) &&
  collecting_finite_cache_admitb capacity (collecting_finite_task_cache task).
Definition collecting_finite_slot_admitb capacity slot := match slot with
| CollectingFiniteReusable _ => true
| CollectingFiniteActive task => collecting_finite_task_admitb capacity task end.
Definition collecting_finite_slots_admitb capacity slots :=
  collecting_finite_slot_admitb capacity (collecting_finite_slot0 slots) &&
  collecting_finite_slot_admitb capacity (collecting_finite_slot1 slots) &&
  collecting_finite_slot_admitb capacity (collecting_finite_slot2 slots).
Definition collecting_finite_core_admitb capacity core :=
  collecting_finite_registers_admitb (collecting_finite_registers_state core) &&
  collecting_finite_slots_admitb capacity (collecting_finite_core_slots core) &&
  collecting_finite_cache_admitb capacity (collecting_finite_cache_state core).

Theorem collecting_finite_registers_admitb_spec entries :
  collecting_finite_registers_admitb entries = true <->
  length entries = 16%nat /\ Forall interval_well_formed entries.
Proof.
  unfold collecting_finite_registers_admitb.
  rewrite andb_true_iff, Nat.eqb_eq, forallb_forall, Forall_forall.
  setoid_rewrite machine_interval_valid_spec. reflexivity.
Qed.

Lemma collecting_finite_default_valid : interval_well_formed collecting_finite_default.
Proof. unfold collecting_finite_default, interval_well_formed; cbn.
  unfold word_minimum, word_maximum; lia. Qed.

Theorem collecting_finite_registers_admitb_meaning entries :
  collecting_finite_registers_admitb entries = true ->
  forall key, interval_well_formed (collecting_finite_registers_meaning entries key).
Proof.
  intros Hadmit key. apply collecting_finite_registers_admitb_spec in Hadmit as [_ Hvalid].
  unfold collecting_finite_registers_meaning. revert key; induction Hvalid; intros [|key];
    simpl; auto using collecting_finite_default_valid.
Qed.

Definition collecting_finite_registers_representation entries :=
  length entries = 16%nat /\ Forall interval_well_formed entries.
Definition collecting_finite_cache_representation capacity entries :=
  NoDup (map fst entries) /\ Forall (fun entry : Z * nat => (snd entry < capacity)%nat) entries.
Definition collecting_finite_task_representation capacity task :=
  collecting_finite_registers_representation (collecting_finite_task_operands task) /\
  Forall (fun result => interval_well_formed (snd result)) (collecting_finite_task_results task) /\
  collecting_finite_cache_representation capacity (collecting_finite_task_cache task).
Definition collecting_finite_slot_representation capacity slot := match slot with
| CollectingFiniteReusable _ => True
| CollectingFiniteActive task => collecting_finite_task_representation capacity task end.
Definition collecting_finite_slots_representation capacity slots :=
  collecting_finite_slot_representation capacity (collecting_finite_slot0 slots) /\
  collecting_finite_slot_representation capacity (collecting_finite_slot1 slots) /\
  collecting_finite_slot_representation capacity (collecting_finite_slot2 slots).
Definition collecting_finite_core_representation capacity core :=
  collecting_finite_registers_representation (collecting_finite_registers_state core) /\
  collecting_finite_slots_representation capacity (collecting_finite_core_slots core) /\
  collecting_finite_cache_representation capacity (collecting_finite_cache_state core).

Theorem collecting_finite_task_admitb_spec capacity task :
  collecting_finite_task_admitb capacity task = true <->
  collecting_finite_task_representation capacity task.
Proof.
  unfold collecting_finite_task_admitb, collecting_finite_task_representation,
    collecting_finite_registers_representation, collecting_finite_cache_representation.
  rewrite !andb_true_iff, collecting_finite_registers_admitb_spec,
    collecting_finite_cache_admitb_spec, forallb_forall, !Forall_forall.
  setoid_rewrite machine_interval_valid_spec. tauto.
Qed.

Theorem collecting_finite_slot_admitb_spec capacity slot :
  collecting_finite_slot_admitb capacity slot = true <->
  collecting_finite_slot_representation capacity slot.
Proof. destruct slot; simpl; [tauto|apply collecting_finite_task_admitb_spec]. Qed.

Theorem collecting_finite_slots_admitb_spec capacity slots :
  collecting_finite_slots_admitb capacity slots = true <->
  collecting_finite_slots_representation capacity slots.
Proof.
  unfold collecting_finite_slots_admitb, collecting_finite_slots_representation.
  rewrite !andb_true_iff, !collecting_finite_slot_admitb_spec. tauto.
Qed.

Theorem collecting_finite_core_admitb_spec capacity core :
  collecting_finite_core_admitb capacity core = true <->
  collecting_finite_core_representation capacity core.
Proof.
  unfold collecting_finite_core_admitb, collecting_finite_core_representation,
    collecting_finite_registers_representation, collecting_finite_cache_representation.
  rewrite !andb_true_iff, collecting_finite_registers_admitb_spec,
    collecting_finite_slots_admitb_spec, collecting_finite_cache_admitb_spec. tauto.
Qed.

Print Assumptions collecting_finite_core_leb_contains.
Print Assumptions collecting_finite_registers_admitb_meaning.
Print Assumptions collecting_finite_core_admitb_spec.
