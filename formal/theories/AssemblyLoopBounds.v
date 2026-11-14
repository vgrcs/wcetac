(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Standalone sequential assembly loop-bound instance. Exact signed Word32
   arithmetic, canonical register identity, stored CMP zero flag, direct BNE.
   This is an architectural instruction subset, not pipeline semantics.
   Only r0..r14 operands are meaningful in this subset (PC operand and CPSR
   accesses are outside it). The proved example uses r0/r1 exclusively.
   The immutable instruction image determines every next instruction/target.
   Potential and invariant obligations remain separate. *)
From Stdlib Require Import List ZArith Lia Bool.
From WcetProof Require Import RegisterIdentity Word32 PotentialCount.
From WcetProof Require Export AssemblyValueSemantics.
Import ListNotations.
Open Scope Z_scope.

Definition countdown_program : loop_program := fun p =>
  if Z.eqb p 0 then Some (LoopAdd R1 R1 1) else
  if Z.eqb p 4 then Some (LoopSub R0 R0 1) else
  if Z.eqb p 8 then Some (LoopCompareZero R0) else
  if Z.eqb p 12 then Some (LoopBranchNE 0) else None.
Definition countdown_initial n registers z :=
  LoopState 0 (register_write registers R0 n) z.
Definition countdown_terminal s := loop_pc s = 16.
Definition countdown_value s := register_read (loop_registers s) R0.
Definition countdown_increment s (_ : loop_state) := if Z.eqb (loop_pc s) 4 then 1 else 0.

(* One annotation per static PC, for arbitrary upper. No visit index, traversal
   budget, unfolded source, or reachable/producer-origin requirement. *)
Definition countdown_invariant upper s : Prop :=
  let p := loop_pc s in let r := countdown_value s in
  (p=0 /\ 1<=r<=upper) \/
  (p=4 /\ 1<=r<=upper) \/
  (p=8 /\ 0<=r<upper) \/
  (p=12 /\ 0<=r<upper /\ loop_zero s = Z.eqb r 0) \/
  (p=16 /\ r=0).

Lemma countdown_initial_invariant upper n registers z :
  1 <= n <= upper -> countdown_invariant upper (countdown_initial n registers z).
Proof. intro H; left; split; [reflexivity|exact H]. Qed.

Lemma countdown_next_zero registers z :
  loop_next countdown_program (LoopState 0 registers z) =
  Some (LoopState 4 (register_write registers R1
    (word_wrap (register_read registers R1+1))) z).
Proof. reflexivity. Qed.
Lemma countdown_next_four registers z :
  loop_next countdown_program (LoopState 4 registers z) =
  Some (LoopState 8 (register_write registers R0
    (word_wrap (register_read registers R0-1))) z).
Proof. reflexivity. Qed.
Lemma countdown_next_eight registers z :
  loop_next countdown_program (LoopState 8 registers z) =
  Some (LoopState 12 registers (Z.eqb (register_read registers R0) 0)).
Proof. reflexivity. Qed.
Lemma countdown_next_twelve registers z :
  loop_next countdown_program (LoopState 12 registers z) =
  Some (LoopState (if z then 16 else 0) registers z).
Proof. reflexivity. Qed.
Lemma countdown_next_exit registers z :
  loop_next countdown_program (LoopState 16 registers z) = None.
Proof. reflexivity. Qed.

Lemma countdown_sub_no_wrap upper r :
  upper <= word_maximum -> 1 <= r <= upper -> word_wrap (r-1) = r-1.
Proof. intros Hu Hr; apply word_wrap_signed_identity; unfold word_minimum in *; lia. Qed.

(* Preservation over EVERY represented state, including arbitrary accumulator
   contents and arbitrary old flags before CMP. *)
Theorem countdown_invariant_closed upper : upper <= word_maximum ->
  count_invariant_closed (loop_step countdown_program) (countdown_invariant upper).
Proof.
  intros Hu [p r z] t Hi Hstep.
  unfold countdown_invariant, countdown_value in Hi; cbn in Hi.
  unfold loop_step in Hstep.
  destruct Hi as [[-> Hr]|[[-> Hr]|[[-> Hr]|[[-> [Hr Hz]]|[-> Hr]]]]].
  - rewrite countdown_next_zero in Hstep; inversion Hstep; subst t.
    right; left; split; [reflexivity|exact Hr].
  - rewrite countdown_next_four in Hstep; inversion Hstep; subst t.
    right; right; left; split; [reflexivity|].
    unfold countdown_value; cbn [loop_registers]; rewrite register_write_same.
    rewrite (countdown_sub_no_wrap upper (register_read r R0) Hu Hr); cbv [register_read register_key canonical_register register_tag]; cbn; lia.
  - rewrite countdown_next_eight in Hstep; inversion Hstep; subst t.
    right; right; right; left; repeat split; auto; tauto.
  - rewrite countdown_next_twelve in Hstep; inversion Hstep; subst t.
    rewrite Hz; destruct (Z.eqb (r 0%nat) 0) eqn:He.
    + apply Z.eqb_eq in He; right; right; right; right; split; [reflexivity|exact He].
    + apply Z.eqb_neq in He; left; split; [reflexivity|]; unfold countdown_value, register_read, register_key; cbn; lia.
  - rewrite countdown_next_exit in Hstep; discriminate.
Qed.

Theorem countdown_potential_nonnegative upper s :
  countdown_invariant upper s -> 0 <= countdown_value s.
Proof. unfold countdown_invariant; intuition lia. Qed.

Theorem countdown_potential_exact upper : upper <= word_maximum ->
  forall s t, countdown_invariant upper s -> loop_step countdown_program s t ->
    countdown_value t + countdown_increment s t = countdown_value s.
Proof.
  intros Hu [p r z] t Hi Hstep.
  unfold countdown_invariant, countdown_value in Hi; cbn in Hi.
  unfold loop_step in Hstep.
  destruct Hi as [[-> Hr]|[[-> Hr]|[[-> Hr]|[[-> [Hr Hz]]|[-> Hr]]]]].
  - rewrite countdown_next_zero in Hstep; inversion Hstep; subst t; change (r 0%nat + 0 = r 0%nat); lia.
  - rewrite countdown_next_four in Hstep; inversion Hstep; subst t.
    unfold countdown_value, countdown_increment; cbn [loop_pc loop_registers].
    rewrite register_write_same, (countdown_sub_no_wrap upper (register_read r R0) Hu Hr); cbv [register_read register_key canonical_register register_tag]; cbn; lia.
  - rewrite countdown_next_eight in Hstep; inversion Hstep; subst t; change (r 0%nat + 0 = r 0%nat); lia.
  - rewrite countdown_next_twelve in Hstep; inversion Hstep; subst t.
    destruct z; change (r 0%nat + 0 = r 0%nat); lia.
  - rewrite countdown_next_exit in Hstep; discriminate.
Qed.

Theorem countdown_potential_local upper : upper <= word_maximum ->
  potential_local (loop_step countdown_program) countdown_increment
    (countdown_invariant upper) countdown_value.
Proof.
  intros Hu s t Hi Hstep; split.
  - unfold countdown_increment; destruct (Z.eqb (loop_pc s) 4); lia.
  - pose proof (countdown_potential_exact upper Hu s t Hi Hstep); lia.
Qed.

Theorem countdown_all_prefix_bound upper n registers z t count length :
  upper <= word_maximum -> 1 <= n <= upper ->
  counted_path (loop_step countdown_program) countdown_increment
    (countdown_initial n registers z) t count length -> 0 <= count <= n.
Proof.
  intros Hu Hn Hp.
  eapply potential_prefix_bound with (invariant:=countdown_invariant upper)
    (potential:=countdown_value); eauto using countdown_invariant_closed,
    countdown_potential_local, countdown_potential_nonnegative, countdown_initial_invariant.
  change (n <= n); lia.
Qed.

Theorem countdown_completed_count upper n registers z t count length :
  upper <= word_maximum -> 1 <= n <= upper ->
  counted_path (loop_step countdown_program) countdown_increment
    (countdown_initial n registers z) t count length -> countdown_terminal t -> count=n.
Proof.
  intros Hu Hn Hp Hterminal.
  pose proof (countdown_initial_invariant upper n registers z Hn) as Hi.
  pose proof (counted_path_invariant _ _ _ (countdown_invariant_closed upper Hu)
    _ _ _ _ Hp Hi) as Ht.
  pose proof (potential_prefix_exact _ _ _ _ (countdown_invariant_closed upper Hu)
    (countdown_potential_exact upper Hu) _ _ _ _ Hp Hi) as He.
  unfold countdown_invariant,countdown_terminal in *.
  assert (countdown_value t=0) by intuition lia.
  rewrite H in He.
  unfold countdown_value,countdown_initial in He; cbn in He.
  lia.
Qed.

(* Zero-count instructions still progress. This rank counts architectural
   steps, NOT time. Its phase depends only on the static PC. *)
Definition countdown_work s := 4 * countdown_value s +
  (if Z.eqb (loop_pc s) 4 then -1 else
   if Z.eqb (loop_pc s) 8 then 2 else
   if Z.eqb (loop_pc s) 12 then 1 else 0).
Definition countdown_rank s := Z.to_nat (countdown_work s).

Lemma countdown_work_nonnegative upper s : countdown_invariant upper s -> 0<=countdown_work s.
Proof.
  destruct s as [p r z]; unfold countdown_invariant,countdown_value; cbn.
  intros [[-> Hr]|[[-> Hr]|[[-> Hr]|[[-> [Hr Hz]]|[-> Hr]]]]];
    unfold countdown_work,countdown_value,register_read,register_write,register_key; cbn -[Z.mul]; lia.
Qed.

Lemma countdown_work_decreases upper : upper <= word_maximum ->
  forall s t, countdown_invariant upper s -> loop_step countdown_program s t ->
    countdown_work t = countdown_work s - 1.
Proof.
  intros Hu [p r z] t Hi Hstep.
  unfold countdown_invariant,countdown_value in Hi; cbn in Hi; unfold loop_step in Hstep.
  destruct Hi as [[-> Hr]|[[-> Hr]|[[-> Hr]|[[-> [Hr Hz]]|[-> Hr]]]]].
  - rewrite countdown_next_zero in Hstep; inversion Hstep; subst t.
    unfold countdown_work,countdown_value,register_read,register_write,register_key; cbn -[Z.mul]; lia.
  - rewrite countdown_next_four in Hstep; inversion Hstep; subst t.
    unfold countdown_work,countdown_value; cbn [loop_pc loop_registers].
    rewrite register_write_same, (countdown_sub_no_wrap upper (register_read r R0) Hu Hr); cbv [register_read register_key canonical_register register_tag]; cbn -[Z.mul]; lia.
  - rewrite countdown_next_eight in Hstep; inversion Hstep; subst t.
    unfold countdown_work,countdown_value,register_read,register_write,register_key; cbn -[Z.mul]; lia.
  - rewrite countdown_next_twelve in Hstep; inversion Hstep; subst t.
    destruct z; unfold countdown_work,countdown_value,register_read,register_write,register_key; cbn -[Z.mul]; lia.
  - rewrite countdown_next_exit in Hstep; discriminate.
Qed.

Theorem countdown_rank_decreases upper : upper <= word_maximum ->
  forall s t, countdown_invariant upper s -> loop_step countdown_program s t ->
    (countdown_rank t < countdown_rank s)%nat.
Proof.
  intros Hu s t Hi Hstep; unfold countdown_rank.
  apply Z2Nat.inj_lt.
  - apply (countdown_work_nonnegative upper).
    exact (countdown_invariant_closed upper Hu s t Hi Hstep).
  - exact (countdown_work_nonnegative upper s Hi).
  - rewrite (countdown_work_decreases upper Hu _ _ Hi Hstep); lia.
Qed.

Theorem countdown_progress upper s : countdown_invariant upper s ->
  countdown_terminal s \/ exists t, loop_step countdown_program s t.
Proof.
  destruct s as [p r z]; unfold countdown_invariant,countdown_value; cbn.
  intros [[-> Hr]|[[-> Hr]|[[-> Hr]|[[-> [Hr Hz]]|[-> Hr]]]]];
    try (right; eexists; reflexivity).
  left; reflexivity.
Qed.

Theorem countdown_terminates upper n registers z :
  upper <= word_maximum -> 1<=n<=upper -> exists t count length,
    counted_path (loop_step countdown_program) countdown_increment
      (countdown_initial n registers z) t count length /\
    countdown_terminal t /\ count=n.
Proof.
  intros Hu Hn.
  destruct (ranked_terminal_path _ _ _ _ (countdown_invariant_closed upper Hu)
    (countdown_rank_decreases upper Hu) (countdown_progress upper) countdown_increment
    _ (countdown_initial_invariant upper n registers z Hn)) as [t [c [k [Hp Ht]]]].
  exists t,c,k; repeat split; auto.
  eapply countdown_completed_count; eauto.
Qed.

Theorem countdown_no_infinite upper n registers z run :
  upper <= word_maximum -> 1<=n<=upper -> run 0%nat=countdown_initial n registers z ->
  ~ (forall k, loop_step countdown_program (run k) (run (S k))).
Proof.
  intros Hu Hn Hstart.
  eapply ranked_no_infinite with (invariant:=countdown_invariant upper) (rank:=countdown_rank);
    try exact (countdown_invariant_closed upper Hu);
    try exact (countdown_rank_decreases upper Hu).
  rewrite Hstart; now apply countdown_initial_invariant.
Qed.

(* Taken-backedge counts differ from body counts by one on a complete run.
   The potential's small PC-dependent offset moves the payment to BNE. *)
Definition countdown_back_increment s (_ : loop_state) :=
  if Z.eqb (loop_pc s) 12 && negb (loop_zero s) then 1 else 0.
Definition countdown_back_potential s := countdown_value s -
  (if Z.eqb (loop_pc s) 0 || Z.eqb (loop_pc s) 4 then 1 else 0).

Lemma countdown_back_nonnegative upper s : countdown_invariant upper s ->
  0 <= countdown_back_potential s.
Proof.
  destruct s as [p r z]; unfold countdown_invariant,countdown_value; cbn.
  intros [[-> Hr]|[[-> Hr]|[[-> Hr]|[[-> [Hr Hz]]|[-> Hr]]]]];
    unfold countdown_back_potential,countdown_value,register_read,register_key; cbn; lia.
Qed.

Lemma countdown_back_exact upper : upper <= word_maximum -> forall s t,
  countdown_invariant upper s -> loop_step countdown_program s t ->
  countdown_back_potential t + countdown_back_increment s t = countdown_back_potential s.
Proof.
  intros Hu [p r z] t Hi Hstep.
  unfold countdown_invariant,countdown_value in Hi; cbn in Hi; unfold loop_step in Hstep.
  destruct Hi as [[-> Hr]|[[-> Hr]|[[-> Hr]|[[-> [Hr Hz]]|[-> Hr]]]]].
  - rewrite countdown_next_zero in Hstep; inversion Hstep; subst t.
    change (r 0%nat - 1 + 0 = r 0%nat - 1); lia.
  - rewrite countdown_next_four in Hstep; inversion Hstep; subst t.
    change (word_wrap (r 0%nat-1)-0+0=r 0%nat-1).
    rewrite (countdown_sub_no_wrap upper _ Hu Hr); lia.
  - rewrite countdown_next_eight in Hstep; inversion Hstep; subst t.
    change (r 0%nat-0+0=r 0%nat-0); lia.
  - rewrite countdown_next_twelve in Hstep; inversion Hstep; subst t.
    destruct z; unfold countdown_back_potential,countdown_back_increment,
      countdown_value,register_read,register_key; cbn; lia.
  - rewrite countdown_next_exit in Hstep; discriminate.
Qed.

Theorem countdown_backedge_prefix_bound upper n registers z t count length :
  upper <= word_maximum -> 1 <= n <= upper ->
  counted_path (loop_step countdown_program) countdown_back_increment
    (countdown_initial n registers z) t count length -> 0 <= count <= n-1.
Proof.
  intros Hu Hn Hp.
  eapply potential_prefix_bound with (invariant:=countdown_invariant upper)
    (potential:=countdown_back_potential); eauto using countdown_back_nonnegative,
      countdown_initial_invariant.
  - exact (countdown_invariant_closed upper Hu).
  - intros s u Hi Hstep; split.
    + unfold countdown_back_increment; destruct (_ && _); lia.
    + pose proof (countdown_back_exact upper Hu _ _ Hi Hstep); lia.
  - change (n-1 <= n-1); lia.
Qed.

Theorem countdown_completed_backedges upper n registers z t count length :
  upper <= word_maximum -> 1 <= n <= upper ->
  counted_path (loop_step countdown_program) countdown_back_increment
    (countdown_initial n registers z) t count length -> countdown_terminal t -> count=n-1.
Proof.
  intros Hu Hn Hp Hterminal.
  pose proof (countdown_initial_invariant upper n registers z Hn) as Hi.
  pose proof (counted_path_invariant _ _ _ (countdown_invariant_closed upper Hu)
    _ _ _ _ Hp Hi) as Ht.
  pose proof (potential_prefix_exact _ _ _ _ (countdown_invariant_closed upper Hu)
    (countdown_back_exact upper Hu) _ _ _ _ Hp Hi) as He.
  unfold countdown_invariant,countdown_terminal in *.
  assert (countdown_value t=0) by intuition lia.
  unfold countdown_back_potential in He; rewrite Hterminal,H in He.
  change (count + (0-0) = n-1) in He; lia.
Qed.

Print Assumptions countdown_all_prefix_bound.
Print Assumptions countdown_terminates.
Print Assumptions countdown_no_infinite.
