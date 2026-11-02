(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Executable finite reification of collecting states. Register keys 0..15
   are sampled exactly; all other keys are interpreted as the signed-word
   interval. Caches retain only sampled promises whose stored immutable
   instruction value equals their address. Unsampled facts are forgotten.

   The address universe is an arbitrary finite list supplied to this
   operation, not a claim that the original cache has finite support. The
   containment theorem requires neither universe completeness, duplicate
   freedom, reachability nor producer origin. Representation admission can
   separately reject duplicates or malformed sampled intervals. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import RegisterIdentity Word32 MachineInstructions
  MachineRoundCore CacheLRU CollectingSlots CollectingCacheFinite CollectingFinite.
Import ListNotations.
Local Open Scope nat_scope.

Definition collecting_reify_registers (registers : register_file signed_interval)
    : collecting_finite_registers := map registers (seq 0 16).

Lemma collecting_reify_nth_seq (registers : register_file signed_interval) count start key :
  key < count ->
  nth key (map registers (seq start count)) collecting_finite_default = registers (start + key).
Proof.
  revert start key. induction count as [|count IH]; intros start key Hkey; [lia|].
  destruct key as [|key]; simpl; [now rewrite Nat.add_0_r|].
  rewrite IH by lia. f_equal. lia.
Qed.

Lemma collecting_reify_registers_length registers :
  length (collecting_reify_registers registers) = 16.
Proof. unfold collecting_reify_registers. rewrite length_map, length_seq. reflexivity. Qed.

Lemma collecting_reify_registers_key registers key : key < 16 ->
  collecting_finite_registers_meaning (collecting_reify_registers registers) key = registers key.
Proof.
  intro Hkey. unfold collecting_finite_registers_meaning, collecting_reify_registers.
  rewrite collecting_reify_nth_seq by exact Hkey. reflexivity.
Qed.

Lemma collecting_reify_registers_outside registers key : 16 <= key ->
  collecting_finite_registers_meaning (collecting_reify_registers registers) key =
    collecting_finite_default.
Proof.
  intro Hkey. unfold collecting_finite_registers_meaning.
  apply nth_overflow. rewrite collecting_reify_registers_length. exact Hkey.
Qed.

Theorem collecting_reify_registers_contains abstract concrete :
  machine_registers_gamma abstract concrete ->
  machine_registers_gamma
    (collecting_finite_registers_meaning (collecting_reify_registers abstract)) concrete.
Proof.
  intros Hgamma key. destruct (lt_dec key 16) as [Hkey|Hkey].
  - rewrite collecting_reify_registers_key by exact Hkey. apply Hgamma.
  - rewrite collecting_reify_registers_outside by lia.
    specialize (Hgamma key). unfold interval_gamma, collecting_finite_default in *.
    simpl. tauto.
Qed.

Fixpoint collecting_reify_cache (universe : list Z) (cache : machine_round_cache)
    : collecting_finite_cache :=
  match universe with
  | [] => []
  | address :: rest =>
      match cache address with
      | Some (age, value) =>
          if Z.eq_dec address value
          then (address, age) :: collecting_reify_cache rest cache
          else collecting_reify_cache rest cache
      | None => collecting_reify_cache rest cache
      end
  end.

Lemma collecting_reify_cache_member universe cache address age :
  In (address, age) (collecting_reify_cache universe cache) ->
  cache address = Some (age, address).
Proof.
  induction universe as [|key rest IH]; simpl; [contradiction|].
  destruct (cache key) as [[bound value]|] eqn:Hcache; [|exact IH].
  destruct (Z.eq_dec key value) as [Heq|Hneq]; [|exact IH].
  intros [Hhead|Hin].
  - inversion Hhead; subst. exact Hcache.
  - apply IH; exact Hin.
Qed.

Lemma collecting_reify_cache_lookup universe cache address age :
  collecting_finite_cache_lookup (collecting_reify_cache universe cache) address = Some age ->
  cache address = Some (age, address).
Proof.
  intro Hlookup. apply collecting_reify_cache_member with (universe := universe).
  eapply collecting_finite_cache_lookup_member; eauto.
Qed.

Theorem collecting_reify_cache_information universe cache :
  cache_information_le cache (collecting_finite_cache_gamma (collecting_reify_cache universe cache)).
Proof.
  intros address age value Hlookup. unfold collecting_finite_cache_gamma in Hlookup.
  destruct (collecting_finite_cache_lookup (collecting_reify_cache universe cache) address)
    as [bound|] eqn:Hbound; [|discriminate].
  inversion Hlookup; subst bound value. exists age. split; [|lia].
  eapply collecting_reify_cache_lookup; eauto.
Qed.

Theorem collecting_reify_cache_contains universe abstract concrete :
  cache_contains abstract concrete ->
  cache_contains (collecting_finite_cache_gamma (collecting_reify_cache universe abstract)) concrete.
Proof.
  intros Hgamma address age value Hlookup.
  destruct (collecting_reify_cache_information universe abstract address age value Hlookup)
    as [previous [Hprevious Hage]].
  destruct (Hgamma address previous value Hprevious) as [actual [Hactual Hbound]].
  exists actual. split; [exact Hactual|lia].
Qed.

Definition collecting_reify_task universe task := CollectingFiniteTask
  (collecting_task_occurrence task) (collecting_task_sequential_pc task)
  (collecting_task_phase task) (collecting_reify_registers (collecting_task_operands task))
  (collecting_task_results task) (collecting_reify_cache universe (collecting_task_cache task)).

Definition collecting_reify_slot universe slot := match slot with
| CollectingReusable reuse => CollectingFiniteReusable reuse
| CollectingActive task => CollectingFiniteActive (collecting_reify_task universe task)
end.

Definition collecting_reify_slots universe slots := CollectingFiniteSlots
  (collecting_reify_slot universe (collecting_slot0 slots))
  (collecting_reify_slot universe (collecting_slot1 slots))
  (collecting_reify_slot universe (collecting_slot2 slots)).

Definition collecting_reify universe core := CollectingFiniteCore
  (collecting_reify_registers (collecting_registers core)) (collecting_fetch_pc core)
  (collecting_reify_slots universe (collecting_core_slots core))
  (collecting_next_issue core) (collecting_next_request core)
  (collecting_reify_cache universe (collecting_cache core)).

Theorem collecting_reify_task_contains universe abstract concrete :
  collecting_task_gamma abstract concrete ->
  collecting_task_gamma (collecting_finite_task_meaning (collecting_reify_task universe abstract)) concrete.
Proof.
  intro Hgamma. destruct Hgamma. constructor; simpl; auto.
  - apply collecting_reify_registers_contains; assumption.
  - apply collecting_reify_cache_contains; assumption.
Qed.

Theorem collecting_reify_slot_contains universe abstract concrete :
  collecting_slot_gamma abstract concrete ->
  collecting_slot_gamma (collecting_finite_slot_meaning (collecting_reify_slot universe abstract)) concrete.
Proof.
  intro Hgamma. destruct Hgamma; simpl; constructor.
  apply collecting_reify_task_contains; assumption.
Qed.

Theorem collecting_reify_slots_contains universe abstract concrete :
  collecting_slots_gamma abstract concrete ->
  collecting_slots_gamma (collecting_finite_slots_meaning (collecting_reify_slots universe abstract)) concrete.
Proof.
  intros [H0 H1 H2]. constructor; simpl; apply collecting_reify_slot_contains; assumption.
Qed.

Theorem collecting_reify_contains universe abstract concrete :
  collecting_core_gamma abstract concrete ->
  collecting_core_gamma (collecting_finite_core_meaning (collecting_reify universe abstract)) concrete.
Proof.
  intro Hgamma. destruct Hgamma. constructor; simpl; auto.
  - apply collecting_reify_registers_contains; assumption.
  - apply collecting_reify_slots_contains; assumption.
  - apply collecting_reify_cache_contains; assumption.
Qed.

Print Assumptions collecting_reify_registers_contains.
Print Assumptions collecting_reify_cache_contains.
Print Assumptions collecting_reify_contains.
