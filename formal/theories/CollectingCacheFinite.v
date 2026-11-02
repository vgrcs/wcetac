(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Finite must-cache promises for certificates.  An age is an upper bound,
   not an exact LRU position: missing and repeated ages are admissible.
   These lists are an executable domain representation, not constant-time
   arrays. Counting key comparisons separately from their bit cost: lookup
   and access are linear in list length, duplicate admission is quadratic,
   and inclusion is bounded by the product of the two list lengths.
   These costs belong to domain operations in the checker complexity bound. *)
From Stdlib Require Import List ZArith Arith Bool Lia.
From WcetProof Require Import CacheLRU CollectingCache.
Import ListNotations.

Definition collecting_finite_cache := list (Z * nat).

Fixpoint collecting_finite_cache_lookup (entries : collecting_finite_cache)
    (address : Z) : option nat :=
  match entries with
  | [] => None
  | (key, age) :: rest =>
      if Z.eq_dec address key then Some age
      else collecting_finite_cache_lookup rest address
  end.

Definition collecting_finite_cache_gamma (entries : collecting_finite_cache)
    : @age_cache Z Z :=
  fun address => match collecting_finite_cache_lookup entries address with
    | Some age => Some (age, address)
    | None => None end.

Fixpoint collecting_finite_cache_nodupb (keys : list Z) :=
  match keys with
  | [] => true
  | key :: rest => negb (existsb (Z.eqb key) rest) &&
      collecting_finite_cache_nodupb rest
  end.

Lemma collecting_finite_cache_absent_spec keys address :
  existsb (Z.eqb address) keys = false <-> ~ In address keys.
Proof.
  induction keys as [|key rest IH]; simpl; [tauto|].
  rewrite orb_false_iff, Z.eqb_neq, IH. intuition congruence.
Qed.

Lemma collecting_finite_cache_nodupb_spec keys :
  collecting_finite_cache_nodupb keys = true <-> NoDup keys.
Proof.
  induction keys as [|key rest IH]; simpl.
  - split; intros; constructor || reflexivity.
  - rewrite andb_true_iff, negb_true_iff, collecting_finite_cache_absent_spec, IH.
    split; [intros [Habsent Hrest]; constructor; assumption|].
    intros H; inversion H; auto.
Qed.

Definition collecting_finite_cache_admitb capacity (entries : collecting_finite_cache) :=
  collecting_finite_cache_nodupb (map fst entries) &&
  forallb (fun entry => snd entry <? capacity) entries.

Lemma collecting_finite_cache_lookup_member entries address age :
  collecting_finite_cache_lookup entries address = Some age ->
  In (address, age) entries.
Proof.
  induction entries as [|[key bound] rest IH]; simpl; [discriminate|].
  destruct (Z.eq_dec address key) as [->|Hneq].
  - intros H; inversion H; subst; auto.
  - intros H; right; apply IH; exact H.
Qed.

Lemma collecting_finite_cache_lookup_none entries address :
  collecting_finite_cache_lookup entries address = None <->
  ~ In address (map fst entries).
Proof.
  induction entries as [|[key bound] rest IH]; simpl; [tauto|].
  destruct (Z.eq_dec address key) as [->|Hneq]; [split; intuition discriminate|].
  rewrite IH. intuition congruence.
Qed.

Theorem collecting_finite_cache_admitb_spec capacity entries :
  collecting_finite_cache_admitb capacity entries = true <->
  NoDup (map fst entries) /\
  Forall (fun entry => snd entry < capacity) entries.
Proof.
  unfold collecting_finite_cache_admitb. rewrite andb_true_iff.
  rewrite collecting_finite_cache_nodupb_spec, forallb_forall, Forall_forall.
  setoid_rewrite Nat.ltb_lt. reflexivity.
Qed.

Theorem collecting_finite_cache_admitb_sound capacity entries :
  collecting_finite_cache_admitb capacity entries = true ->
  cache_admitted capacity (fun address : Z => address)
    (collecting_finite_cache_gamma entries).
Proof.
  intros Hadmit address age value Hlookup.
  apply collecting_finite_cache_admitb_spec in Hadmit as [_ Hages].
  unfold collecting_finite_cache_gamma in Hlookup.
  destruct (collecting_finite_cache_lookup entries address) as [bound|] eqn:Hbound;
    [|discriminate].
  inversion Hlookup; subst bound value. split; [|reflexivity].
  rewrite Forall_forall in Hages.
  exact (Hages (address, age) (collecting_finite_cache_lookup_member _ _ _ Hbound)).
Qed.

(* lower is more informative; every promise made by upper must be justified
   by a lower promise with at most that age.  Extra lower promises are fine. *)
Definition collecting_finite_cache_leb (lower upper : collecting_finite_cache) :=
  forallb (fun entry =>
    match collecting_finite_cache_lookup lower (fst entry) with
    | Some age => age <=? snd entry
    | None => false
    end) upper.

Theorem collecting_finite_cache_leb_information lower upper :
  collecting_finite_cache_leb lower upper = true ->
  cache_information_le (collecting_finite_cache_gamma lower)
    (collecting_finite_cache_gamma upper).
Proof.
  unfold collecting_finite_cache_leb, cache_information_le.
  rewrite forallb_forall. intros Hle address age value Hlookup.
  unfold collecting_finite_cache_gamma in Hlookup.
  destruct (collecting_finite_cache_lookup upper address) as [bound|] eqn:Hbound;
    [|discriminate].
  inversion Hlookup; subst bound value.
  specialize (Hle (address, age) (collecting_finite_cache_lookup_member _ _ _ Hbound)).
  simpl in Hle.
  destruct (collecting_finite_cache_lookup lower address) as [lower_age|] eqn:Hlower;
    [|discriminate].
  apply Nat.leb_le in Hle. exists lower_age; split; [|exact Hle].
  unfold collecting_finite_cache_gamma. rewrite Hlower. reflexivity.
Qed.

Theorem collecting_finite_cache_leb_contains lower upper concrete :
  collecting_finite_cache_leb lower upper = true ->
  cache_contains (collecting_finite_cache_gamma lower) concrete ->
  cache_contains (collecting_finite_cache_gamma upper) concrete.
Proof.
  intros Hle Hcontains address age value Hlookup.
  destruct (collecting_finite_cache_leb_information lower upper Hle
    address age value Hlookup) as [lower_age [Hlower Hage]].
  destruct (Hcontains address lower_age value Hlower) as [actual [Hactual Hle']].
  exists actual; split; [exact Hactual|lia].
Qed.

Fixpoint collecting_finite_cache_age_others capacity
    (entries : collecting_finite_cache) (accessed : Z) : collecting_finite_cache :=
  match entries with
  | [] => []
  | (key, age) :: rest =>
      if Z.eq_dec key accessed then collecting_finite_cache_age_others capacity rest accessed
      else if S age <? capacity
           then (key, S age) :: collecting_finite_cache_age_others capacity rest accessed
           else collecting_finite_cache_age_others capacity rest accessed
  end.

Definition collecting_finite_cache_access capacity entries accessed :=
  match capacity with
  | 0 => []
  | S _ => (accessed, 0) :: collecting_finite_cache_age_others capacity entries accessed
  end.

Lemma collecting_finite_cache_age_others_member capacity entries accessed address age :
  In (address, age) (collecting_finite_cache_age_others capacity entries accessed) ->
  exists previous,
    In (address, previous) entries /\ address <> accessed /\
    age = S previous /\ age < capacity.
Proof.
  induction entries as [|[key bound] rest IH]; simpl; [contradiction|].
  destruct (Z.eq_dec key accessed) as [Heq|Hneq].
  - intros Hin. destruct (IH Hin) as [old [Hin' Hrest]]. exists old; auto.
  - destruct (S bound <? capacity) eqn:Hcap.
    + intros [Heq|Hin].
      * inversion Heq; subst. exists bound. apply Nat.ltb_lt in Hcap; auto.
      * destruct (IH Hin) as [old [Hin' Hrest]]. exists old; auto.
    + intros Hin. destruct (IH Hin) as [old [Hin' Hrest]]. exists old; auto.
Qed.

Lemma collecting_finite_cache_age_others_absent capacity entries accessed address :
  ~ In address (map fst entries) ->
  collecting_finite_cache_lookup
    (collecting_finite_cache_age_others capacity entries accessed) address = None.
Proof.
  intros Hnot. apply collecting_finite_cache_lookup_none.
  intros Hin. apply in_map_iff in Hin as [[key age] [Heq Hin]]; simpl in Heq; subst key.
  apply collecting_finite_cache_age_others_member in Hin as [old [Hin _]].
  apply Hnot. apply in_map_iff. exists (address, old); auto.
Qed.

Lemma collecting_finite_cache_age_others_accessed capacity entries accessed :
  collecting_finite_cache_lookup
    (collecting_finite_cache_age_others capacity entries accessed) accessed = None.
Proof.
  apply collecting_finite_cache_lookup_none.
  intros Hin. apply in_map_iff in Hin as [[key age] [Heq Hin]]; simpl in Heq; subst key.
  apply collecting_finite_cache_age_others_member in Hin as [old [_ [Hneq _]]].
  contradiction.
Qed.

Lemma collecting_finite_cache_age_others_lookup capacity entries accessed address :
  NoDup (map fst entries) -> address <> accessed ->
  collecting_finite_cache_lookup
    (collecting_finite_cache_age_others capacity entries accessed) address =
  match collecting_finite_cache_lookup entries address with
  | Some age => if S age <? capacity then Some (S age) else None
  | None => None
  end.
Proof.
  induction entries as [|[key bound] rest IH]; simpl; [reflexivity|].
  intros Hdup Hneq. inversion Hdup as [|head tail Habsent Hrest]; subst.
  destruct (Z.eq_dec key accessed) as [Heq|Hkey].
  - subst key. destruct (Z.eq_dec address accessed); [contradiction|].
    apply IH; assumption.
  - destruct (S bound <? capacity) eqn:Hcap.
    + simpl. destruct (Z.eq_dec address key) as [->|Haddress].
      * rewrite Hcap; reflexivity.
      * apply IH; assumption.
    + destruct (Z.eq_dec address key) as [->|Haddress].
      * rewrite Hcap. apply collecting_finite_cache_age_others_absent; exact Habsent.
      * apply IH; assumption.
Qed.

Theorem collecting_finite_cache_access_interpretation capacity entries accessed :
  NoDup (map fst entries) -> forall address,
  collecting_finite_cache_gamma (collecting_finite_cache_access capacity entries accessed) address =
  cache_must_access Z.eq_dec capacity (fun address : Z => address)
    (collecting_finite_cache_gamma entries) accessed address.
Proof.
  intros Hdup address. unfold collecting_finite_cache_access,
    cache_must_access, cache_keep, collecting_finite_cache_gamma.
  destruct capacity as [|slots].
  - simpl. destruct (Z.eq_dec address accessed); [reflexivity|].
    destruct (collecting_finite_cache_lookup entries address); reflexivity.
  - simpl. destruct (Z.eq_dec address accessed) as [->|Hneq]; [reflexivity|].
    rewrite collecting_finite_cache_age_others_lookup by assumption.
    destruct (collecting_finite_cache_lookup entries address) as [age|]; [|reflexivity].
    destruct (S age <? S slots); reflexivity.
Qed.

Lemma collecting_finite_cache_age_others_nodup capacity entries accessed :
  NoDup (map fst entries) ->
  NoDup (map fst (collecting_finite_cache_age_others capacity entries accessed)).
Proof.
  induction entries as [|[key bound] rest IH]; simpl; [constructor|].
  intros Hdup. inversion Hdup as [|head tail Habsent Hrest]; subst.
  destruct (Z.eq_dec key accessed); [apply IH; exact Hrest|].
  destruct (S bound <? capacity); [|apply IH; exact Hrest].
  simpl. constructor; [|apply IH; exact Hrest].
  apply collecting_finite_cache_lookup_none.
  apply collecting_finite_cache_age_others_absent; exact Habsent.
Qed.

Theorem collecting_finite_cache_access_admitb capacity entries accessed :
  NoDup (map fst entries) ->
  collecting_finite_cache_admitb capacity
    (collecting_finite_cache_access capacity entries accessed) = true.
Proof.
  intros Hdup. apply collecting_finite_cache_admitb_spec.
  unfold collecting_finite_cache_access. destruct capacity as [|slots].
  - split; constructor.
  - split.
    + simpl. constructor.
      * apply collecting_finite_cache_lookup_none,
          collecting_finite_cache_age_others_accessed.
      * apply collecting_finite_cache_age_others_nodup; exact Hdup.
    + constructor; [simpl; lia|]. apply Forall_forall.
      intros [address age] Hin; simpl.
      apply collecting_finite_cache_age_others_member in Hin.
      destruct Hin as [previous [_ [_ [_ Hcap]]]]. exact Hcap.
Qed.

Theorem collecting_finite_cache_access_contains capacity entries concrete accessed :
  NoDup (map fst entries) ->
  cache_contains (collecting_finite_cache_gamma entries) concrete ->
  cache_contains
    (collecting_finite_cache_gamma
      (collecting_finite_cache_access capacity entries accessed))
    (cache_concrete_access Z.eq_dec capacity (fun address : Z => address)
      concrete accessed).
Proof.
  intros Hdup Hcontains address age value Hlookup.
  rewrite collecting_finite_cache_access_interpretation in Hlookup by exact Hdup.
  exact (cache_must_access_contains Z.eq_dec capacity (fun address : Z => address)
    (collecting_finite_cache_gamma entries) concrete accessed Hcontains
    address age value Hlookup).
Qed.

Print Assumptions collecting_finite_cache_admitb_sound.
Print Assumptions collecting_finite_cache_leb_contains.
Print Assumptions collecting_finite_cache_access_interpretation.
Print Assumptions collecting_finite_cache_access_admitb.
Print Assumptions collecting_finite_cache_access_contains.
