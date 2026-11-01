(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Age-map interpretation of Analyzer/LRU.hs mergeMustLRU/access and
   Arm/Memory.hs updateCache: insert age zero, remove the old occurrence,
   increment every other age, and discard ages beyond capacity.  This
   deliberately overages some hits relative to exact concrete LRU.

   A map has one entry per address, reflecting canonicalInstructions' unique
   address admission.  Admitted values equal immutable instruction memory.
   This file proves the semantic map operations, not Haskell Data.Sequence /
   Data.Map implementations or the pipeline's common event-history property. *)
From Stdlib Require Import List Arith Lia Bool.
From WcetProof Require Import LRCache.
Import ListNotations.

Section AgeCache.
Context {Address Value : Type}.
Variable address_eq_dec : forall x y : Address, {x = y} + {x <> y}.
Variable value_eq_dec : forall x y : Value, {x = y} + {x <> y}.
Variable capacity : nat.
Variable instruction : Address -> Value.

Definition age_cache := Address -> option (nat * Value).
(* No definite residency facts: this is not an unreachable-state bottom.
   Cold initialization uses this map on both the abstract and concrete sides. *)
Definition cache_empty : age_cache := fun _ => None.
Definition cache_keep age value : option (nat * Value) :=
  if age <? capacity then Some (age, value) else None.
Definition cache_admitted (c : age_cache) : Prop :=
  forall address age value, c address = Some (age, value) ->
    age < capacity /\ value = instruction address.

Definition cache_hit (c : age_cache) address : bool :=
  match c address with Some _ => true | None => false end.
Definition cache_contains (abstract concrete : age_cache) : Prop :=
  forall address age value, abstract address = Some (age, value) ->
    exists actual_age,
      concrete address = Some (actual_age, value) /\ actual_age <= age.

(* The prototype increments every OTHER address even on a hit. *)
Definition cache_must_access (c : age_cache) accessed : age_cache :=
  fun address =>
    if address_eq_dec address accessed then cache_keep 0 (instruction accessed)
    else match c address with
         | None => None
         | Some (age, value) => cache_keep (S age) value
         end.

(* Exact LRU increments only entries more recent than the accessed entry;
   on a miss every old entry ages. *)
Definition cache_concrete_access (c : age_cache) accessed : age_cache :=
  fun address =>
    if address_eq_dec address accessed then cache_keep 0 (instruction accessed)
    else match c address with
         | None => None
         | Some (age, value) =>
             match c accessed with
             | None => cache_keep (S age) value
             | Some (access_age, _) =>
                 cache_keep (if age <? access_age then S age else age) value
             end
         end.

Definition cache_must_join (left right : age_cache) : age_cache :=
  fun address =>
    match left address, right address with
    | Some (left_age, left_value), Some (right_age, right_value) =>
        if value_eq_dec left_value right_value
        then Some (Nat.max left_age right_age, left_value)
        else None
    | _, _ => None
    end.

Lemma cache_keep_some age value result_age result_value :
  cache_keep age value = Some (result_age, result_value) ->
  result_age = age /\ result_value = value /\ age < capacity.
Proof.
  unfold cache_keep. destruct (age <? capacity) eqn:Hage; [|discriminate].
  intros H. inversion H; subst. apply Nat.ltb_lt in Hage. auto.
Qed.
Lemma cache_keep_present age value :
  age < capacity -> cache_keep age value = Some (age, value).
Proof. intros H. unfold cache_keep. apply Nat.ltb_lt in H. rewrite H. reflexivity. Qed.

Theorem cache_must_hit_sound abstract concrete address :
  cache_contains abstract concrete ->
  cache_hit abstract address = true -> cache_hit concrete address = true.
Proof.
  intros Hcontains. unfold cache_hit.
  destruct (abstract address) as [[age value]|] eqn:Hlookup; [|discriminate].
  intros _. destruct (Hcontains address age value Hlookup) as [actual [Hactual _]].
  rewrite Hactual. reflexivity.
Qed.

Theorem cache_must_access_contains abstract concrete accessed :
  cache_contains abstract concrete ->
  cache_contains (cache_must_access abstract accessed)
                 (cache_concrete_access concrete accessed).
Proof.
  intros Hcontains address age value Hlookup.
  unfold cache_must_access in Hlookup. unfold cache_concrete_access.
  destruct (address_eq_dec address accessed) as [Heq|Hneq].
  - apply cache_keep_some in Hlookup as [-> [-> Hcapacity]].
    exists 0. split; [apply cache_keep_present; exact Hcapacity|lia].
  - destruct (abstract address) as [[old_age old_value]|] eqn:Hold; [|discriminate].
    apply cache_keep_some in Hlookup as [-> [-> Hcapacity]].
    destruct (Hcontains address old_age old_value Hold) as [actual [Hactual Hle]].
    rewrite Hactual. destruct (concrete accessed) as [[access_age access_value]|].
    + destruct (actual <? access_age).
      * exists (S actual). split; [apply cache_keep_present|]; lia.
      * exists actual. split; [apply cache_keep_present|]; lia.
    + exists (S actual). split; [apply cache_keep_present|]; lia.
Qed.

Theorem cache_join_contains_left left right concrete :
  cache_contains left concrete -> cache_contains (cache_must_join left right) concrete.
Proof.
  intros H address age value Hlookup. unfold cache_must_join in Hlookup.
  destruct (left address) as [[la lv]|] eqn:Hl; [|discriminate].
  destruct (right address) as [[ra rv]|] eqn:Hr; [|discriminate].
  destruct (value_eq_dec lv rv); [|discriminate]. inversion Hlookup; subst.
  destruct (H address la value Hl) as [actual [Hactual Hle]].
  exists actual. split; [exact Hactual|lia].
Qed.
Theorem cache_join_contains_right left right concrete :
  cache_contains right concrete -> cache_contains (cache_must_join left right) concrete.
Proof.
  intros H address age value Hlookup. unfold cache_must_join in Hlookup.
  destruct (left address) as [[la lv]|] eqn:Hl; [|discriminate].
  destruct (right address) as [[ra rv]|] eqn:Hr; [|discriminate].
  destruct (value_eq_dec lv rv); [|discriminate]. inversion Hlookup; subst.
  destruct (H address ra value Hr) as [actual [Hactual Hle]].
  exists actual. split; [exact Hactual|lia].
Qed.

Theorem cache_empty_admitted : cache_admitted cache_empty.
Proof. intros address age value H. discriminate. Qed.
Theorem cache_empty_contains concrete : cache_contains cache_empty concrete.
Proof. intros address age value H. discriminate. Qed.
Theorem cache_must_access_admitted c accessed :
  cache_admitted c -> cache_admitted (cache_must_access c accessed).
Proof.
  intros Hadmit address age value Hlookup. unfold cache_must_access in Hlookup.
  destruct (address_eq_dec address accessed) as [->|Hneq].
  - apply cache_keep_some in Hlookup as [-> [-> Hcapacity]]. auto.
  - destruct (c address) as [[old_age old_value]|] eqn:Hold; [|discriminate].
    apply cache_keep_some in Hlookup as [-> [-> Hcapacity]].
    destruct (Hadmit address old_age old_value Hold). auto.
Qed.
Theorem cache_concrete_access_admitted c accessed :
  cache_admitted c -> cache_admitted (cache_concrete_access c accessed).
Proof.
  intros Hadmit address age value Hlookup. unfold cache_concrete_access in Hlookup.
  destruct (address_eq_dec address accessed) as [->|Hneq].
  - apply cache_keep_some in Hlookup as [-> [-> Hcapacity]]. auto.
  - destruct (c address) as [[old_age old_value]|] eqn:Hold; [|discriminate].
    destruct (Hadmit address old_age old_value Hold) as [Holdcap Holdvalue].
    destruct (c accessed) as [[access_age access_value]|];
      apply cache_keep_some in Hlookup as [-> [-> Hcapacity]]; auto.
Qed.
Theorem cache_must_join_admitted left right :
  cache_admitted left -> cache_admitted right ->
  cache_admitted (cache_must_join left right).
Proof.
  intros Hl Hr address age value Hlookup. unfold cache_must_join in Hlookup.
  destruct (left address) as [[la lv]|] eqn:Hla; [|discriminate].
  destruct (right address) as [[ra rv]|] eqn:Hra; [|discriminate].
  destruct (value_eq_dec lv rv); [|discriminate]. inversion Hlookup; subst.
  destruct (Hl address la value Hla). destruct (Hr address ra value Hra).
  split; [lia|assumption].
Qed.

Definition cache_read (c : age_cache) address : Value :=
  match c address with Some (_, value) => value | None => instruction address end.
Theorem cache_read_immutable c address :
  cache_admitted c -> cache_read c address = instruction address.
Proof.
  intros H. unfold cache_read. destruct (c address) as [[age value]|] eqn:Heq;
    [exact (proj2 (H address age value Heq))|reflexivity].
Qed.
Theorem cache_zero_capacity_empty c :
  capacity = 0 -> cache_admitted c -> forall address, c address = None.
Proof.
  intros -> H address. destruct (c address) as [[age value]|] eqn:Heq; [|reflexivity].
  destruct (H address age value Heq). lia.
Qed.
Theorem cache_zero_capacity_access c accessed :
  capacity = 0 -> cache_admitted c ->
  forall address, cache_must_access c accessed address = c address.
Proof.
  intros Hzero Hadmit address. rewrite (cache_zero_capacity_empty c Hzero Hadmit address).
  unfold cache_must_access, cache_keep. rewrite Hzero.
  destruct (address_eq_dec address accessed); simpl; [reflexivity|].
  rewrite (cache_zero_capacity_empty c Hzero Hadmit address). reflexivity.
Qed.

(* Reverse inclusion of definite facts, with increasing age bounds. *)
Definition cache_information_le (a b : age_cache) := cache_contains b a.
Theorem cache_information_refl a : cache_information_le a a.
Proof. intros address age value H. exists age. auto. Qed.
Theorem cache_information_trans a b c :
  cache_information_le a b -> cache_information_le b c -> cache_information_le a c.
Proof.
  intros Hab Hbc address age value H.
  destruct (Hbc address age value H) as [ba [Hb Hble]].
  destruct (Hab address ba value Hb) as [aa [Ha Hale]].
  exists aa. split; [exact Ha|lia].
Qed.
Theorem cache_join_upper_left a b : cache_information_le a (cache_must_join a b).
Proof. apply cache_join_contains_left, cache_information_refl. Qed.
Theorem cache_join_upper_right a b : cache_information_le b (cache_must_join a b).
Proof. apply cache_join_contains_right, cache_information_refl. Qed.
Theorem cache_join_least a b upper :
  cache_information_le a upper -> cache_information_le b upper ->
  cache_information_le (cache_must_join a b) upper.
Proof.
  intros Ha Hb address age value Hupper.
  destruct (Ha address age value Hupper) as [aa [Haa Hale]].
  destruct (Hb address age value Hupper) as [ba [Hba Hble]].
  exists (Nat.max aa ba). split; [|lia]. unfold cache_must_join.
  rewrite Haa, Hba. destruct (value_eq_dec value value); [reflexivity|contradiction].
Qed.
Theorem cache_join_idempotent a address : cache_must_join a a address = a address.
Proof.
  unfold cache_must_join. destruct (a address) as [[age value]|]; [|reflexivity].
  destruct (value_eq_dec value value); [rewrite Nat.max_id; reflexivity|contradiction].
Qed.
Theorem cache_join_commutative a b address :
  cache_must_join a b address = cache_must_join b a address.
Proof.
  unfold cache_must_join. destruct (a address) as [[aa av]|], (b address) as [[ba bv]|];
    try reflexivity.
  destruct (value_eq_dec av bv) as [Heq|Hneq].
  - subst bv. destruct (value_eq_dec av av); [|contradiction].
    rewrite Nat.max_comm. reflexivity.
  - destruct (value_eq_dec bv av) as [Heq|Hneq2]; [|reflexivity].
    exfalso. apply Hneq. symmetry. exact Heq.
Qed.

Theorem cache_coordinated_history
    (events : list (@lr_cache_event Address age_cache)) abstract concrete :
  cache_contains abstract concrete ->
  cache_contains
    (lr_abstract_final cache_must_access cache_must_join abstract events)
    (lr_concrete_final cache_concrete_access concrete events) /\
  lr_concrete_misses cache_hit cache_concrete_access concrete events <=
  lr_abstract_misses cache_hit cache_must_access cache_must_join abstract events.
Proof.
  apply lr_coordinated_cache_history.
  - exact cache_must_hit_sound.
  - exact cache_must_access_contains.
  - intros a c extra H. apply cache_join_contains_left, H.
Qed.

(* List interpretation of the finite sequence of age buckets.  First-match
   lookup agrees with either Map.fromList bias on admitted unique addresses. *)
Fixpoint cache_line_lookup (line : list (Address * Value)) address : option Value :=
  match line with
  | [] => None
  | (key, value) :: rest =>
      if address_eq_dec address key then Some value else cache_line_lookup rest address
  end.
Fixpoint cache_bucket_lookup (buckets : list (list (Address * Value))) : age_cache :=
  fun address => match buckets with
  | [] => None
  | line :: rest => match cache_line_lookup line address with
      | Some value => Some (0, value)
      | None => match cache_bucket_lookup rest address with
                | Some (age, value) => Some (S age, value) | None => None end
      end
  end.
Definition cache_line_remove accessed (line : list (Address * Value)) :=
  filter (fun entry => if address_eq_dec (fst entry) accessed then false else true) line.
Definition cache_bucket_remove accessed (buckets : list (list (Address * Value))) := map (cache_line_remove accessed) buckets.
Definition cache_bucket_update buckets accessed :=
  match capacity with
  | 0 => buckets
  | S slots => [(accessed, instruction accessed)] ::
      firstn slots (cache_bucket_remove accessed buckets)
  end.

Lemma cache_line_lookup_remove line accessed address :
  cache_line_lookup (cache_line_remove accessed line) address =
    if address_eq_dec address accessed then None else cache_line_lookup line address.
Proof.
  induction line as [|[key value] rest IH]; simpl; unfold cache_line_remove in *; simpl in *.
  - destruct (address_eq_dec address accessed); reflexivity.
  - destruct (address_eq_dec key accessed) as [->|Hkey]; simpl.
    + rewrite IH. destruct (address_eq_dec address accessed); reflexivity.
    + destruct (address_eq_dec address key) as [Haddress|Haddress];
        destruct (address_eq_dec address accessed) as [Haccess|Haccess]; subst; try contradiction.
      * destruct (address_eq_dec key key); [reflexivity|contradiction].
      * rewrite IH. destruct (address_eq_dec accessed accessed); [reflexivity|contradiction].
      * rewrite IH. destruct (address_eq_dec address accessed); [contradiction|reflexivity].
Qed.

Lemma cache_bucket_lookup_remove buckets accessed address :
  cache_bucket_lookup (cache_bucket_remove accessed buckets) address =
  if address_eq_dec address accessed then None else cache_bucket_lookup buckets address.
Proof.
  induction buckets as [|line rest IH]; simpl.
  - destruct (address_eq_dec address accessed); reflexivity.
  - change (match cache_line_lookup (cache_line_remove accessed line) address with
      | Some value => Some (0, value)
      | None => match cache_bucket_lookup (cache_bucket_remove accessed rest) address with
        | Some (age, value) => Some (S age, value) | None => None end end =
      if address_eq_dec address accessed then None else cache_bucket_lookup (line :: rest) address).
    rewrite cache_line_lookup_remove, IH.
    destruct (address_eq_dec address accessed); [reflexivity|].
    simpl. destruct (cache_line_lookup line address); reflexivity.
Qed.
Lemma cache_age_succ_ltb a b : (S a <? S b) = (a <? b).
Proof. apply Bool.eq_true_iff_eq. rewrite !Nat.ltb_lt. lia. Qed.

Lemma cache_bucket_lookup_take count buckets address :
  cache_bucket_lookup (firstn count buckets) address =
  match cache_bucket_lookup buckets address with
  | Some (age, value) => if age <? count then Some (age, value) else None
  | None => None end.
Proof.
  revert buckets. induction count as [|count IH]; intros [|line rest]; simpl.
  - reflexivity.
  - destruct (cache_line_lookup line address) as [value|]; [reflexivity|].
    destruct (cache_bucket_lookup rest address) as [[age value]|]; simpl; [destruct age|]; reflexivity.
  - reflexivity.
  - destruct (cache_line_lookup line address) as [value|]; [reflexivity|].
    rewrite IH. destruct (cache_bucket_lookup rest address) as [[age value]|]; [|reflexivity].
    rewrite cache_age_succ_ltb. destruct (age <? count); reflexivity.
Qed.

Theorem cache_bucket_update_interpretation buckets accessed :
  List.length buckets = capacity -> forall address,
  cache_bucket_lookup (cache_bucket_update buckets accessed) address =
  cache_must_access (cache_bucket_lookup buckets) accessed address.
Proof.
  intros Hlength address. unfold cache_bucket_update, cache_must_access, cache_keep.
  destruct capacity as [|slots] eqn:Hcapacity.
  - apply length_zero_iff_nil in Hlength. subst buckets. simpl.
    destruct (address_eq_dec address accessed); reflexivity.
  - simpl. destruct (address_eq_dec address accessed) as [Heq|Hneq].
    + reflexivity.
    + rewrite cache_bucket_lookup_take, cache_bucket_lookup_remove.
      destruct (address_eq_dec address accessed); [contradiction|].
      destruct (cache_bucket_lookup buckets address) as [[age value]|]; [|reflexivity].
      rewrite cache_age_succ_ltb. destruct (age <? slots); reflexivity.
Qed.

Fixpoint cache_bucket_unique (buckets : list (list (Address * Value))) : Prop :=
  match buckets with
  | [] => True
  | line :: rest =>
      (forall address value, cache_line_lookup line address = Some value ->
        cache_bucket_lookup rest address = None) /\ cache_bucket_unique rest
  end.
Fixpoint cache_bucket_remove_first accessed (buckets : list (list (Address * Value))) :=
  match buckets with
  | [] => []
  | line :: rest =>
      match cache_line_lookup line accessed with
      | Some _ => cache_line_remove accessed line :: rest
      | None => line :: cache_bucket_remove_first accessed rest
      end
  end.
Lemma cache_line_remove_absent line accessed :
  cache_line_lookup line accessed = None -> cache_line_remove accessed line = line.
Proof.
  induction line as [|[key value] rest IH]; [reflexivity|].
  simpl. destruct (address_eq_dec accessed key) as [Heq|Hneq]; [discriminate|].
  intros H. unfold cache_line_remove; simpl.
  destruct (address_eq_dec key accessed) as [Heq|Hother].
  - exfalso. apply Hneq. symmetry. exact Heq.
  - f_equal. apply IH, H.
Qed.
Lemma cache_bucket_remove_absent buckets accessed :
  cache_bucket_lookup buckets accessed = None -> cache_bucket_remove accessed buckets = buckets.
Proof.
  induction buckets as [|line rest IH]; [reflexivity|].
  simpl. destruct (cache_line_lookup line accessed) as [value|] eqn:Hline; [discriminate|].
  destruct (cache_bucket_lookup rest accessed) as [[age value]|] eqn:Hrest; [discriminate|].
  intros _. change (cache_line_remove accessed line :: cache_bucket_remove accessed rest = line :: rest).
  rewrite cache_line_remove_absent by exact Hline. rewrite IH by reflexivity. reflexivity.
Qed.
Theorem cache_first_removal_matches_global buckets accessed :
  cache_bucket_unique buckets ->
  cache_bucket_remove_first accessed buckets = cache_bucket_remove accessed buckets.
Proof.
  induction buckets as [|line rest IH]; [reflexivity|].
  intros [Hcross Hrest]. simpl.
  destruct (cache_line_lookup line accessed) as [value|] eqn:Hline.
  - rewrite cache_bucket_remove_absent by (eapply Hcross; eauto). reflexivity.
  - rewrite cache_line_remove_absent by exact Hline. rewrite IH by exact Hrest. reflexivity.
Qed.
Definition cache_prototype_update buckets accessed :=
  match capacity with
  | 0 => buckets
  | S slots => [(accessed, instruction accessed)] ::
      firstn slots (cache_bucket_remove_first accessed buckets)
  end.
Theorem cache_prototype_update_interpretation buckets accessed :
  List.length buckets = capacity -> cache_bucket_unique buckets -> forall address,
  cache_bucket_lookup (cache_prototype_update buckets accessed) address =
  cache_must_access (cache_bucket_lookup buckets) accessed address.
Proof.
  intros Hlength Hunique address.
  assert (Heq : cache_prototype_update buckets accessed = cache_bucket_update buckets accessed).
  { unfold cache_prototype_update, cache_bucket_update.
    destruct capacity; [reflexivity|]. rewrite cache_first_removal_matches_global by exact Hunique.
    reflexivity. }
  rewrite Heq. apply cache_bucket_update_interpretation, Hlength.
Qed.

Lemma cache_line_lookup_member line address value :
  cache_line_lookup line address = Some value -> In (address, value) line.
Proof.
  induction line as [|[key entry] rest IH]; [discriminate|]. simpl.
  destruct (address_eq_dec address key) as [->|Hneq].
  - intros H. inversion H; subst. auto.
  - intros H. right. apply IH, H.
Qed.
Theorem cache_bucket_lookup_member buckets address age value :
  cache_bucket_lookup buckets address = Some (age, value) ->
  age < List.length buckets /\
  exists line, In line buckets /\ In (address, value) line.
Proof.
  revert age. induction buckets as [|line rest IH]; intros age; [discriminate|]. simpl.
  destruct (cache_line_lookup line address) as [entry|] eqn:Hline.
  - intros H. inversion H; subst. split; [lia|]. exists line. split; [auto|].
    apply cache_line_lookup_member, Hline.
  - destruct (cache_bucket_lookup rest address) as [[previous entry]|] eqn:Hrest;
      [|discriminate]. intros H. inversion H; subst.
    destruct (IH previous eq_refl) as [Hage [owner [Hin Hentry]]].
    split; [lia|]. exists owner. auto.
Qed.
Definition cache_bucket_addresses buckets :=
  flat_map (fun line : list (Address * Value) => map fst line) buckets.
Lemma cache_bucket_lookup_address buckets address age value :
  cache_bucket_lookup buckets address = Some (age, value) ->
  In address (cache_bucket_addresses buckets).
Proof.
  intros H. destruct (cache_bucket_lookup_member buckets address age value H)
    as [_ [line [Hline Hentry]]].
  unfold cache_bucket_addresses. apply in_flat_map. exists line. split; [exact Hline|].
  apply in_map_iff. exists (address, value). auto.
Qed.
Lemma cache_nodup_disjoint {T : Type} (left right : list T) :
  NoDup (left ++ right) -> forall x, In x left -> ~ In x right.
Proof.
  induction left as [|head rest IH]; simpl; [tauto|].
  intros H x [<-|Hin] Hright; inversion H; subst.
  - apply H2. apply in_or_app. auto.
  - eapply IH; eauto.
Qed.
Theorem cache_unique_addresses_imply_bucket_unique buckets :
  NoDup (cache_bucket_addresses buckets) -> cache_bucket_unique buckets.
Proof.
  induction buckets as [|line rest IH]; [exact (fun _ => I)|].
  change (NoDup (map fst line ++ cache_bucket_addresses rest) -> cache_bucket_unique (line :: rest)).
  intros H. split.
  - intros address value Hline.
    destruct (cache_bucket_lookup rest address) as [[age other]|] eqn:Hrest; [|reflexivity].
    exfalso. eapply (cache_nodup_disjoint (map fst line) (cache_bucket_addresses rest) H address).
    + apply in_map_iff. exists (address, value). split; [reflexivity|].
      apply cache_line_lookup_member, Hline.
    + eapply cache_bucket_lookup_address; eauto.
  - apply IH. eapply NoDup_app_remove_l; exact H.
Qed.
Theorem cache_bucket_admission buckets :
  List.length buckets = capacity ->
  (forall line, In line buckets -> forall address value,
    In (address, value) line -> value = instruction address) ->
  cache_admitted (cache_bucket_lookup buckets).
Proof.
  intros Hlength Hvalues address age value Hlookup.
  destruct (cache_bucket_lookup_member buckets address age value Hlookup)
    as [Hage [line [Hline Hentry]]]. split; [lia|].
  eapply Hvalues; eauto.
Qed.


Fixpoint cache_writeback (entries : list (Address * Value)) address : Value :=
  match entries with
  | [] => instruction address
  | (key, value) :: rest =>
      if address_eq_dec address key then value else cache_writeback rest address
  end.
Theorem cache_immutable_writeback entries :
  (forall address value, In (address, value) entries -> value = instruction address) ->
  forall address, cache_writeback entries address = instruction address.
Proof.
  induction entries as [|[key value] rest IH]; intros H address; [reflexivity|]. simpl.
  destruct (address_eq_dec address key) as [->|Hneq].
  - apply H. left. reflexivity.
  - apply IH. intros other item Hin. apply H. right. exact Hin.
Qed.
End AgeCache.

Print Assumptions cache_must_access_contains.
Print Assumptions cache_join_least.
Print Assumptions cache_coordinated_history.
Print Assumptions cache_prototype_update_interpretation.
Print Assumptions cache_unique_addresses_imply_bucket_unique.
Print Assumptions cache_immutable_writeback.
