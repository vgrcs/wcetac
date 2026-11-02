(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   Exact concrete LRU representation. This predicate is deliberately separate
   from must-cache age bounds: abstract joins and conservative overaging may
   have missing or repeated ages. Concrete caches have immutable values and
   exactly one resident at each age in a bounded prefix. No reachability or
   producer-origin premise is used. *)
From Stdlib Require Import List ListDec Arith Bool Lia.
From WcetProof Require Import CacheLRU.
Import ListNotations.

Section ExactCache.
Context {Address Value : Type}.
Variable address_eq_dec : forall x y : Address, {x=y}+{x<>y}.
Variable value_eq_dec : forall x y : Value, {x=y}+{x<>y}.
Variable capacity : nat.
Variable instruction : Address -> Value.

Definition cache_age_unique (cache : @age_cache Address Value) :=
  forall first second age first_value second_value,
    cache first = Some (age,first_value) ->
    cache second = Some (age,second_value) -> first=second.
Definition cache_prefix (cache : @age_cache Address Value) count :=
  forall age, age < count <-> exists address value, cache address = Some (age,value).
Definition cache_exact_representation (cache : @age_cache Address Value) :=
  cache_admitted capacity instruction cache /\ cache_age_unique cache /\
  exists count, count <= capacity /\ cache_prefix cache count.

Lemma cache_exact_empty : cache_exact_representation (fun _ => None).
Proof.
  split; [intros a age v H; discriminate|]. split.
  - intros a b age x y H; discriminate.
  - exists 0; split; [lia|]. intros age; split; [lia|].
    intros [a [v H]]; discriminate.
Qed.

Lemma cache_exact_resident cache count address age value :
  cache_prefix cache count -> cache address = Some (age,value) -> age < count.
Proof. intros Hprefix Hlookup; apply Hprefix; eauto. Qed.

Lemma cache_exact_access_other cache accessed address age value :
  address <> accessed -> cache address = Some (age,value) ->
  cache_concrete_access address_eq_dec capacity instruction cache accessed address =
    cache_keep capacity
      (match cache accessed with None => S age
       | Some (access_age,_) => if age <? access_age then S age else age end) value.
Proof.
  intros Hneq Hlookup. unfold cache_concrete_access.
  destruct (address_eq_dec address accessed); [contradiction|]. rewrite Hlookup. destruct (cache accessed) as [[access_age access_value]|]; reflexivity.
Qed.

Lemma cache_exact_access_resident cache accessed address age value :
  cache_concrete_access address_eq_dec capacity instruction cache accessed address = Some (age,value) ->
  (address=accessed /\ age=0 /\ value=instruction accessed /\ 0<capacity) \/
  (exists previous,
    address<>accessed /\ cache address=Some(previous,value) /\
    age=(match cache accessed with None=>S previous
       | Some(access_age,_)=>if previous <? access_age then S previous else previous end) /\
    age<capacity).
Proof.
  unfold cache_concrete_access.
  destruct (address_eq_dec address accessed) as [Heq|Hneq].
  - intros H; apply cache_keep_some in H as [Hage [Hvalue Hcap]]. left; auto.
  - destruct (cache address) as [[previous old_value]|] eqn:Hprevious; [|discriminate].
    destruct (cache accessed) as [[access_age accessed_value]|] eqn:Haccess;
      intros H; apply cache_keep_some in H as [Hage [Hvalue Hcap]];
      subst age value; right; exists previous; repeat split; assumption || reflexivity.
Qed.

Lemma cache_exact_access_hit_unique cache accessed access_age access_value :
  cache_age_unique cache -> cache accessed=Some(access_age,access_value) ->
  cache_age_unique (cache_concrete_access address_eq_dec capacity instruction cache accessed).
Proof.
  intros Hunique Haccess first second age first_value second_value Hfirst Hsecond.
  apply cache_exact_access_resident in Hfirst as [[-> [Hage _]]|[a [Hfirst [Hlookup [Hage Hcap]]]]];
    apply cache_exact_access_resident in Hsecond as [[-> [Hage' _]]|[b [Hsecond [Hlookup' [Hage' Hcap']]]]];
    try reflexivity.
  - rewrite Haccess in Hage'. destruct (b <? access_age) eqn:Hb; [lia|].
    apply Nat.ltb_ge in Hb. assert (E : b=access_age) by lia.
    exfalso; apply Hsecond. apply (Hunique second accessed access_age second_value access_value); [now rewrite <- E|exact Haccess].
  - rewrite Haccess in Hage. destruct (a <? access_age) eqn:Ha; [lia|].
    apply Nat.ltb_ge in Ha. assert (E : a=access_age) by lia.
    exfalso; apply Hfirst. apply (Hunique first accessed access_age first_value access_value); [now rewrite <- E|exact Haccess].
  - rewrite Haccess in Hage,Hage'.
    assert (Ha : a<>access_age).
    { intro E; apply Hfirst; apply (Hunique first accessed access_age first_value access_value); [now rewrite <- E|exact Haccess]. }
    assert (Hb : b<>access_age).
    { intro E; apply Hsecond; apply (Hunique second accessed access_age second_value access_value); [now rewrite <- E|exact Haccess]. }
    destruct (a <? access_age) eqn:Hla; destruct (b <? access_age) eqn:Hlb;
      apply Nat.ltb_lt in Hla || apply Nat.ltb_ge in Hla;
      apply Nat.ltb_lt in Hlb || apply Nat.ltb_ge in Hlb;
      try (exfalso; lia); assert (E : a=b) by lia; apply (Hunique first second a first_value second_value Hlookup); now rewrite E.
Qed.

Lemma cache_exact_access_miss_unique cache accessed :
  cache_age_unique cache -> cache accessed=None ->
  cache_age_unique (cache_concrete_access address_eq_dec capacity instruction cache accessed).
Proof.
  intros Hunique Haccess first second age first_value second_value Hfirst Hsecond.
  apply cache_exact_access_resident in Hfirst as [[-> [Hage _]]|[a [Hfirst [Hlookup [Hage Hcap]]]]];
    apply cache_exact_access_resident in Hsecond as [[-> [Hage' _]]|[b [Hsecond [Hlookup' [Hage' Hcap']]]]];
    try reflexivity.
  - rewrite Haccess in Hage'; lia.
  - rewrite Haccess in Hage; lia.
  - rewrite Haccess in Hage,Hage'. assert (E : a=b) by lia; apply (Hunique first second a first_value second_value Hlookup); now rewrite E.
Qed.

Lemma cache_exact_access_hit_prefix cache count accessed access_age access_value :
  cache_admitted capacity instruction cache -> cache_age_unique cache ->
  cache_prefix cache count -> cache accessed=Some(access_age,access_value) ->
  cache_prefix (cache_concrete_access address_eq_dec capacity instruction cache accessed) count.
Proof.
  intros Hadmitted Hunique Hprefix Haccess age.
  pose proof (cache_exact_resident _ _ _ _ _ Hprefix Haccess) as Haccess_count.
  pose proof (proj1 (Hadmitted _ _ _ Haccess)) as Haccess_cap.
  split.
  - intros Hage. destruct age as [|age].
    + exists accessed,(instruction accessed). unfold cache_concrete_access.
      destruct (address_eq_dec accessed accessed); [apply cache_keep_present; lia|contradiction].
    + destruct (le_lt_dec (S age) access_age) as [Hyoung|Hold].
      * destruct (proj1 (Hprefix age) ltac:(lia)) as [address [value Hlookup]].
        assert (Hneq : address<>accessed) by (intro E; subst address; rewrite Haccess in Hlookup; inversion Hlookup; lia).
        exists address,value. rewrite (cache_exact_access_other _ _ _ _ _ Hneq Hlookup),Haccess.
        assert (Hlt : (age <? access_age)=true) by (apply Nat.ltb_lt; lia).
        rewrite Hlt; apply cache_keep_present; lia.
      * destruct (proj1 (Hprefix (S age)) Hage) as [address [value Hlookup]].
        assert (Hneq : address<>accessed) by (intro E; subst address; rewrite Haccess in Hlookup; inversion Hlookup; lia).
        exists address,value. rewrite (cache_exact_access_other _ _ _ _ _ Hneq Hlookup),Haccess.
        assert (Hlt : (S age <? access_age)=false) by (apply Nat.ltb_ge; lia).
        rewrite Hlt; apply cache_keep_present; exact (proj1 (Hadmitted _ _ _ Hlookup)).
  - intros [address [value Hlookup]].
    apply cache_exact_access_resident in Hlookup as [[_ [Hage _]]|[previous [Hneq [Hprevious [Hage Hcap]]]]]; [lia|].
    pose proof (cache_exact_resident _ _ _ _ _ Hprefix Hprevious) as Hprevious_count.
    rewrite Haccess in Hage. destruct (previous <? access_age) eqn:Hlt;
      [apply Nat.ltb_lt in Hlt|]; lia.
Qed.

Lemma cache_exact_access_miss_prefix cache count accessed :
  cache_admitted capacity instruction cache -> cache_prefix cache count -> cache accessed=None ->
  cache_prefix (cache_concrete_access address_eq_dec capacity instruction cache accessed)
    (Nat.min capacity (S count)).
Proof.
  intros Hadmitted Hprefix Haccess age. split.
  - intros Hage. apply Nat.min_glb_lt_iff in Hage as [Hcap Hcount].
    destruct age as [|age].
    + exists accessed,(instruction accessed). unfold cache_concrete_access.
      destruct (address_eq_dec accessed accessed); [apply cache_keep_present; lia|contradiction].
    + destruct (proj1 (Hprefix age) ltac:(lia)) as [address [value Hlookup]].
      assert (Hneq : address<>accessed) by (intro E; subst address; congruence).
      exists address,value. rewrite (cache_exact_access_other _ _ _ _ _ Hneq Hlookup),Haccess.
      now apply cache_keep_present.
  - intros [address [value Hlookup]].
    apply cache_exact_access_resident in Hlookup as [[_ [Hage [_ Hcap]]]|[previous [Hneq [Hprevious [Hage Hcap]]]]].
    + subst age; apply Nat.min_glb_lt; lia.
    + rewrite Haccess in Hage. pose proof (cache_exact_resident _ _ _ _ _ Hprefix Hprevious).
      apply Nat.min_glb_lt; lia.
Qed.

Theorem cache_exact_access_preserves cache accessed :
  cache_exact_representation cache ->
  cache_exact_representation (cache_concrete_access address_eq_dec capacity instruction cache accessed).
Proof.
  intros [Hadmitted [Hunique [count [Hbound Hprefix]]]].
  split; [now apply cache_concrete_access_admitted|].
  destruct (cache accessed) as [[age value]|] eqn:Haccess.
  - split; [eapply cache_exact_access_hit_unique; eauto|].
    exists count; split; [exact Hbound|]. eapply cache_exact_access_hit_prefix; eauto.
  - split; [eapply cache_exact_access_miss_unique; eauto|].
    exists (Nat.min capacity (S count)); split; [apply Nat.le_min_l|].
    eapply cache_exact_access_miss_prefix; eauto.
Qed.

(* A finite executable representation stores residents in most-recent-first
   order. Ages are positions, so the encoding cannot silently introduce holes
   or two residents with one exact age. Its map interpretation remains the
   existing age_cache used by the ordinary machine. *)
Fixpoint cache_stack_lookup (entries : list (Address * Value)) address : option (nat * Value) :=
  match entries with
  | [] => None
  | (key,value)::rest => if address_eq_dec address key then Some (0,value)
      else match cache_stack_lookup rest address with
        | Some(age,found) => Some(S age,found) | None=>None end end.
Fixpoint cache_keys_nodupb (keys : list Address) :=
  match keys with []=>true | key::rest=>
    negb(existsb(fun other=>if address_eq_dec key other then true else false) rest) &&
    cache_keys_nodupb rest end.
Lemma cache_key_absent keys key :
  existsb(fun other=>if address_eq_dec key other then true else false) keys=false <-> ~In key keys.
Proof.
  induction keys as [|head rest IH]; simpl; [tauto|].
  destruct(address_eq_dec key head) as [E|Hneq].
  - subst head; simpl; intuition discriminate.
  - simpl; rewrite IH; intuition congruence.
Qed.
Lemma cache_keys_nodupb_spec keys : cache_keys_nodupb keys=true <-> NoDup keys.
Proof.
  induction keys as [|key rest IH]; simpl.
  - split; intros; constructor || reflexivity.
  - rewrite andb_true_iff,negb_true_iff,cache_key_absent,IH.
    split; [intros [Habsent Hrest]; constructor; assumption|].
    intros H; inversion H; auto.
Qed.

Definition cache_stack_admittedb (entries : list (Address * Value)) :=
  (length entries <=? capacity) &&
  (cache_keys_nodupb (map fst entries)) &&
  forallb (fun entry => if value_eq_dec (snd entry) (instruction (fst entry)) then true else false) entries.

Lemma cache_stack_admitted_spec entries : cache_stack_admittedb entries=true <->
  length entries<=capacity /\ NoDup(map fst entries) /\
  Forall(fun entry=>snd entry=instruction(fst entry)) entries.
Proof.
  unfold cache_stack_admittedb; rewrite !andb_true_iff,Nat.leb_le.
  rewrite cache_keys_nodupb_spec.
  assert (Hvalues : forallb (fun entry=>if value_eq_dec (snd entry) (instruction(fst entry)) then true else false) entries=true <->
    Forall(fun entry=>snd entry=instruction(fst entry)) entries).
  { rewrite forallb_forall,Forall_forall. split; intros H entry Hin;
      specialize(H entry Hin); destruct(value_eq_dec (snd entry) (instruction(fst entry))); congruence. }
  rewrite Hvalues; tauto.
Qed.

Lemma cache_stack_lookup_nth entries address age value :
  cache_stack_lookup entries address=Some(age,value) -> nth_error entries age=Some(address,value).
Proof.
  revert age value; induction entries as [|[key stored] rest IH]; intros age value; [discriminate|].
  cbn [cache_stack_lookup]. destruct(address_eq_dec address key) as [E|Hneq].
  - intros H; inversion H; subst; reflexivity.
  - destruct(cache_stack_lookup rest address) as [[previous found]|] eqn:Hrest; [|discriminate].
    intros H; inversion H; subst; cbn [nth_error]; apply IH; reflexivity.
Qed.

Lemma cache_stack_nth_lookup entries address age value :
  NoDup(map fst entries) -> nth_error entries age=Some(address,value) ->
  cache_stack_lookup entries address=Some(age,value).
Proof.
  revert age; induction entries as [|[key stored] rest IH]; intros [|age] Hunique Hnth;
    try discriminate.
  - inversion Hnth; subst; cbn [cache_stack_lookup].
    destruct(address_eq_dec address address); [reflexivity|contradiction].
  - inversion Hunique as [|head tail Habsent Hrest]; subst.
    cbn [nth_error] in Hnth. cbn [cache_stack_lookup].
    destruct(address_eq_dec address key) as [E|Hneq].
    + exfalso; apply Habsent. subst address. apply in_map_iff.
      exists(key,value); split; [reflexivity|eapply nth_error_In; exact Hnth].
    + rewrite(IH age Hrest Hnth); reflexivity.
Qed.

Theorem cache_stack_admission_sound entries :
  cache_stack_admittedb entries=true -> cache_exact_representation(cache_stack_lookup entries).
Proof.
  intros Hadmitted. apply cache_stack_admitted_spec in Hadmitted as [Hlength [Hunique Hvalues]].
  split.
  - intros address age value Hlookup. apply cache_stack_lookup_nth in Hlookup.
    split.
    + assert (age<length entries).
      { apply nth_error_Some; rewrite Hlookup; discriminate. } lia.
    + rewrite Forall_forall in Hvalues. exact (Hvalues (address,value) (nth_error_In _ _ Hlookup)).
  - split.
    + intros first second age first_value second_value Hfirst Hsecond.
      apply cache_stack_lookup_nth in Hfirst,Hsecond; congruence.
    + exists(length entries); split; [exact Hlength|]. intros age; split.
      * intros Hage. destruct(nth_error entries age) as [[address value]|] eqn:Hnth.
        -- exists address,value; apply cache_stack_nth_lookup; assumption.
        -- apply nth_error_None in Hnth; lia.
      * intros[address[value Hlookup]]. apply cache_stack_lookup_nth in Hlookup.
        apply nth_error_Some; rewrite Hlookup; discriminate.
Qed.

Theorem cache_stack_empty_admitted : cache_stack_admittedb []=true.
Proof. reflexivity. Qed.

Theorem cache_stack_bucket_interpretation entries address :
  cache_stack_lookup entries address =
  cache_bucket_lookup address_eq_dec (map (fun entry=>[entry]) entries) address.
Proof.
  induction entries as [|[key value] rest IH]; [reflexivity|].
  cbn [map cache_stack_lookup cache_bucket_lookup cache_line_lookup].
  destruct(address_eq_dec address key); [reflexivity|]. now rewrite IH.
Qed.

(* Any finite list of different resident addresses is bounded. Together with
   prefix ownership this rules out maps with unbounded resident populations. *)
Definition cache_resident_age (cache : @age_cache Address Value) address :=
  match cache address with Some(age,_)=>age | None=>0 end.
Lemma cache_resident_age_injective cache first second :
  cache_age_unique cache -> cache_hit cache first=true -> cache_hit cache second=true ->
  cache_resident_age cache first=cache_resident_age cache second -> first=second.
Proof.
  intros Hunique. unfold cache_hit,cache_resident_age.
  destruct(cache first) as [[fa fv]|] eqn:Hfirst; [|discriminate].
  destruct(cache second) as [[sa sv]|] eqn:Hsecond; [|discriminate].
  intros _ _ E; subst sa; eapply Hunique; eauto.
Qed.

Theorem cache_exact_resident_bound cache addresses :
  cache_exact_representation cache -> NoDup addresses ->
  Forall(fun address=>cache_hit cache address=true) addresses -> length addresses<=capacity.
Proof.
  intros [Hadmitted [Hunique [count [Hcount Hprefix]]]] Hnodup Hhit.
  assert (Hnodupages : NoDup(map(cache_resident_age cache) addresses)).
  { induction Hnodup as [|address rest Habsent Hrest IH]; [constructor|].
    inversion Hhit as [|head tail Hhead Htail]; subst. constructor.
    - intros Hin. apply in_map_iff in Hin as [other [E Hin]].
      apply Habsent. assert (other=address).
      { eapply cache_resident_age_injective; eauto.
        rewrite Forall_forall in Htail; apply Htail; exact Hin. }
      now rewrite <- H.
    - apply IH; exact Htail. }
  assert (Hinside : incl (map(cache_resident_age cache) addresses) (seq 0 capacity)).
  { intros age Hin. apply in_map_iff in Hin as [address [<- Hin]].
    rewrite Forall_forall in Hhit. specialize(Hhit address Hin).
    unfold cache_hit in Hhit. destruct(cache address) as [[actual value]|] eqn:Hlookup; [|discriminate].
    unfold cache_resident_age; rewrite Hlookup. apply in_seq.
    pose proof(proj1(Hadmitted _ _ _ Hlookup)); lia. }
  pose proof(NoDup_incl_length Hnodupages Hinside) as Hbound.
  rewrite length_map,length_seq in Hbound; exact Hbound.
Qed.

Theorem cache_exact_has_younger cache address age value younger :
  cache_exact_representation cache -> cache address=Some(age,value) -> younger<age ->
  exists other item, cache other=Some(younger,item).
Proof.
  intros [_ [_ [count [_ Hprefix]]]] Hlookup Hyounger.
  apply Hprefix. pose proof(cache_exact_resident _ _ _ _ _ Hprefix Hlookup); lia.
Qed.

End ExactCache.

Print Assumptions cache_exact_access_preserves.

Print Assumptions cache_stack_admission_sound.
Print Assumptions cache_exact_resident_bound.
