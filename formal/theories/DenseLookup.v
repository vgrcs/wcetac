(* SPDX-License-Identifier: BSD-3-Clause
   Bounded integer-key tables. The list lookup is a specification only.
   Fold right preserves first-match semantics, including duplicate keys. *)
From Stdlib Require Import List Bool ZArith Lia PArray.
From WcetProof Require Import CountArray.
Import ListNotations.
Open Scope Z_scope.
Definition dense_key n k := (0 <=? k) && (k <? Z.of_nat n).
Definition dense_get {A} (default : A) (a : PArray.array@{count_array_universe} A) k :=
 if dense_key (count_array_length a) k then count_array_get a (Z.to_nat k) else default.
Fixpoint dense_spec {A B} (merge : A -> B -> B) (default : B) (xs : list (Z*A)) k :=
 match xs with [] => default | (p,v)::rest =>
 if k =? p then merge v (dense_spec merge default rest k) else dense_spec merge default rest k end.
Fixpoint dense_fill {A B} (merge : A -> B -> B) (xs : list (Z*A))
 (a : PArray.array@{count_array_universe} B) :=
 match xs with [] => Some a | (p,v)::rest =>
 if dense_key (count_array_length a) p then
 match dense_fill merge rest a with
 | Some b => Some (count_array_set b (Z.to_nat p) (merge v (count_array_get b (Z.to_nat p))))
 | None => None end else None end.
Definition dense_build {A B} (n : nat) (merge : A -> B -> B) (default : B) xs :=
 match count_array_of_list default (repeat default n) with
 | Some a => dense_fill merge xs a | None => None end.
Lemma dense_key_bounds n k : dense_key n k=true <-> 0<=k /\ (Z.to_nat k<n)%nat.
Proof.
 unfold dense_key; rewrite andb_true_iff,Z.leb_le,Z.ltb_lt.
 split; intros [Hlo Hhi]; split; auto; lia.
Qed.
Lemma dense_fill_length A B (merge : A -> B -> B) xs a b :
 dense_fill merge xs a=Some b -> count_array_length b=count_array_length a.
Proof.
 revert b; induction xs as [|[p v] rest IH]; cbn [dense_fill]; intros b.
 - intro H; now inversion H.
 - destruct (dense_key (count_array_length a) p); [|discriminate].
   destruct (dense_fill merge rest a) as [c|] eqn:E; [|discriminate].
   intro H; inversion H; subst b; rewrite count_array_set_length; auto.
Qed.
Lemma dense_fill_spec A B (merge : A -> B -> B) default xs a b :
 (forall k, dense_get default a k=default) ->
 dense_fill merge xs a=Some b ->
 forall k, dense_get default b k=dense_spec merge default xs k.
Proof.
 intros Hempty; revert b; induction xs as [|[p v] rest IH]; intros b Hbuild k; cbn [dense_fill] in Hbuild.
 - inversion Hbuild; subst; apply Hempty.
 - destruct (dense_key (count_array_length a) p) eqn:Hp; [|discriminate].
   destruct (dense_fill merge rest a) as [c|] eqn:E; [|discriminate].
   inversion Hbuild; subst b.
   pose proof (dense_fill_length _ _ _ _ _ _ E) as Hlen.
   specialize (IH c eq_refl).
   cbn [dense_spec]; unfold dense_get at 1; rewrite count_array_set_length.
   destruct (Z.eqb k p) eqn:Hkp.
   + apply Z.eqb_eq in Hkp; subst k. rewrite Hlen,Hp.
     rewrite count_array_get_set_same by (apply dense_key_bounds in Hp; lia).
     rewrite <- IH. unfold dense_get; now rewrite Hlen,Hp.
   + destruct (dense_key (count_array_length c) k) eqn:Hk.
     * rewrite count_array_get_set_other.
       -- rewrite <- IH; unfold dense_get; now rewrite Hk.
       -- apply dense_key_bounds in Hp; lia.
       -- apply dense_key_bounds in Hk; lia.
       -- apply dense_key_bounds in Hp,Hk; apply Z.eqb_neq in Hkp; lia.
     * rewrite <- IH; unfold dense_get; now rewrite Hk.
Qed.
Theorem dense_build_spec A B n (merge : A -> B -> B) default xs a :
 dense_build n merge default xs=Some a ->
 forall k, dense_get default a k=dense_spec merge default xs k.
Proof.
 unfold dense_build. destruct (count_array_of_list default (repeat default n)) as [b|] eqn:E;
 [|discriminate]. apply dense_fill_spec.
 intro k; unfold dense_get. destruct (dense_key (count_array_length b) k) eqn:Hk; [|reflexivity].
 rewrite (count_array_of_list_get _ _ _ _ E).
 - apply nth_repeat.
 - rewrite <- (count_array_of_list_length _ _ _ _ E); now apply dense_key_bounds in Hk as [_ Hk].
Qed.
Theorem dense_build_length A B n (merge : A -> B -> B) default xs a :
 dense_build n merge default xs=Some a -> count_array_length a=n.
Proof.
 unfold dense_build; destruct (count_array_of_list default (repeat default n)) as [b|] eqn:E;
 [|discriminate]. intro H; rewrite (dense_fill_length _ _ _ _ _ _ H).
 rewrite (count_array_of_list_length _ _ _ _ E), repeat_length; reflexivity.
Qed.
