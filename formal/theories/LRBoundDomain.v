(* SPDX-License-Identifier: BSD-3-Clause
   See formal/LICENSE for the project license.

   A semantic completion of rational upper bounds.  An element is a rational
   lower set; order is inclusion and equality below is extensional equivalence.
   Arbitrary unions and intersections are closed, so this is a complete
   preorder (a complete lattice after quotienting by that equivalence).
   No completeness of Q or of finite certificates is asserted.

   This completion is a choice of semantic domain, preserving the existing
   meaning of a finite rational bound.  It changes no hardware/service model.
   The bound representation takes an already supplied rational upper bound.
   Calculating that number from an LR request context is a separate operation.
   A second, explicitly named context representation factors through that
   calculation. The adjunction proves best abstraction of the supplied bounds;
   the independent LR service theorem relates calculated bounds to completion. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRRepresentation LRArithmetic.
Import ListNotations.
Local Open Scope Q_scope.

Record lr_lower_set := {
  lr_lower_member : Q -> Prop;
  lr_lower_closed : forall x y,
    x <= y -> lr_lower_member y -> lr_lower_member x
}.

Definition lr_lower_le (a b : lr_lower_set) : Prop :=
  forall q, lr_lower_member a q -> lr_lower_member b q.
Definition lr_lower_equiv (a b : lr_lower_set) : Prop :=
  forall q, lr_lower_member a q <-> lr_lower_member b q.

Lemma lr_lower_le_refl a : lr_lower_le a a.
Proof. intros q H. exact H. Qed.
Lemma lr_lower_le_trans a b c :
  lr_lower_le a b -> lr_lower_le b c -> lr_lower_le a c.
Proof. intros Hab Hbc q Hq. apply Hbc, Hab, Hq. Qed.
Lemma lr_lower_equiv_orders a b :
  lr_lower_equiv a b <-> lr_lower_le a b /\ lr_lower_le b a.
Proof. unfold lr_lower_equiv, lr_lower_le. firstorder. Qed.
Lemma lr_lower_equiv_refl a : lr_lower_equiv a a.
Proof. intros q. reflexivity. Qed.
Lemma lr_lower_equiv_trans a b c :
  lr_lower_equiv a b -> lr_lower_equiv b c -> lr_lower_equiv a c.
Proof. unfold lr_lower_equiv. firstorder. Qed.

Definition lr_lower_join (S : lr_lower_set -> Prop) : lr_lower_set.
Proof.
  refine {| lr_lower_member := fun q => exists a, S a /\ lr_lower_member a q |}.
  intros x y Hxy [a [Ha Hy]]. exists a. split; [exact Ha|].
  eapply lr_lower_closed; eauto.
Defined.
Definition lr_lower_meet (S : lr_lower_set -> Prop) : lr_lower_set.
Proof.
  refine {| lr_lower_member := fun q => forall a, S a -> lr_lower_member a q |}.
  intros x y Hxy Hy a Ha. eapply lr_lower_closed; [exact Hxy|].
  apply Hy, Ha.
Defined.
Definition lr_lower_bottom : lr_lower_set.
Proof. refine {| lr_lower_member := fun _ => False |}. tauto. Defined.
Definition lr_lower_top : lr_lower_set.
Proof. refine {| lr_lower_member := fun _ => True |}. tauto. Defined.

Theorem lr_lower_join_upper S a : S a -> lr_lower_le a (lr_lower_join S).
Proof. intros Ha q Hq. exists a. auto. Qed.
Theorem lr_lower_join_least S a :
  (forall b, S b -> lr_lower_le b a) -> lr_lower_le (lr_lower_join S) a.
Proof. intros H q [b [Hb Hq]]. apply (H b Hb), Hq. Qed.
Theorem lr_lower_meet_lower S a : S a -> lr_lower_le (lr_lower_meet S) a.
Proof. intros Ha q Hq. apply Hq, Ha. Qed.
Theorem lr_lower_meet_greatest S a :
  (forall b, S b -> lr_lower_le a b) -> lr_lower_le a (lr_lower_meet S).
Proof. intros H q Hq b Hb. apply (H b Hb), Hq. Qed.
Theorem lr_lower_bottom_le a : lr_lower_le lr_lower_bottom a.
Proof. intros q H. contradiction. Qed.
Theorem lr_lower_le_top a : lr_lower_le a lr_lower_top.
Proof. intros q H. exact I. Qed.

Definition lr_principal (bound : Q) : lr_lower_set.
Proof.
  refine {| lr_lower_member := fun q => q <= bound |}.
  intros x y Hxy Hy. eapply Qle_trans; eauto.
Defined.

Theorem lr_principal_order a b :
  lr_lower_le (lr_principal a) (lr_principal b) <-> a <= b.
Proof.
  split.
  - intros H. apply H. apply Qle_refl.
  - intros H q Hq. change (q <= b). change (q <= a) in Hq.
    eapply Qle_trans; eauto.
Qed.
Theorem lr_principal_equiv a b :
  lr_lower_equiv (lr_principal a) (lr_principal b) <-> a == b.
Proof.
  rewrite lr_lower_equiv_orders, !lr_principal_order.
  split; [intros [H1 H2]; apply Qle_antisym; assumption|].
  intros H. split; rewrite H; apply Qle_refl.
Qed.
Theorem lr_lower_member_respects_Qeq a x y :
  x == y -> (lr_lower_member a x <-> lr_lower_member a y).
Proof.
  intros H. split; intros Hm.
  - eapply lr_lower_closed; [|exact Hm]. rewrite H. apply Qle_refl.
  - eapply lr_lower_closed; [|exact Hm]. rewrite H. apply Qle_refl.
Qed.

Definition lr_lower_binary (a b : lr_lower_set) : lr_lower_set.
Proof.
  refine {| lr_lower_member := fun q => lr_lower_member a q \/ lr_lower_member b q |}.
  intros x y Hxy [Ha|Hb]; [left|right]; eapply lr_lower_closed; eauto.
Defined.

Theorem lr_principal_binary_max a b :
  lr_lower_equiv (lr_lower_binary (lr_principal a) (lr_principal b))
                 (lr_principal (Qmax a b)).
Proof.
  intros q. change ((q <= a \/ q <= b) <-> q <= Qmax a b).
  split.
  - intros [H|H]; eapply Qle_trans; [exact H|apply Q.le_max_l|exact H|apply Q.le_max_r].
  - intros H. destruct (Qlt_le_dec a b).
    + right. rewrite Q.max_r in H by lra. exact H.
    + left. rewrite Q.max_l in H by lra. exact H.
Qed.

(* The representation function consumes a supplied bound, not its service
   derivation, instruction identity or request history. This adjunction alone
   makes no assertion that the supplied number bounds a concrete execution. *)
Definition lr_bound_beta (bound : Q) : lr_lower_set := lr_principal bound.
Definition lr_bound_alpha (X : Q -> Prop) : lr_lower_set :=
  abstraction lr_lower_join lr_bound_beta X.
Definition lr_bound_gamma (a : lr_lower_set) (bound : Q) : Prop :=
  concretization lr_lower_le lr_bound_beta a bound.

Theorem lr_bound_adjunction X a :
  lr_lower_le (lr_bound_alpha X) a <->
  (forall bound, X bound -> lr_bound_gamma a bound).
Proof.
  apply (representation_adjunction lr_lower_le lr_lower_le_trans
           lr_lower_join lr_lower_join_upper lr_lower_join_least lr_bound_beta).
Qed.
Theorem lr_bound_alpha_sound X :
  forall bound, X bound -> lr_bound_gamma (lr_bound_alpha X) bound.
Proof. apply lr_bound_adjunction, lr_lower_le_refl. Qed.
Theorem lr_bound_alpha_best X a :
  (forall bound, X bound -> lr_bound_gamma a bound) -> lr_lower_le (lr_bound_alpha X) a.
Proof. apply lr_bound_adjunction. Qed.
Theorem lr_bound_gamma_member a bound :
  lr_bound_gamma a bound <-> lr_lower_member a bound.
Proof.
  split.
  - intros H. apply H. apply Qle_refl.
  - intros H q Hq. eapply lr_lower_closed; [exact Hq|exact H].
Qed.
Theorem lr_bound_gamma_principal upper bound :
  lr_bound_gamma (lr_principal upper) bound <-> bound <= upper.
Proof. apply lr_principal_order. Qed.
Theorem lr_bound_alpha_principal X upper :
  lr_lower_le (lr_bound_alpha X) (lr_principal upper) <->
  (forall bound, X bound -> bound <= upper).
Proof. rewrite lr_bound_adjunction. setoid_rewrite lr_bound_gamma_principal. reflexivity. Qed.
Theorem lr_bound_alpha_member X q :
  lr_lower_member (lr_bound_alpha X) q <-> exists bound, X bound /\ q <= bound.
Proof.
  split.
  - intros [a [[bound [Hb ->]] Hq]]. exists bound. auto.
  - intros [bound [Hb Hq]]. exists (lr_bound_beta bound). split; [exists bound|]; auto.
Qed.
Theorem lr_bound_alpha_monotone X Y :
  (forall bound, X bound -> Y bound) -> lr_lower_le (lr_bound_alpha X) (lr_bound_alpha Y).
Proof.
  intros H q Hq. apply lr_bound_alpha_member in Hq. apply lr_bound_alpha_member.
  destruct Hq as [bound [Hb Hq]]. exists bound. auto.
Qed.
Theorem lr_bound_beta_order a b :
  lr_lower_le (lr_bound_beta a) (lr_bound_beta b) <-> a <= b.
Proof. apply lr_principal_order. Qed.
Theorem lr_bound_beta_equiv a b :
  lr_lower_equiv (lr_bound_beta a) (lr_bound_beta b) <-> a == b.
Proof. apply lr_principal_equiv. Qed.
Theorem lr_bound_alpha_singleton bound :
  lr_lower_equiv (lr_bound_alpha (fun q => q == bound)) (lr_bound_beta bound).
Proof.
  intros q. rewrite lr_bound_alpha_member. change ((exists b, b == bound /\ q <= b) <-> q <= bound).
  split.
  - intros [b [Hb Hq]]. now rewrite <- Hb.
  - intros Hq. exists bound. split; [reflexivity|exact Hq].
Qed.
Theorem lr_bound_alpha_singleton_exact bound :
  lr_lower_equiv (lr_bound_alpha (fun q => q = bound)) (lr_bound_beta bound).
Proof.
  intros q. rewrite lr_bound_alpha_member. change ((exists b, b = bound /\ q <= b) <-> q <= bound).
  split; [intros [b [-> Hq]]; exact Hq|intros Hq; exists bound; auto].
Qed.

(* The context calculation is separate from representation of its result. *)
Record lr_bound_context := {
  lr_bound_theta : Q;
  lr_bound_rate : Q;
  lr_bound_arrival : Q;
  lr_bound_previous : Q;
  lr_bound_size : Q
}.
(* Admission is separate: the representation/adjunction is total mathematics,
   while service soundness uses valid parameters and its service premises. *)
Definition lr_bound_context_valid (c : lr_bound_context) : Prop :=
  0 <= lr_bound_theta c /\ 0 < lr_bound_rate c /\ 0 <= lr_bound_size c.
Definition lr_context_finish (c : lr_bound_context) : Q :=
  lr_finish (lr_bound_theta c) (lr_bound_rate c) (lr_bound_arrival c)
            (lr_bound_previous c) (lr_bound_size c).
Definition lr_context_beta (c : lr_bound_context) : lr_lower_set :=
  lr_bound_beta (lr_context_finish c).
Definition lr_context_alpha (X : lr_bound_context -> Prop) : lr_lower_set :=
  abstraction lr_lower_join lr_context_beta X.
Definition lr_context_gamma (a : lr_lower_set) (c : lr_bound_context) : Prop :=
  concretization lr_lower_le lr_context_beta a c.

Theorem lr_context_adjunction X a :
  lr_lower_le (lr_context_alpha X) a <->
  (forall c, X c -> lr_context_gamma a c).
Proof.
  apply (representation_adjunction lr_lower_le lr_lower_le_trans
           lr_lower_join lr_lower_join_upper lr_lower_join_least lr_context_beta).
Qed.
Theorem lr_context_alpha_sound X :
  forall c, X c -> lr_context_gamma (lr_context_alpha X) c.
Proof. apply lr_context_adjunction, lr_lower_le_refl. Qed.
Theorem lr_context_alpha_best X a :
  (forall c, X c -> lr_context_gamma a c) -> lr_lower_le (lr_context_alpha X) a.
Proof. apply lr_context_adjunction. Qed.
Theorem lr_context_gamma_member a c :
  lr_context_gamma a c <-> lr_lower_member a (lr_context_finish c).
Proof.
  split.
  - intros H. apply H. apply Qle_refl.
  - intros H q Hq. eapply lr_lower_closed; [exact Hq|exact H].
Qed.
Theorem lr_context_gamma_principal b c :
  lr_context_gamma (lr_principal b) c <-> lr_context_finish c <= b.
Proof. apply lr_principal_order. Qed.
Theorem lr_context_alpha_principal X b :
  lr_lower_le (lr_context_alpha X) (lr_principal b) <->
  (forall c, X c -> lr_context_finish c <= b).
Proof. rewrite lr_context_adjunction. setoid_rewrite lr_context_gamma_principal. reflexivity. Qed.
Theorem lr_context_alpha_member X q :
  lr_lower_member (lr_context_alpha X) q <->
  exists c, X c /\ q <= lr_context_finish c.
Proof.
  split.
  - intros [a [[c [Hc ->]] Hq]]. exists c. auto.
  - intros [c [Hc Hq]]. exists (lr_context_beta c). split; [exists c|]; auto.
Qed.
Theorem lr_context_alpha_monotone X Y :
  (forall c, X c -> Y c) -> lr_lower_le (lr_context_alpha X) (lr_context_alpha Y).
Proof.
  intros H q Hq. apply lr_context_alpha_member in Hq. apply lr_context_alpha_member.
  destruct Hq as [c [Hc Hq]]. exists c. auto.
Qed.

(* The ordinary predicate image uses equality of rational encodings. The
   lower-set abstraction already respects rational value equality, so the
   resulting abstraction is unaffected by alternative encodings. *)
Definition lr_context_finish_image (X : lr_bound_context -> Prop) (bound : Q) : Prop :=
  exists c, X c /\ bound = lr_context_finish c.

Theorem lr_context_beta_factor c :
  lr_context_beta c = lr_bound_beta (lr_context_finish c).
Proof. reflexivity. Qed.
Theorem lr_context_gamma_factor a c :
  lr_context_gamma a c <-> lr_bound_gamma a (lr_context_finish c).
Proof. reflexivity. Qed.
Theorem lr_context_alpha_factor X :
  lr_lower_equiv (lr_context_alpha X) (lr_bound_alpha (lr_context_finish_image X)).
Proof.
  intros q. rewrite lr_context_alpha_member, lr_bound_alpha_member.
  split.
  - intros [c [Hc Hq]]. exists (lr_context_finish c). split; [exists c; auto|exact Hq].
  - intros [bound [[c [Hc ->]] Hq]]. exists c. auto.
Qed.
Theorem lr_context_alpha_singleton c :
  lr_lower_equiv (lr_context_alpha (fun other => other = c)) (lr_context_beta c).
Proof.
  intros q. rewrite lr_context_alpha_member.
  change ((exists other, other = c /\ q <= lr_context_finish other) <-> q <= lr_context_finish c).
  split; [intros [other [-> Hq]]; exact Hq|intros Hq; exists c; auto].
Qed.

(* Finite certificate embedding: the empty family has no rational maximum.
   None denotes bottom; a nonempty family is represented exactly by Some max. *)
Fixpoint lr_finite_max (bounds : list Q) : option Q :=
  match bounds with
  | [] => None
  | b :: bs => match lr_finite_max bs with
               | None => Some b | Some tail => Some (Qmax b tail) end
  end.
Definition lr_optional_principal (b : option Q) : lr_lower_set :=
  match b with None => lr_lower_bottom | Some q => lr_principal q end.
Definition lr_finite_principal_join (bounds : list Q) : lr_lower_set :=
  lr_lower_join (fun a => exists b, In b bounds /\ a = lr_principal b).

Theorem lr_finite_principal_member bounds q :
  lr_lower_member (lr_finite_principal_join bounds) q <->
  exists b, In b bounds /\ q <= b.
Proof.
  split.
  - intros [a [[b [Hb ->]] Hq]]. exists b. auto.
  - intros [b [Hb Hq]]. exists (lr_principal b). split; [exists b|]; auto.
Qed.
Lemma lr_finite_max_none bounds : lr_finite_max bounds = None <-> bounds = [].
Proof.
  destruct bounds as [|b bs]; simpl; [tauto|].
  destruct (lr_finite_max bs); split; intros H; discriminate.
Qed.
Theorem lr_finite_principal_max bounds :
  lr_lower_equiv (lr_finite_principal_join bounds)
                 (lr_optional_principal (lr_finite_max bounds)).
Proof.
  induction bounds as [|b bs IH].
  - intros q. rewrite lr_finite_principal_member. simpl. firstorder.
  - intros q. rewrite lr_finite_principal_member. simpl.
    specialize (IH q). rewrite lr_finite_principal_member in IH.
    destruct (lr_finite_max bs) as [tail|] eqn:Htail.
    + change ((exists b0, (b = b0 \/ In b0 bs) /\ q <= b0) <-> q <= Qmax b tail).
      rewrite <- (lr_principal_binary_max b tail q).
      change ((exists b0, (b = b0 \/ In b0 bs) /\ q <= b0) <-> (q <= b \/ q <= tail)).
      change ((exists b0, In b0 bs /\ q <= b0) <-> q <= tail) in IH.
      firstorder subst; auto.
    + apply lr_finite_max_none in Htail. subst bs. simpl.
      change ((exists b0, (b = b0 \/ False) /\ q <= b0) <-> q <= b).
      firstorder subst; auto.
Qed.

Theorem lr_bound_finite_alpha bounds :
  lr_lower_equiv (lr_bound_alpha (fun bound => In bound bounds))
    (lr_optional_principal (lr_finite_max bounds)).
Proof. apply lr_finite_principal_max. Qed.

Theorem lr_bound_empty_alpha :
  lr_lower_equiv (lr_bound_alpha (fun _ => False)) lr_lower_bottom.
Proof. intros q. rewrite lr_bound_alpha_member. simpl. firstorder. Qed.

Theorem lr_context_finite_alpha contexts :
  lr_lower_equiv (lr_context_alpha (fun c => In c contexts))
    (lr_optional_principal (lr_finite_max (map lr_context_finish contexts))).
Proof.
  eapply lr_lower_equiv_trans; [|apply lr_finite_principal_max].
  intros q. rewrite lr_context_alpha_member, lr_finite_principal_member.
  split.
  - intros [c [Hc Hq]]. exists (lr_context_finish c). split; [apply in_map|]; assumption.
  - intros [b [Hb Hq]]. apply in_map_iff in Hb. destruct Hb as [c [<- Hc]].
    exists c. auto.
Qed.

(* The completion also contains genuinely nonprincipal sets.  These semantic
   elements are not claimed to have finite rational certificate encodings. *)
Definition lr_strict_lower (bound : Q) : lr_lower_set.
Proof.
  refine {| lr_lower_member := fun q => q < bound |}.
  intros x y Hxy Hy. lra.
Defined.
Theorem lr_strict_lower_union bound :
  lr_lower_equiv
    (lr_lower_join (fun a => exists b, b < bound /\ a = lr_principal b))
    (lr_strict_lower bound).
Proof.
  intros q. split.
  - intros [a [[b [Hb ->]] Hq]]. change (q < bound).
    change (q <= b) in Hq. lra.
  - intros Hq. exists (lr_principal q). split.
    + exists q. split; [exact Hq|reflexivity].
    + apply Qle_refl.
Qed.
Theorem lr_strict_lower_not_principal bound :
  forall b, ~ lr_lower_equiv (lr_strict_lower bound) (lr_principal b).
Proof.
  intros b H. pose proof (proj2 (H b) (Qle_refl b)) as Hb.
  change (b < bound) in Hb.
  assert (Hmid : lr_lower_member (lr_strict_lower bound) ((b + bound) / 2))
    by (change ((b + bound) * (1#2) < bound); lra).
  apply (proj1 (H _)) in Hmid. change ((b + bound) * (1#2) <= b) in Hmid. lra.
Qed.
Theorem lr_all_principals_top :
  lr_lower_equiv (lr_lower_join (fun a => exists b, a = lr_principal b)) lr_lower_top.
Proof.
  intros q. split; [intros _; exact I|]. intros _.
  exists (lr_principal q). split; [exists q; reflexivity|apply Qle_refl].
Qed.
