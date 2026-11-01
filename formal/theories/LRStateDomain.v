(* SPDX-License-Identifier: BSD-3-Clause
   Semantic domain for a local clock and an LR completion envelope.

   Lower sets of pairs retain collecting alternatives and correlations.  They
   form a complete preorder, or a complete lattice modulo extensional equality.
   Finite lists of principal pairs are representations, not complete lattices.
   This is an explicit semantic completion; no such completion is attributed
   to the printed paper.  Actual service is connected in LRAbstraction.v. *)
From Stdlib Require Import QArith Qminmax List Lqa.
From WcetProof Require Import LRRepresentation LRArithmetic.
Import ListNotations.
Local Open Scope Q_scope.

Definition lr_pair := (Q * Q)%type.
Definition lr_pair_le (p q : lr_pair) := fst p <= fst q /\ snd p <= snd q.

Lemma lr_pair_le_refl p : lr_pair_le p p.
Proof. split; apply Qle_refl. Qed.
Lemma lr_pair_le_trans p q r :
  lr_pair_le p q -> lr_pair_le q r -> lr_pair_le p r.
Proof. unfold lr_pair_le. intros [H1 H2] [H3 H4]. split; eapply Qle_trans; eauto. Qed.

Record lr_pair_domain := {
  lr_pair_member : lr_pair -> Prop;
  lr_pair_closed : forall p q, lr_pair_le p q ->
    lr_pair_member q -> lr_pair_member p
}.
Definition lr_pair_included (a b : lr_pair_domain) :=
  forall p, lr_pair_member a p -> lr_pair_member b p.
Definition lr_pair_equiv (a b : lr_pair_domain) :=
  forall p, lr_pair_member a p <-> lr_pair_member b p.
Lemma lr_pair_included_refl a : lr_pair_included a a.
Proof. intros p H. exact H. Qed.
Lemma lr_pair_included_trans a b c :
  lr_pair_included a b -> lr_pair_included b c -> lr_pair_included a c.
Proof. intros H1 H2 p H. apply H2, H1, H. Qed.

Definition lr_pair_join (S : lr_pair_domain -> Prop) : lr_pair_domain.
Proof.
  refine {| lr_pair_member := fun p => exists a, S a /\ lr_pair_member a p |}.
  intros p q Hpq [a [Ha Hq]]. exists a. split; [exact Ha|].
  eapply lr_pair_closed; eauto.
Defined.
Definition lr_pair_meet (S : lr_pair_domain -> Prop) : lr_pair_domain.
Proof.
  refine {| lr_pair_member := fun p => forall a, S a -> lr_pair_member a p |}.
  intros p q Hpq Hq a Ha. eapply lr_pair_closed; [exact Hpq|apply Hq, Ha].
Defined.
Definition lr_pair_bottom : lr_pair_domain.
Proof. refine {| lr_pair_member := fun _ => False |}. tauto. Defined.
Definition lr_pair_top : lr_pair_domain.
Proof. refine {| lr_pair_member := fun _ => True |}. tauto. Defined.
Theorem lr_pair_join_upper S a : S a -> lr_pair_included a (lr_pair_join S).
Proof. intros Ha p Hp. exists a. auto. Qed.
Theorem lr_pair_join_least S a :
  (forall b, S b -> lr_pair_included b a) -> lr_pair_included (lr_pair_join S) a.
Proof. intros H p [b [Hb Hp]]. apply (H b Hb), Hp. Qed.
Theorem lr_pair_meet_lower S a : S a -> lr_pair_included (lr_pair_meet S) a.
Proof. intros Ha p Hp. apply Hp, Ha. Qed.
Theorem lr_pair_meet_greatest S a :
  (forall b, S b -> lr_pair_included a b) -> lr_pair_included a (lr_pair_meet S).
Proof. intros H p Hp b Hb. apply (H b Hb), Hp. Qed.
Theorem lr_pair_bottom_le a : lr_pair_included lr_pair_bottom a.
Proof. intros p H. contradiction. Qed.
Theorem lr_pair_le_top a : lr_pair_included a lr_pair_top.
Proof. intros p H. exact I. Qed.

Definition lr_pair_principal (q : lr_pair) : lr_pair_domain.
Proof.
  refine {| lr_pair_member := fun p => lr_pair_le p q |}.
  intros p r Hpr Hr. eapply lr_pair_le_trans; eauto.
Defined.
Theorem lr_pair_principal_order p q :
  lr_pair_included (lr_pair_principal p) (lr_pair_principal q) <-> lr_pair_le p q.
Proof.
  split.
  - intros H. apply H, lr_pair_le_refl.
  - intros H r Hr. change (lr_pair_le r q).
    eapply lr_pair_le_trans; [exact Hr|exact H].
Qed.

Definition lr_pair_alpha (X : lr_pair -> Prop) : lr_pair_domain :=
  abstraction lr_pair_join lr_pair_principal X.
Definition lr_pair_gamma (a : lr_pair_domain) (p : lr_pair) :=
  concretization lr_pair_included lr_pair_principal a p.
Theorem lr_pair_adjunction X a :
  lr_pair_included (lr_pair_alpha X) a <->
  (forall p, X p -> lr_pair_gamma a p).
Proof.
  apply (representation_adjunction lr_pair_included lr_pair_included_trans
    lr_pair_join lr_pair_join_upper lr_pair_join_least lr_pair_principal).
Qed.
Theorem lr_pair_gamma_member a p : lr_pair_gamma a p <-> lr_pair_member a p.
Proof.
  split.
  - intros H. apply H, lr_pair_le_refl.
  - intros H q Hq. eapply lr_pair_closed; [exact Hq|exact H].
Qed.
Theorem lr_pair_alpha_member X p :
  lr_pair_member (lr_pair_alpha X) p <-> exists q, X q /\ lr_pair_le p q.
Proof.
  split.
  - intros [a [[q [Hq ->]] Hp]]. exists q. auto.
  - intros [q [Hq Hp]]. exists (lr_pair_principal q). split; [exists q|]; auto.
Qed.
Theorem lr_pair_alpha_sound X p : X p -> lr_pair_gamma (lr_pair_alpha X) p.
Proof. apply (proj1 (lr_pair_adjunction X _) (lr_pair_included_refl _)). Qed.
Theorem lr_pair_alpha_best X a :
  (forall p, X p -> lr_pair_gamma a p) -> lr_pair_included (lr_pair_alpha X) a.
Proof. apply lr_pair_adjunction. Qed.

(* The lower closure of an image is calculated using the declared join. *)
Definition lr_pair_lift (f : lr_pair -> lr_pair) (a : lr_pair_domain) :=
  lr_pair_alpha (fun q => exists p, lr_pair_member a p /\ q = f p).
Theorem lr_pair_lift_member f a q :
  lr_pair_member (lr_pair_lift f a) q <->
  exists p, lr_pair_member a p /\ lr_pair_le q (f p).
Proof.
  unfold lr_pair_lift. rewrite lr_pair_alpha_member.
  split.
  - intros [r [[p [Hp ->]] Hq]]. exists p. auto.
  - intros [p [Hp Hq]]. exists (f p). split; [exists p|]; auto.
Qed.
Theorem lr_pair_lift_monotone f a b :
  lr_pair_included a b -> lr_pair_included (lr_pair_lift f a) (lr_pair_lift f b).
Proof.
  intros H q Hq. apply lr_pair_lift_member in Hq. apply lr_pair_lift_member.
  destruct Hq as [p [Hp Hq]]. exists p. split; [apply H|]; assumption.
Qed.
Theorem lr_pair_lift_principal f p :
  (forall x y, lr_pair_le x y -> lr_pair_le (f x) (f y)) ->
  lr_pair_equiv (lr_pair_lift f (lr_pair_principal p)) (lr_pair_principal (f p)).
Proof.
  intros Hmono q. rewrite lr_pair_lift_member. split.
  - intros [r [Hr Hq]]. eapply lr_pair_le_trans; [exact Hq|apply Hmono, Hr].
  - intros Hq. exists p. split; [apply lr_pair_le_refl|exact Hq].
Qed.
Theorem lr_pair_lift_join f S :
  lr_pair_equiv (lr_pair_lift f (lr_pair_join S))
    (lr_pair_join (fun b => exists a, S a /\ b = lr_pair_lift f a)).
Proof.
  intros q. rewrite lr_pair_lift_member. split.
  - intros [p [[a [Ha Hp]] Hq]]. exists (lr_pair_lift f a). split.
    + exists a. auto.
    + apply lr_pair_lift_member. exists p. auto.
  - intros [b [[a [Ha ->]] Hq]]. apply lr_pair_lift_member in Hq.
    destruct Hq as [p [Hp Hq]]. exists p. split; [exists a|]; auto.
Qed.
Definition lr_pair_collect (ps : list lr_pair) := lr_pair_alpha (fun p => In p ps).
Theorem lr_pair_collect_member ps q :
  lr_pair_member (lr_pair_collect ps) q <-> exists p, In p ps /\ lr_pair_le q p.
Proof. apply lr_pair_alpha_member. Qed.
Theorem lr_pair_lift_collect f ps :
  (forall x y, lr_pair_le x y -> lr_pair_le (f x) (f y)) ->
  lr_pair_equiv (lr_pair_lift f (lr_pair_collect ps)) (lr_pair_collect (map f ps)).
Proof.
  intros Hmono q. rewrite lr_pair_lift_member, lr_pair_collect_member. split.
  - intros [p [Hp Hq]]. apply lr_pair_collect_member in Hp.
    destruct Hp as [r [Hr Hp]]. exists (f r). split; [apply in_map, Hr|].
    eapply lr_pair_le_trans; [exact Hq|apply Hmono, Hp].
  - intros [p [Hp Hq]]. apply in_map_iff in Hp. destruct Hp as [r [<- Hr]].
    exists r. split; [|exact Hq]. apply lr_pair_collect_member.
    exists r. split; [exact Hr|apply lr_pair_le_refl].
Qed.

Definition lr_pair_idle (p : lr_pair) : lr_pair := (fst p + 1, snd p).
Definition lr_pair_request theta rho size (p : lr_pair) : lr_pair :=
  let envelope := lr_finish theta rho (fst p) (snd p) size in
  (Qmax (fst p + 1) envelope, envelope).
Theorem lr_pair_idle_monotone p q :
  lr_pair_le p q -> lr_pair_le (lr_pair_idle p) (lr_pair_idle q).
Proof. unfold lr_pair_le, lr_pair_idle. simpl. intros [H1 H2]. split; lra. Qed.
Theorem lr_pair_request_monotone theta rho size p q :
  0 < rho -> lr_pair_le p q ->
  lr_pair_le (lr_pair_request theta rho size p) (lr_pair_request theta rho size q).
Proof.
  intros Hr [Ha Hv]. unfold lr_pair_le, lr_pair_request; simpl.
  assert (He : lr_finish theta rho (fst p) (snd p) size <=
    lr_finish theta rho (fst q) (snd q) size).
  { apply lr_finish_monotone; auto; apply Qle_refl. }
  split; [apply Q.max_le_compat|]; try lra.
Qed.
Theorem lr_pair_request_size_monotone theta rho s t p :
  0 < rho -> s <= t ->
  lr_pair_le (lr_pair_request theta rho s p) (lr_pair_request theta rho t p).
Proof.
  intros Hr Hs. unfold lr_pair_le, lr_pair_request; simpl.
  assert (He : lr_finish theta rho (fst p) (snd p) s <=
    lr_finish theta rho (fst p) (snd p) t).
  { apply lr_finish_monotone; auto; apply Qle_refl. }
  split; [apply Q.max_le_compat|]; try lra.
Qed.

(* A diagonal upper bound is a sound further abstraction.  It is not a
   uniform bound on every individual actual response. *)
Theorem lr_pair_request_diagonal theta rho size upperSize clock charge p :
  0 <= theta -> 0 < rho -> size <= upperSize ->
  1 <= charge -> theta + upperSize / rho <= charge ->
  lr_pair_le p (clock, clock) ->
  lr_pair_le (lr_pair_request theta rho size p) (clock + charge, clock + charge).
Proof.
  intros Ht Hr Hs Hd Hcap [Ha Hv]. unfold lr_pair_le, lr_pair_request; simpl in *.
  assert (He : lr_finish theta rho (fst p) (snd p) size <= clock + charge).
  { eapply lr_finish_bounded; eauto. }
  split; [apply lr_qmax_upper|]; lra.
Qed.
Theorem lr_pair_request_rounded theta rho size upperSize clock p :
  0 <= theta -> 0 < rho -> size <= upperSize -> lr_pair_le p (clock, clock) ->
  lr_pair_le (lr_pair_request theta rho size p)
    (clock + inject_Z (lr_ceiling theta rho upperSize),
     clock + inject_Z (lr_ceiling theta rho upperSize)).
Proof.
  intros. eapply lr_pair_request_diagonal; eauto using
    lr_ceiling_at_least_one, lr_ceiling_outward.
Qed.

Definition lr_pair_shift delta (p : lr_pair) : lr_pair :=
  (fst p + delta, snd p + delta).
Theorem lr_pair_shift_order delta p q :
  lr_pair_le (lr_pair_shift delta p) (lr_pair_shift delta q) <-> lr_pair_le p q.
Proof. unfold lr_pair_le, lr_pair_shift; simpl. split; intros [H1 H2]; split; lra. Qed.
Theorem lr_pair_request_shift theta rho size delta p :
  lr_pair_le
    (lr_pair_request theta rho size (lr_pair_shift delta p))
    (lr_pair_shift delta (lr_pair_request theta rho size p)) /\
  lr_pair_le
    (lr_pair_shift delta (lr_pair_request theta rho size p))
    (lr_pair_request theta rho size (lr_pair_shift delta p)).
Proof.
  unfold lr_pair_le, lr_pair_request, lr_pair_shift; simpl.
  rewrite lr_finish_translation.
  setoid_replace (fst p + delta + 1) with ((fst p + 1) + delta) by ring.
  rewrite lr_qmax_translation. repeat split; apply Qle_refl.
Qed.
