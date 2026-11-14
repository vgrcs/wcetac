(* SPDX-License-Identifier: BSD-3-Clause
   Standalone fixed-point producer and immutable value-invariant checker.
   Fuel bounds analysis work only. No execution counts or timing quantities. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues.
Import ListNotations.
Open Scope Z_scope.

Definition value_same a b := (value_pc a =? value_pc b) && Bool.eqb (value_zero a) (value_zero b).
Definition value_included a b := value_same a b &&
  forallb (fun k => (interval_lower (value_registers b k) <=? interval_lower (value_registers a k)) &&
                    (interval_upper (value_registers a k) <=? interval_upper (value_registers b k)))
    (seq 0 15).
Lemma value_same_sound a b : value_same a b = true ->
  value_pc a = value_pc b /\ value_zero a = value_zero b.
Proof.
  unfold value_same; rewrite andb_true_iff, Z.eqb_eq.
  intros [Hp Hz]; split; [exact Hp|]. destruct (value_zero a), (value_zero b); cbn in Hz; congruence.
Qed.
Theorem value_included_sound a b s : value_included a b = true ->
  value_gamma a s -> value_gamma b s.
Proof.
  unfold value_included; rewrite andb_true_iff; intros [He Hregs] [Hp [Hz Hg]].
  apply value_same_sound in He as [Hpc Hzero].
  split; [congruence|]; split; [congruence|].
  intros k Hk; apply forallb_forall with (x:=k) in Hregs; [|apply in_seq; lia].
  apply andb_true_iff in Hregs as [Hl Hu]; apply Z.leb_le in Hl; apply Z.leb_le in Hu.
  eapply interval_inclusion_sound; [split; eassumption|auto].
Qed.
Definition value_covered rows a := existsb (value_included a) rows.
Definition values_gamma rows s := exists a, In a rows /\ value_gamma a s.
Lemma value_covered_sound rows a s : value_covered rows a = true ->
  value_gamma a s -> values_gamma rows s.
Proof.
  unfold value_covered; rewrite existsb_exists; intros [b [Hin Hinc]] Hs.
  exists b; split; [exact Hin|eapply value_included_sound; eauto].
Qed.

(* Missing instructions are accepted only at the independently declared exit.
   Unsupported operand forms and every other missing instruction fail closed. *)
Definition value_check_row program exit rows a :=
  match program (value_pc a) with
  | None => value_pc a =? exit
  | Some _ => match value_successors program a with
              | None => false | Some outputs => forallb (value_covered rows) outputs end
  end.
Definition value_check program exit initial rows :=
  value_covered rows initial && forallb (value_check_row program exit rows) rows.

Theorem value_check_closed program exit initial rows s t :
  value_check program exit initial rows = true -> values_gamma rows s ->
  loop_step program s t -> values_gamma rows t.
Proof.
  unfold value_check; rewrite andb_true_iff; intros [_ Hcheck] [a [Ha Hs]] Hstep.
  apply forallb_forall with (x:=a) in Hcheck; [|exact Ha].
  unfold value_check_row in Hcheck.
  destruct (program (value_pc a)) as [ins|] eqn:E.
  - destruct (value_successors program a) as [outputs|] eqn:Ho; [|discriminate].
    destruct (value_successors_sound _ _ _ _ _ Hs Ho Hstep) as [b [Hb Hbt]].
    apply forallb_forall with (x:=b) in Hcheck; [|exact Hb].
    eapply value_covered_sound; eauto.
  - destruct Hs as [Hp _]; unfold loop_step, loop_next in Hstep.
    rewrite Hp, E in Hstep; discriminate.
Qed.

Inductive value_reachable program (initial : loop_state) : loop_state -> Prop :=
| ValueReachInitial : value_reachable program initial initial
| ValueReachStep s t : value_reachable program initial s -> loop_step program s t ->
    value_reachable program initial t.

Theorem value_check_reachable program exit initial rows s t :
  value_check program exit initial rows = true -> value_gamma initial s ->
  value_reachable program s t -> values_gamma rows t.
Proof.
  intros Hcheck Hinit Hreach; induction Hreach.
  - eapply value_covered_sound; [|exact Hinit].
    unfold value_check in Hcheck; now apply andb_true_iff in Hcheck as [Hcheck _].
  - eapply value_check_closed; eauto.
Qed.

Theorem value_check_no_false_exit program exit initial rows s :
  value_check program exit initial rows = true -> values_gamma rows s ->
  program (loop_pc s) = None -> loop_pc s = exit.
Proof.
  unfold value_check; rewrite andb_true_iff; intros [_ Hcheck] [a [Ha [Hp _]]] Hnone.
  apply forallb_forall with (x:=a) in Hcheck; [|exact Ha].
  unfold value_check_row in Hcheck; rewrite Hp in Hnone; rewrite Hnone in Hcheck.
  apply Z.eqb_eq in Hcheck; congruence.
Qed.

Theorem value_check_progress program exit initial rows s :
  value_check program exit initial rows = true -> values_gamma rows s ->
  loop_pc s = exit \/ exists t, loop_step program s t.
Proof.
  intros Hc Hs; destruct Hs as [a [Ha Hg]].
  destruct (program (value_pc a)) as [ins|] eqn:E.
  - right; unfold value_check in Hc; apply andb_true_iff in Hc as [_ Hc].
    apply forallb_forall with (x:=a) in Hc; [|exact Ha].
    unfold value_check_row in Hc; rewrite E in Hc.
    destruct (value_successors program a) as [outputs|] eqn:Ho; [|discriminate].
    eapply value_successors_progress; eauto.
  - left; eapply value_check_no_false_exit; [exact Hc|exists a; eauto|].
    destruct Hg as [Hp _]; now rewrite Hp.
Qed.

(* Standard endpoint widening with zero as an intermediate threshold.
   For each endpoint: retain it, move to zero, then to the word boundary.
   This is unrelated to how many times a source loop executes. *)
Definition value_widen_interval a b := SignedInterval
  (if interval_lower b <? interval_lower a
   then if 0 <=? interval_lower b then 0 else word_minimum else interval_lower a)
  (if interval_upper a <? interval_upper b
   then if interval_upper b <=? 0 then 0 else word_maximum else interval_upper a).
Lemma value_widen_left a b x : interval_gamma a x -> interval_gamma (value_widen_interval a b) x.
Proof.
  unfold interval_gamma, value_widen_interval; cbn; intros [Hw Ha]; split; [exact Hw|].
  repeat match goal with |- context [if ?c then _ else _] => destruct c eqn:? end;
    repeat match goal with H : Z.ltb _ _ = _ |- _ => apply Z.ltb_spec in H end;
    repeat match goal with H : Z.leb _ _ = _ |- _ => apply Z.leb_spec in H end; lia.
Qed.
Lemma value_widen_right a b x : interval_gamma b x -> interval_gamma (value_widen_interval a b) x.
Proof.
  unfold interval_gamma, value_widen_interval; cbn; intros [Hw Hb]; split; [exact Hw|].
  repeat match goal with |- context [if ?c then _ else _] => destruct c eqn:? end;
    repeat match goal with H : Z.ltb _ _ = _ |- _ => apply Z.ltb_spec in H end;
    repeat match goal with H : Z.leb _ _ = _ |- _ => apply Z.leb_spec in H end; lia.
Qed.
Definition value_merge (widening : bool) a b := ValueState (value_pc a)
  (fun k => if widening then value_widen_interval (value_registers a k) (value_registers b k)
            else interval_join (value_registers a k) (value_registers b k)) (value_zero a).
Lemma value_merge_left widening a b s : value_gamma a s -> value_gamma (value_merge widening a b) s.
Proof.
  intros [Hp [Hz Hr]]; split; [exact Hp|]; split; [exact Hz|].
  intros k Hk; cbn; destruct widening; [apply value_widen_left|apply interval_join_left]; auto.
Qed.
Lemma value_merge_right widening a b s : value_same a b = true ->
  value_gamma b s -> value_gamma (value_merge widening a b) s.
Proof.
  intros He [Hp [Hz Hr]]; apply value_same_sound in He as [Hpc Hzero].
  split; cbn; [congruence|]; split; cbn; [congruence|].
  intros k Hk; destruct widening; [apply value_widen_right|apply interval_join_right]; auto.
Qed.

Fixpoint value_insert widening a rows :=
  match rows with
  | [] => [a]
  | b::rest => if value_same b a then value_merge widening b a :: rest
               else b :: value_insert widening a rest
  end.
Definition value_expand program widening frozen :=
  fold_left (fun rows a => match value_successors program a with
    | None => rows
    | Some outputs => fold_left (fun acc b => value_insert widening b acc) outputs rows
    end) frozen frozen.
Fixpoint value_iterate fuel widening program exit initial rows : option (list value_state) :=
  if value_check program exit initial rows then Some rows else
  match fuel with
  | O => None
  | S remaining => value_iterate remaining widening program exit initial
       (value_expand program widening rows)
  end.
Definition value_analyze fuel widening program exit initial :=
  value_iterate fuel widening program exit initial [initial].

Theorem value_iterate_checked fuel widening program exit initial rows result :
  value_iterate fuel widening program exit initial rows = Some result ->
  value_check program exit initial result = true.
Proof.
  revert rows; induction fuel; intros rows; cbn;
    destruct (value_check program exit initial rows) eqn:E; intros H;
    try discriminate; try (inversion H; subst; exact E); eauto.
Qed.
Theorem value_analyze_sound fuel widening program exit initial result s t :
  value_analyze fuel widening program exit initial = Some result ->
  value_gamma initial s -> value_reachable program s t -> values_gamma result t.
Proof.
  intros H Hi Hr; eapply value_check_reachable; [|exact Hi|exact Hr].
  eapply value_iterate_checked; exact H.
Qed.
