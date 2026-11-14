(* SPDX-License-Identifier: BSD-3-Clause
   Ordering extension of the established sequential core. The stored results
   of signed/unsigned comparison survive non-flag-setting instructions. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 WordBits AssemblyValueSemantics.
Import ListNotations.
Open Scope Z_scope.
Inductive order_condition := SignedLT | SignedLE | SignedGE | SignedGT
  | UnsignedLO | UnsignedLS | UnsignedHS | UnsignedHI | Always.
Definition order_condition_test condition zero signed_less unsigned_less :=
  match condition with
  | SignedLT => signed_less | SignedLE => signed_less || zero
  | SignedGE => negb signed_less | SignedGT => negb signed_less && negb zero
  | UnsignedLO => unsigned_less | UnsignedLS => unsigned_less || zero
  | UnsignedHS => negb unsigned_less | UnsignedHI => negb unsigned_less && negb zero
  | Always => true end.
Inductive order_instruction := OrderBase (instruction : loop_instruction)
  | OrderBranch (condition : order_condition) (target : Z).
Record order_state := OrderState {
  order_core : loop_state;
  order_signed_less : bool;
  order_unsigned_less : bool
}.
Definition order_program := Z -> option order_instruction.
Definition order_pc s := loop_pc (order_core s).
Definition order_comparison instruction := match instruction with
  | LoopCompareZero r => Some (r,0)
  | LoopCompareImmediate r k => Some (r,word_wrap k)
  | _ => None end.
Definition order_after instruction previous next := match order_comparison instruction with
  | Some (r,k) => let x := register_read (loop_registers next) r in
      OrderState next (x <? k) (word_unsigned x <? word_unsigned k)
  | None => OrderState next (order_signed_less previous) (order_unsigned_less previous) end.
Definition order_next (program : order_program) s :=
  match program (order_pc s) with
  | None => None
  | Some (OrderBase instruction) => option_map (order_after instruction s)
      (loop_next (fun _ => Some instruction) (order_core s))
  | Some (OrderBranch condition target) =>
      let b := order_condition_test condition (loop_zero (order_core s))
        (order_signed_less s) (order_unsigned_less s) in
      Some (OrderState (LoopState (if b then target else order_pc s+4)
        (loop_registers (order_core s)) (loop_zero (order_core s)))
        (order_signed_less s) (order_unsigned_less s)) end.
Definition order_step program s t := order_next program s=Some t.

(* On admitted signed words, the unsigned comparison has the expected bit
   interpretation. This bridge is reused in the interval classifier. *)
Definition order_unsigned x := if x <? 0 then x+word_modulus else x.
Lemma order_unsigned_correct x : word_minimum <= x <= word_maximum ->
  order_unsigned x=word_unsigned x.
Proof. intro H; unfold order_unsigned; symmetry; now apply word_unsigned_signed. Qed.
Lemma order_unsigned_order x y : word_minimum <= x <= word_maximum ->
  word_minimum <= y <= word_maximum ->
  (word_unsigned x <? word_unsigned y) =
  (if x <? 0 then if y <? 0 then x <? y else false
   else if y <? 0 then true else x <? y).
Proof.
  intros Hx Hy; rewrite (word_unsigned_signed _ Hx),(word_unsigned_signed _ Hy).
  destruct (x <? 0) eqn:Ex; destruct (y <? 0) eqn:Ey;
    (apply Z.ltb_lt in Ex || apply Z.ltb_ge in Ex);
    (apply Z.ltb_lt in Ey || apply Z.ltb_ge in Ey).
  - apply Bool.eq_true_iff_eq; rewrite !Z.ltb_lt; lia.
  - apply Z.ltb_ge; unfold word_modulus,word_minimum,word_maximum in *; lia.
  - apply Z.ltb_lt; unfold word_modulus,word_minimum,word_maximum in *; lia.
  - reflexivity.
Qed.
