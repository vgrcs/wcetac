(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted bounded affine proposals over independently checked value rows. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
  AssemblyOrderInvariant AssemblyOrderPotential AssemblyOrderValueInference
  AssemblyPotentialBase AssemblyPotentialInference AssemblyAffineForm AssemblyAffinePotential AssemblyAffineInference.
Import ListNotations.
Open Scope Z_scope.
Definition order_relax_row program sites terms offsets a :=
  let v := order_value_core a in
  let offsets' := potential_raise offsets (value_pc v) (-affine_lower terms (value_registers v)) in
  match program (value_pc v) with
  | None => offsets'
  | Some ins => match order_effects terms a ins with
    | None => offsets'
    | Some effects => fold_left (fun acc e => potential_raise acc (value_pc v)
        (potential_offset acc (snd e)+fst e+potential_charge sites (value_pc v))) effects offsets'
    end end.
Fixpoint order_relax fuel program sites terms rows offsets := match fuel with
  | O => offsets | S rest => order_relax rest program sites terms rows
      (fold_left (order_relax_row program sites terms) rows offsets) end.
Definition order_candidate fuel program sites raw initial rows :=
  let terms := affine_normalize raw in
  let offsets := order_relax fuel program sites terms rows (affine_seed terms (map order_value_core rows)) in
  AffineWitness terms offsets (Z.max 0 (affine_upper terms (value_registers (order_value_core initial))+
    potential_offset offsets (value_pc (order_value_core initial)))).
Fixpoint order_try budget candidates fuel program exit initial rows sites := match budget,candidates with
  | S remaining,terms::rest => let witness := order_candidate fuel program sites terms initial rows in
      if order_witness_check program exit initial rows sites witness then Some witness
      else order_try remaining rest fuel program exit initial rows sites
  | _,_ => None end.
Definition order_infer budget fuel program exit initial rows sites :=
  order_try budget affine_candidates fuel program exit initial rows sites.
Theorem order_try_checked budget candidates fuel program exit initial rows sites witness :
  order_try budget candidates fuel program exit initial rows sites=Some witness ->
  order_witness_check program exit initial rows sites witness=true.
Proof.
  revert candidates; induction budget as [|budget IH]; intros [|terms rest]; cbn; try discriminate.
  destruct (order_witness_check program exit initial rows sites (order_candidate fuel program sites terms initial rows)) eqn:E.
  - intro H; inversion H; subst; exact E.
  - apply IH.
Qed.
