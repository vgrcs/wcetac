(* SPDX-License-Identifier: BSD-3-Clause
   Independent bounded progress proposals. Checker has no dependency on search. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import AssemblyValues AssemblyOrderValues AssemblyOrderProgress
  AssemblyPotentialBase AssemblyPotentialInference.
Import ListNotations.
Open Scope Z_scope.
Definition order_progress_relax_row program sites ranks a :=
  let pc := value_pc (order_value_core a) in
  if existsb (Z.eqb pc) sites then ranks else
  match order_successors program a with
  | None => ranks
  | Some outputs => fold_left (fun acc b => potential_raise acc pc
      (1+potential_offset acc (value_pc (order_value_core b)))) outputs ranks end.
Fixpoint order_progress_relax fuel program sites rows ranks := match fuel with
  | O => ranks
  | S remaining => order_progress_relax remaining program sites rows
      (fold_left (order_progress_relax_row program sites) rows ranks) end.
Definition order_progress_infer fuel program exit rows sites :=
  let ranks := order_progress_relax fuel program sites rows [] in
  let cap := fold_left (fun bound a => Z.max bound
    (potential_offset ranks (value_pc (order_value_core a)))) rows 0 in
  if order_progress_check program exit rows sites ranks cap then Some (ranks,cap) else None.
Theorem order_progress_infer_checked fuel program exit rows sites ranks cap :
  order_progress_infer fuel program exit rows sites=Some (ranks,cap) ->
  order_progress_check program exit rows sites ranks cap=true.
Proof.
  unfold order_progress_infer.
  destruct (order_progress_check program exit rows sites (order_progress_relax fuel program sites rows [])
    (fold_left (fun bound a => Z.max bound (potential_offset (order_progress_relax fuel program sites rows [])
      (value_pc (order_value_core a)))) rows 0)) eqn:E; [|discriminate].
  intro H; inversion H; subst; exact E.
Qed.
