(* SPDX-License-Identifier: BSD-3-Clause
   Source producer: invariant generation precedes independent affine search. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import AssemblyValues AssemblyOrderValues AssemblyOrderSource
  AssemblyOrderInvariant AssemblyOrderPotential AssemblyOrderValueInference AssemblyOrderInference AssemblyOrderSourceCount.
Import ListNotations.
Open Scope Z_scope.
Definition order_source_count_analyze vf budget pf text initial sites :=
  if value_pc (order_value_core initial) =? 0 then match order_load_source text with
  | None => None
  | Some code => match order_value_analyze vf (order_program_thresholds code)
      (order_code_image code) (order_source_exit code) initial with
    | None => None
    | Some rows => match order_infer budget pf (order_code_image code) (order_source_exit code) initial rows sites with
      | None => None
      | Some witness => let evidence := OrderCountEvidence rows witness in
          if order_source_count_check text initial sites evidence then Some evidence else None end end end
  else None.
Theorem order_source_analyze_checked vf budget pf text initial sites evidence :
  order_source_count_analyze vf budget pf text initial sites=Some evidence ->
  order_source_count_check text initial sites evidence=true.
Proof.
  unfold order_source_count_analyze.
  destruct (value_pc (order_value_core initial) =? 0); [|discriminate].
  destruct (order_load_source text) as [code|]; [|discriminate].
  destruct (order_value_analyze vf (order_program_thresholds code) (order_code_image code)
    (order_source_exit code) initial) as [rows|]; [|discriminate].
  destruct (order_infer budget pf (order_code_image code) (order_source_exit code) initial rows sites)
    as [witness|]; [|discriminate].
  destruct (order_source_count_check text initial sites (OrderCountEvidence rows witness)) eqn:E; [|discriminate].
  intro H; inversion H; subst; exact E.
Qed.
