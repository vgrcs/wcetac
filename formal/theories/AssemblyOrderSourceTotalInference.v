(* SPDX-License-Identifier: BSD-3-Clause *)
From WcetProof Require Import AssemblyOrderSource AssemblyOrderSourceCount AssemblyOrderSourceInference
  AssemblyOrderProgressInference AssemblyOrderTermination AssemblyOrderSourceTermination.
Definition order_source_total_analyze vf budget pf rf text initial sites :=
  match order_source_count_analyze vf budget pf text initial sites,order_load_source text with
  | Some count,Some code => match order_progress_infer rf (order_code_image code)
      (order_source_exit code) (order_count_rows count) sites with
    | Some (ranks,cap) => let evidence := OrderTotalEvidence (order_count_rows count)
        (order_count_witness count) ranks cap in
      if order_source_total_check text initial sites evidence then Some evidence else None
    | None => None end
  | _,_ => None end.
Theorem order_source_total_analyze_checked vf budget pf rf text initial sites evidence :
  order_source_total_analyze vf budget pf rf text initial sites=Some evidence ->
  order_source_total_check text initial sites evidence=true.
Proof.
  unfold order_source_total_analyze.
  destruct (order_source_count_analyze vf budget pf text initial sites) as [count|]; [|discriminate].
  destruct (order_load_source text) as [code|]; [|discriminate].
  destruct (order_progress_infer rf (order_code_image code) (order_source_exit code) (order_count_rows count) sites)
    as [[ranks cap]|]; [|discriminate].
  destruct (order_source_total_check text initial sites
    (OrderTotalEvidence (order_count_rows count) (order_count_witness count) ranks cap)) eqn:E; [|discriminate].
  intro H; inversion H; subst; exact E.
Qed.
