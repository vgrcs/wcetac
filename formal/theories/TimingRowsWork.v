(* SPDX-License-Identifier: BSD-3-Clause
   One-pass timing projection accounting, parameterized by local transformers.
   Domain, primitive table, and arithmetic costs are accounted separately. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import Invariant Flow LabelledFlowArray LabelledFlowWork CountListWork.
Local Open Scope nat_scope.
Definition timing_row_work {A L} (successors:A->option(list(A*L))) (terminal:A->bool)
 (charge:L->Q) (evidence:invariant_evidence A) edges (project:nat->nat) exit
 (dimensions:nat->option(list nat)) source :=
 match bounded_annotation evidence source,coverage_at evidence source,dimensions source with
 | Some a,Some refs,Some dims =>
   match successors a with
   | None => (false,4)
   | Some outputs =>
     let checked := labelled_flow_outputs_work charge edges project source outputs refs dims in
     ((if terminal a then Nat.eqb (project source) exit else true) && fst checked,
       8+snd checked)
   end
 | _,_,_ => (false,3)
 end.
Definition timing_dimensions_size (dimensions:nat->option(list nat)) source :=
 match dimensions source with Some dims=>List.length dims | None=>0 end.
Theorem timing_row_work_bound A L successors terminal (charge:L->Q) (evidence:invariant_evidence A)
 edges project exit dimensions source :
 snd (timing_row_work successors terminal charge evidence edges project exit dimensions source) <=
 9+8*timing_dimensions_size dimensions source.
Proof.
 unfold timing_row_work,timing_dimensions_size.
 destruct (bounded_annotation evidence source) as [a|],(coverage_at evidence source) as [refs|],(dimensions source) as [dims|];
 try (cbn; lia).
 destruct (successors a) as [outputs|]; [|cbn; lia].
 pose proof (labelled_flow_outputs_work_bound A L charge edges project source outputs refs dims).
 cbn [snd]; lia.
Qed.
Definition timing_rows_work {A L} successors terminal (charge:L->Q) (evidence:invariant_evidence A)
 edges project exit dimensions indices :=
 count_list_check_work (timing_row_work successors terminal charge evidence edges project exit dimensions) indices.
Theorem timing_rows_work_bound A L successors terminal (charge:L->Q) (evidence:invariant_evidence A)
 edges project exit dimensions indices :
 snd (timing_rows_work successors terminal charge evidence edges project exit dimensions indices) <=
 1 + 10 * List.length indices + 8 *
 fold_right (fun source total => timing_dimensions_size dimensions source + total) 0 indices.
Proof.
 unfold timing_rows_work.
 induction indices as [|source rest IH]; [cbn; lia|].
 cbn [count_list_check_work].
 pose proof (timing_row_work_bound A L successors terminal charge evidence edges project exit dimensions source) as H.
 destruct (timing_row_work successors terminal charge evidence edges project exit dimensions source) as [[|] work];
 cbn [fst snd List.length fold_right] in *.
 - destruct (count_list_check_work (timing_row_work successors terminal charge evidence edges project exit dimensions) rest) as [valid total]; cbn [snd] in *; lia.
 - lia.
Qed.
Print Assumptions timing_row_work_bound.
Print Assumptions timing_rows_work_bound.
