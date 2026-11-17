(* SPDX-License-Identifier: BSD-3-Clause
   Timing-edge coverage work over the verified immutable edge table. Primitive
   lookup, projection, charge evaluation and comparison costs are separate. *)
From Stdlib Require Import List Bool Arith Lia QArith.
From WcetProof Require Import LabelledFlowArray InvariantArray Flow.
Local Open Scope nat_scope.
Definition labelled_flow_edge_work {L} (charge:L->Q) edges (project:nat->nat) source target label dimension :=
 match invariant_array_lookup edges dimension with
 | None => (false,1)
 | Some edge =>
 (Nat.eqb (flow_source edge) (project source) &&
 Nat.eqb (flow_target edge) (project target) &&
 Qle_bool (charge label) (inject_Z (flow_cost edge)),7)
 end.
Theorem labelled_flow_edge_work_reference L (charge:L->Q) edges project source target label dimension :
 fst (labelled_flow_edge_work charge edges project source target label dimension) =
 labelled_flow_array_edge_ok charge edges project source target label dimension.
Proof.
 unfold labelled_flow_edge_work,labelled_flow_array_edge_ok.
 destruct (invariant_array_lookup edges dimension); reflexivity.
Qed.
Theorem labelled_flow_edge_work_bound L (charge:L->Q) edges project source target label dimension :
 snd (labelled_flow_edge_work charge edges project source target label dimension) <= 7.
Proof. unfold labelled_flow_edge_work; destruct (invariant_array_lookup edges dimension); cbn; lia. Qed.
Fixpoint labelled_flow_outputs_work {A L} (charge:L->Q) edges project source
 (outputs:list(A*L)) (refs:list(option nat)) (dimensions:list nat) : bool*nat :=
 match outputs,refs,dimensions with
 | nil,nil,nil => (true,1)
 | output::rest,Some target::targets,dimension::dims =>
 let head := labelled_flow_edge_work charge edges project source target (snd output) dimension in
 if fst head then
 let tail := labelled_flow_outputs_work charge edges project source rest targets dims in
 (fst tail,S(snd head+snd tail)) else (false,S(snd head))
 | _,_,_ => (false,1)
 end.
Theorem labelled_flow_outputs_work_reference A L (charge:L->Q) edges project source
 (outputs:list(A*L)) refs dimensions :
 fst (labelled_flow_outputs_work charge edges project source outputs refs dimensions) =
 labelled_flow_array_outputs_ok charge edges project source outputs refs dimensions.
Proof.
 revert refs dimensions; induction outputs as [|head rest IH]; intros [|[target|]refs] [|dimension dims]; try reflexivity.
 cbn [labelled_flow_outputs_work labelled_flow_array_outputs_ok].
 rewrite <- labelled_flow_edge_work_reference.
 destruct (labelled_flow_edge_work charge edges project source target (snd head) dimension) as [[|] work];
 cbn [fst snd andb]; [apply IH|reflexivity].
Qed.
Theorem labelled_flow_outputs_work_bound A L (charge:L->Q) edges project source
 (outputs:list(A*L)) refs dimensions :
 snd (labelled_flow_outputs_work charge edges project source outputs refs dimensions) <=
 8 * List.length dimensions + 1.
Proof.
 revert refs dimensions; induction outputs as [|head rest IH]; intros [|[target|]refs] [|dimension dims];
 try (cbn [labelled_flow_outputs_work snd List.length]; lia).
 cbn [labelled_flow_outputs_work].
 pose proof (labelled_flow_edge_work_bound L charge edges project source target (snd head) dimension) as H.
 destruct (labelled_flow_edge_work charge edges project source target (snd head) dimension) as [[|] work];
 cbn [fst snd List.length] in *; [specialize (IH refs dims)|]; lia.
Qed.
Print Assumptions labelled_flow_outputs_work_reference.
Print Assumptions labelled_flow_outputs_work_bound.
