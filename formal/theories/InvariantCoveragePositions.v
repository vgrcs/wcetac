(* SPDX-License-Identifier: BSD-3-Clause
   Positional coverage preserves labels attached to kernel-derived successors.
   Generic: no machine, count, timing or optimization dependency. *)
From Stdlib Require Import List Bool.
From WcetProof Require Import Invariant.
Import ListNotations.

Theorem checked_labelled_coverage_selected {A L} included (e:invariant_evidence A)
 (outputs:list (A*L)) refs output :
 check_coverage included e (map (fun x=>Some (fst x)) outputs) refs=true ->
 In output outputs ->
 exists target upper,
 In (output,Some target) (combine outputs refs) /\
 bounded_annotation e target=Some upper /\ included (fst output) upper=true.
Proof.
 revert refs; induction outputs as [|head rest IH]; intros refs Hcheck Hin; [contradiction|].
 destruct refs as [|[target|] refs]; simpl in Hcheck; try discriminate.
 destruct (bounded_annotation e target) as [upper|] eqn:Hupper; [|discriminate].
 apply andb_true_iff in Hcheck as [Hinclude Htail].
 destruct Hin as [<-|Hin].
 - exists target,upper; split; [now left|auto].
 - destruct (IH refs Htail Hin) as [j [b [Hpair [Hb Hi]]]].
   exists j,b; split; [now right|auto].
Qed.
