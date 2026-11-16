(* SPDX-License-Identifier: BSD-3-Clause
   Prepared sparse offsets, ranks and membership for immutable count evidence.
   Tables are built outside local-obligation loops. Duplicate offsets retain
   their first binding; absent offsets remain zero. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import IntegerLookup AssemblyPotentialBase.
Import ListNotations.
Local Open Scope Z_scope.
Definition indexed_offset (bindings:list(Z*Z)) :=
 let table:=integer_table bindings in
 fun pc=>match integer_lookup table pc with Some value=>value|None=>0 end.
Definition indexed_site (sites:list Z) :=
 let table:=integer_table (map (fun pc=>(pc,tt)) sites) in
 fun pc=>match integer_lookup table pc with Some _=>true|None=>false end.
Lemma indexed_offset_reference bindings pc :
 indexed_offset bindings pc=potential_offset bindings pc.
Proof.
 unfold indexed_offset; rewrite integer_table_lookup.
 induction bindings as [|[key value]rest IH]; cbn; [reflexivity|].
 now destruct (pc=?key).
Qed.
Lemma indexed_site_reference sites pc :
 indexed_site sites pc=existsb (Z.eqb pc) sites.
Proof.
 unfold indexed_site; rewrite integer_table_lookup.
 induction sites as [|key rest IH]; cbn; [reflexivity|].
 now destruct (pc=?key).
Qed.
Definition indexed_charge (site:Z->bool) pc : Z := if site pc then 1 else 0.
Lemma indexed_charge_reference sites pc :
 indexed_charge(indexed_site sites)pc=potential_charge sites pc.
Proof. unfold indexed_charge,potential_charge; now rewrite indexed_site_reference. Qed.
Lemma lookup_forallb_ext A (f g:A->bool) xs :
 (forall x,f x=g x) -> forallb f xs=forallb g xs.
Proof. intro H; induction xs; cbn; [reflexivity|now rewrite H,IHxs]. Qed.
