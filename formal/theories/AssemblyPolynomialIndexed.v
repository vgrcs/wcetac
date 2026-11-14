(* SPDX-License-Identifier: BSD-3-Clause
   Indexed invariant coverage; polynomial/progress semantics unchanged. *)
From Stdlib Require Import List Bool ZArith.
From WcetProof Require Import Invariant AssemblyOrderIndexed AssemblyOrderSource AssemblyOrderSourceCount
 AssemblyValues AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderProgress AssemblyPolynomial AssemblyPolynomialPotential
 AssemblyPolynomialTermination AssemblyPolynomialRewrite AssemblyPolynomialReflected AssemblyPolynomialReflectedSource.
(* Indexed profile is deliberately restricted to the current degree-two templates.
   Unsupported higher-degree evidence remains available through the reference route. *)
Fixpoint polynomial_degree (e : polynomial) : nat := match e with
| PolyConstant _ => 0%nat | PolyRegister _ => 1%nat
| PolyAdd a b => Nat.max (polynomial_degree a) (polynomial_degree b)
| PolyMultiply a b => (polynomial_degree a + polynomial_degree b)%nat end.
Definition polynomial_quadratic (forms : polynomial_forms) (witnesses : polynomial_edge_witnesses) :=
 forallb (fun pe => Nat.leb (polynomial_degree (snd pe)) 2) forms &&
 forallb (fun ew => Nat.leb (polynomial_degree (rewrite_polynomial (snd ew))) 2) witnesses.
Definition indexed_polynomial_local program rows sites forms witnesses upper initial :=
 polynomial_forms_valid forms && (snd (polynomial_row_bounds forms initial) <=? upper)%Z &&
 forallb (reflected_row_check program sites forms witnesses) rows.
Record polynomial_indexed_result := PolynomialIndexedResult {
 polynomial_indexed_accepted : bool;
 polynomial_indexed_rows : nat;
 polynomial_indexed_edges : nat
}.
Definition polynomial_indexed_source (total : bool) text initial sites evidence witnesses entry refs :=
 if (value_pc (order_value_core initial)=?0)%Z then
 match order_load_source text with
 | None => PolynomialIndexedResult false 0 0
 | Some code =>
 let program:=order_code_image code in let exit:=order_source_exit code in
 let rows:=polynomial_total_rows evidence in
 let work:=order_indexed_work program exit initial rows entry refs in
 PolynomialIndexedResult
 (polynomial_quadratic (polynomial_total_forms evidence) witnesses && invariant_check_result work &&
 indexed_polynomial_local program rows sites (polynomial_total_forms evidence) witnesses
   (polynomial_total_upper evidence) initial &&
 (if total then order_progress_check program exit rows sites (polynomial_total_ranks evidence)
   (polynomial_total_cap evidence) else true))
 (invariant_annotation_visits work) (invariant_coverage_visits work)
 end else PolynomialIndexedResult false 0 0.
Theorem polynomial_indexed_source_refines total text initial sites evidence witnesses entry refs :
 polynomial_indexed_accepted
   (polynomial_indexed_source total text initial sites evidence witnesses entry refs)=true ->
 (if total then reflected_source_total_check text initial sites evidence witnesses
  else reflected_source_count_check text initial sites evidence witnesses)=true.
Proof.
 unfold polynomial_indexed_source.
 destruct ((value_pc (order_value_core initial)=?0)%Z) eqn:He; [|discriminate].
 destruct (order_load_source text) as [code|] eqn:Hcode; [|discriminate].
 cbn [polynomial_indexed_accepted]. rewrite !andb_true_iff.
 intros [[[Hquadratic Hi] Hl] Hp].
 change (order_indexed_check (order_code_image code) (order_source_exit code) initial
   (polynomial_total_rows evidence) entry refs=true) in Hi.
 apply order_indexed_refines in Hi.
 unfold indexed_polynomial_local in Hl; rewrite !andb_true_iff in Hl.
 destruct Hl as [[Hforms Hupper] Hlocal].
 assert (Hr : reflected_potential_check (order_code_image code) (order_source_exit code)
   initial (polynomial_total_rows evidence) sites (polynomial_total_forms evidence)
   witnesses (polynomial_total_upper evidence)=true).
 { unfold reflected_potential_check. now rewrite Hi,Hforms,Hupper,Hlocal. }
 destruct total; unfold reflected_source_total_check,reflected_source_count_check;
 rewrite He,Hcode,Hr; cbn; auto.
Qed.

From WcetProof Require Import AssemblyPolynomialRelationalSource.
Corollary polynomial_indexed_count_certificate text initial sites evidence witnesses entry refs :
 polynomial_indexed_accepted
   (polynomial_indexed_source false text initial sites evidence witnesses entry refs)=true ->
 relational_source_count_certificate text initial sites evidence.
Proof.
 intro H; apply reflected_source_count_certificate with (witnesses:=witnesses).
 exact (polynomial_indexed_source_refines false text initial sites evidence witnesses entry refs H).
Qed.
Corollary polynomial_indexed_total_certificate text initial sites evidence witnesses entry refs :
 polynomial_indexed_accepted
   (polynomial_indexed_source true text initial sites evidence witnesses entry refs)=true ->
 relational_source_total_certificate text initial sites evidence.
Proof.
 intro H; apply reflected_source_total_certificate with (witnesses:=witnesses).
 exact (polynomial_indexed_source_refines true text initial sites evidence witnesses entry refs H).
Qed.
Definition polynomial_indexed_count_sound text initial sites evidence witnesses entry refs H :=
 relational_source_count_sound text initial sites evidence
   (polynomial_indexed_count_certificate text initial sites evidence witnesses entry refs H).
Definition polynomial_indexed_total_sound text initial sites evidence witnesses entry refs H :=
 relational_source_total_sound text initial sites evidence
   (polynomial_indexed_total_certificate text initial sites evidence witnesses entry refs H).
