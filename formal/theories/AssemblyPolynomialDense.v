(* SPDX-License-Identifier: BSD-3-Clause
   Dense program-point tables for the quadratic checker. All semantic lookups
   are derived in the kernel from the supplied lists. No list searches remain
   in local checking, except a checked at-most-two-entry witness bucket. *)
From Stdlib Require Import List Bool ZArith Lia PArray.
From WcetProof Require Import DenseLookup CountArray Invariant InvariantArray
 AssemblyValues AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant AssemblyOrderIndexed
 AssemblyOrderSource AssemblyOrderSourceCount AssemblyOrderProgress AssemblyPotentialBase
 AssemblyPolynomial AssemblyPolynomialPotential AssemblyPolynomialRewrite AssemblyPolynomialIdentity
 AssemblyPolynomialReflected AssemblyPolynomialReflectedSource AssemblyPolynomialIndexed
 AssemblyPolynomialTermination AssemblyPolynomialRelationalSource.
Import ListNotations.
Open Scope Z_scope.
Record polynomial_tables := PolynomialTables {
 table_program : PArray.array@{count_array_universe} (option order_instruction);
 table_forms : PArray.array@{count_array_universe} polynomial;
 table_sites : PArray.array@{count_array_universe} bool;
 table_ranks : PArray.array@{count_array_universe} Z;
 table_witnesses : PArray.array@{count_array_universe} (list (Z*polynomial_rewrite))
}.
Definition witness_bindings (ws : polynomial_edge_witnesses) :=
 map (fun x => (fst (fst x),(snd (fst x),snd x))) ws.
Definition build_polynomial_tables code sites forms ranks witnesses :=
 let n := S (Z.to_nat (order_source_exit code)) in
 match dense_build n (fun v _ => Some v) None code,
       dense_build n (fun v _ => v) (PolyConstant 0) forms,
       dense_build n (fun _ _ => true) false (map (fun p => (p,tt)) sites),
       dense_build n (fun v _ => v) 0 ranks,
       dense_build n (@cons (Z*polynomial_rewrite)) [] (witness_bindings witnesses) with
 | Some p,Some f,Some s,Some r,Some w =>
   if forallb (fun i => Nat.leb (List.length (count_array_get w i)) 2)
     (seq 0 (count_array_length w)) then Some (PolynomialTables p f s r w) else None
 | _,_,_,_,_ => None end.
Fixpoint bucket_witness (xs : list (Z*polynomial_rewrite)) target :=
 match xs with [] => None | (p,w)::rest => if target=?p then Some w else bucket_witness rest target end.
Definition tables_program t := dense_get None (table_program t).
Definition tables_form t := dense_get (PolyConstant 0) (table_forms t).
Definition tables_site t := dense_get false (table_sites t).
Definition tables_rank t := dense_get 0 (table_ranks t).
Definition tables_witness t p q := bucket_witness (dense_get [] (table_witnesses t) p) q.
Lemma dense_code_spec code pc : dense_spec (fun v _ => Some v) None code pc=order_code_image code pc.
Proof. rewrite order_code_image_reference; induction code as [|[p v] rest IH]; cbn; [reflexivity|now destruct (pc=?p)]. Qed.
Lemma dense_forms_spec forms pc : dense_spec (fun v _ => v) (PolyConstant 0) forms pc=polynomial_at forms pc.
Proof. induction forms as [|[p v] rest IH]; cbn; [reflexivity|now destruct (pc=?p)]. Qed.
Lemma dense_sites_spec sites pc :
 dense_spec (fun (_ : unit) (_ : bool) => true) false (map (fun p => (p,tt)) sites) pc=existsb (Z.eqb pc) sites.
Proof. induction sites; cbn; [reflexivity|now destruct (pc=?a)]. Qed.
Lemma dense_ranks_spec ranks pc : dense_spec (fun v _ => v) 0 ranks pc=potential_offset ranks pc.
Proof. induction ranks as [|[p v] rest IH]; cbn; [reflexivity|now destruct (pc=?p)]. Qed.
Lemma dense_witness_spec witnesses pc target :
 bucket_witness (dense_spec (@cons (Z*polynomial_rewrite)) [] (witness_bindings witnesses) pc) target=
 polynomial_edge_witness witnesses pc target.
Proof.
 induction witnesses as [|[[p q] w] rest IH]; cbn; [reflexivity|].
 destruct (pc=?p); cbn; [now destruct (target=?q)|exact IH].
Qed.
Theorem polynomial_tables_agree code sites forms ranks witnesses t :
 build_polynomial_tables code sites forms ranks witnesses=Some t ->
 (forall pc, tables_program t pc=order_code_image code pc) /\
 (forall pc, tables_form t pc=polynomial_at forms pc) /\
 (forall pc, tables_site t pc=existsb (Z.eqb pc) sites) /\
 (forall pc, tables_rank t pc=potential_offset ranks pc) /\
 (forall pc q, tables_witness t pc q=polynomial_edge_witness witnesses pc q).
Proof.
 unfold build_polynomial_tables.
 destruct (dense_build _ _ _ code) as [p|] eqn:Ep; [|discriminate].
 destruct (dense_build _ _ _ forms) as [f|] eqn:Ef; [|discriminate].
 destruct (dense_build _ _ _ (map _ sites)) as [s|] eqn:Es; [|discriminate].
 destruct (dense_build _ _ _ ranks) as [r|] eqn:Er; [|discriminate].
 destruct (dense_build _ _ _ (witness_bindings witnesses)) as [w|] eqn:Ew; [|discriminate].
 destruct (forallb _ _); [|discriminate]. intro H; inversion H; subst t.
 repeat split; intros; unfold tables_program,tables_form,tables_site,tables_rank,tables_witness;
 cbn [table_program table_forms table_sites table_ranks table_witnesses].
 - rewrite (dense_build_spec _ _ _ _ _ _ _ Ep); apply dense_code_spec.
 - rewrite (dense_build_spec _ _ _ _ _ _ _ Ef); apply dense_forms_spec.
 - rewrite (dense_build_spec _ _ _ _ _ _ _ Es); apply dense_sites_spec.
 - rewrite (dense_build_spec _ _ _ _ _ _ _ Er); apply dense_ranks_spec.
 - rewrite (dense_build_spec _ _ _ _ _ _ _ Ew); apply dense_witness_spec.
Qed.
Definition tables_bounds t a := polynomial_bounds (tables_form t (value_pc (order_value_core a)))
 (value_registers (order_value_core a)).
Definition tables_row t a :=
 (0<=?fst (tables_bounds t a)) &&
 match tables_program t (value_pc (order_value_core a)) with
 | None => true
 | Some ins => match order_successors (tables_program t) a with
 | None => false
 | Some outputs => forallb (fun b =>
   match polynomial_preexpression a ins (tables_form t (value_pc (order_value_core b))),
     tables_witness t (value_pc (order_value_core a)) (value_pc (order_value_core b)) with
   | Some pre,Some w => polynomial_rewrite_check (order_value_core a) w &&
     polynomial_rewrite_identity_check (tables_form t (value_pc (order_value_core a))) pre
       (if tables_site t (value_pc (order_value_core a)) then 1 else 0) w
   | _,_ => false end) outputs end end.
Definition tables_progress_row t cap a :=
 let pc:=value_pc (order_value_core a) in
 (0<=?tables_rank t pc) && (tables_rank t pc<=?cap) &&
 if tables_site t pc then true else
 match tables_program t pc with None => true | Some _ =>
 match order_successors (tables_program t) a with None => false | Some outputs =>
 forallb (fun b => tables_rank t (value_pc (order_value_core b)) <? tables_rank t pc) outputs end end.
Definition tables_progress t exit rows cap :=
 (0<=?cap) && (match tables_program t exit with None => true | Some _ => false end) &&
 forallb (tables_progress_row t cap) rows.
Lemma forallb_ext A (f g : A -> bool) xs :
 (forall x, f x=g x) -> forallb f xs=forallb g xs.
Proof. intro H; induction xs; cbn; [reflexivity|now rewrite H,IHxs]. Qed.
Lemma order_successors_agree p q : (forall pc, p pc=q pc) ->
 forall a, order_successors p a=order_successors q a.
Proof. intros H a; unfold order_successors; now rewrite H. Qed.
Lemma order_check_agree p q : (forall pc, p pc=q pc) ->
 forall exit initial rows, order_check p exit initial rows=order_check q exit initial rows.
Proof.
 intros H exit initial rows; unfold order_check; f_equal; apply forallb_ext; intro a.
 unfold order_check_row; rewrite H,(order_successors_agree _ _ H); reflexivity.
Qed.
Lemma tables_row_agree code sites forms ranks witnesses t :
 build_polynomial_tables code sites forms ranks witnesses=Some t ->
 forall a, tables_row t a=reflected_row_check (order_code_image code) sites forms witnesses a.
Proof.
 intro H; destruct (polynomial_tables_agree _ _ _ _ _ _ H) as [Hp [Hf [Hs [Hr Hw]]]].
 intro a; unfold tables_row,tables_bounds,reflected_row_check,polynomial_row_bounds.
 rewrite Hf,Hp,(order_successors_agree _ _ Hp).
 destruct (order_code_image code (value_pc (order_value_core a))) as [ins|]; [|reflexivity].
 destruct (order_successors (order_code_image code) a) as [outputs|]; [|reflexivity].
 f_equal; apply forallb_ext; intro b; unfold reflected_edge_check.
 rewrite !Hf,Hw,Hs; unfold potential_charge.
 destruct (polynomial_preexpression a ins (polynomial_at forms (value_pc (order_value_core b)))),
 (polynomial_edge_witness witnesses (value_pc (order_value_core a)) (value_pc (order_value_core b))); reflexivity.
Qed.
Lemma tables_progress_agree code sites forms ranks witnesses t exit rows cap :
 build_polynomial_tables code sites forms ranks witnesses=Some t ->
 tables_progress t exit rows cap=order_progress_check (order_code_image code) exit rows sites ranks cap.
Proof.
 intro H; destruct (polynomial_tables_agree _ _ _ _ _ _ H) as [Hp [Hf [Hs [Hr Hw]]]].
 unfold tables_progress,order_progress_check; rewrite Hp; f_equal; apply forallb_ext; intro a.
 unfold tables_progress_row,order_progress_row; rewrite !Hr,Hs,Hp,(order_successors_agree _ _ Hp).
 destruct (existsb _ sites); [reflexivity|]. destruct (order_code_image code (value_pc (order_value_core a))); [|reflexivity].
 destruct (order_successors (order_code_image code) a); [|reflexivity].
 f_equal; apply forallb_ext; intro b; now rewrite !Hr.
Qed.
Definition polynomial_dense_source (total : bool) text initial sites evidence witnesses entry refs :=
 if (value_pc (order_value_core initial)=?0) then
 match order_load_source text with
 | None => PolynomialIndexedResult false 0 0
 | Some code => match build_polynomial_tables code sites (polynomial_total_forms evidence)
   (polynomial_total_ranks evidence) witnesses with
 | None => PolynomialIndexedResult false 0 0
 | Some t =>
 let rows:=polynomial_total_rows evidence in
 let work:=order_indexed_work (tables_program t) (order_source_exit code) initial rows entry refs in
 PolynomialIndexedResult
 (polynomial_quadratic (polynomial_total_forms evidence) witnesses && invariant_check_result work &&
 polynomial_forms_valid (polynomial_total_forms evidence) &&
 (snd (tables_bounds t initial)<=?polynomial_total_upper evidence) &&
 forallb (tables_row t) rows &&
 (if total then tables_progress t (order_source_exit code) rows (polynomial_total_cap evidence) else true))
 (invariant_annotation_visits work) (invariant_coverage_visits work)
 end end else PolynomialIndexedResult false 0 0.
Theorem polynomial_dense_source_refines total text initial sites evidence witnesses entry refs :
 polynomial_indexed_accepted (polynomial_dense_source total text initial sites evidence witnesses entry refs)=true ->
 (if total then reflected_source_total_check text initial sites evidence witnesses
 else reflected_source_count_check text initial sites evidence witnesses)=true.
Proof.
 unfold polynomial_dense_source.
 destruct (value_pc (order_value_core initial)=?0) eqn:He; [|discriminate].
 destruct (order_load_source text) as [code|] eqn:Hcode; [|discriminate].
 destruct (build_polynomial_tables _ _ _ _ _) as [t|] eqn:Ht; [|discriminate].
 cbn [polynomial_indexed_accepted]; rewrite !andb_true_iff.
 intros [[[[[Hdegree Hcover] Hvalid] Hupper] Hrows] Hprogress].
 destruct (polynomial_tables_agree _ _ _ _ _ _ Ht) as [Hp [Hf [Hs [Hr Hw]]]].
 change (order_indexed_check (tables_program t) (order_source_exit code) initial (polynomial_total_rows evidence) entry refs=true) in Hcover.
 apply order_indexed_refines in Hcover.
 rewrite (order_check_agree _ _ Hp) in Hcover.
 unfold tables_bounds in Hupper; rewrite Hf in Hupper.
 assert (Hlocal : forallb (reflected_row_check (order_code_image code) sites (polynomial_total_forms evidence) witnesses)
  (polynomial_total_rows evidence)=true).
 { rewrite <- Hrows; apply forallb_ext; intro a; symmetry; eapply tables_row_agree; exact Ht. }
 assert (Hcheck : reflected_potential_check (order_code_image code) (order_source_exit code) initial
   (polynomial_total_rows evidence) sites (polynomial_total_forms evidence) witnesses (polynomial_total_upper evidence)=true).
 { unfold reflected_potential_check,polynomial_row_bounds. now rewrite Hcover,Hvalid,Hupper,Hlocal. }
 destruct total; unfold reflected_source_total_check,reflected_source_count_check; rewrite He,Hcode,Hcheck; cbn; auto.
 rewrite <- (tables_progress_agree _ _ _ _ _ _ _ _ _ Ht); exact Hprogress.
Qed.
Corollary polynomial_dense_count_certificate text initial sites evidence witnesses entry refs :
 polynomial_indexed_accepted (polynomial_dense_source false text initial sites evidence witnesses entry refs)=true ->
 relational_source_count_certificate text initial sites evidence.
Proof.
 intro H; apply reflected_source_count_certificate with (witnesses:=witnesses).
 exact (polynomial_dense_source_refines false text initial sites evidence witnesses entry refs H).
Qed.
Corollary polynomial_dense_total_certificate text initial sites evidence witnesses entry refs :
 polynomial_indexed_accepted (polynomial_dense_source true text initial sites evidence witnesses entry refs)=true ->
 relational_source_total_certificate text initial sites evidence.
Proof.
 intro H; apply reflected_source_total_certificate with (witnesses:=witnesses).
 exact (polynomial_dense_source_refines true text initial sites evidence witnesses entry refs H).
Qed.
Definition polynomial_dense_count_sound text initial sites evidence witnesses entry refs H :=
 relational_source_count_sound text initial sites evidence
 (polynomial_dense_count_certificate text initial sites evidence witnesses entry refs H).
Definition polynomial_dense_total_sound text initial sites evidence witnesses entry refs H :=
 relational_source_total_sound text initial sites evidence
 (polynomial_dense_total_certificate text initial sites evidence witnesses entry refs H).
(* A bucket scan cannot grow with certificate size in an admitted table. *)
Theorem polynomial_tables_bucket_bound code sites forms ranks witnesses t pc :
 build_polynomial_tables code sites forms ranks witnesses=Some t ->
 (List.length (dense_get [] (table_witnesses t) pc)<=2)%nat.
Proof.
 unfold build_polynomial_tables.
 destruct (dense_build _ _ _ code) as [p|]; [|discriminate].
 destruct (dense_build _ _ _ forms) as [f|]; [|discriminate].
 destruct (dense_build _ _ _ (map _ sites)) as [s|]; [|discriminate].
 destruct (dense_build _ _ _ ranks) as [r|]; [|discriminate].
 destruct (dense_build _ _ _ (witness_bindings witnesses)) as [w|]; [|discriminate].
 destruct (forallb _ _) eqn:Hb; [|discriminate]. intro H; inversion H; subst t.
 cbn [table_witnesses]; unfold dense_get.
 destruct (dense_key (count_array_length w) pc) eqn:Hk; [|cbn; lia].
 apply forallb_forall with (x:=Z.to_nat pc) in Hb.
 - now apply Nat.leb_le in Hb.
 - apply in_seq; apply dense_key_bounds in Hk; lia.
Qed.
Theorem polynomial_dense_coverage_work_bound total text initial sites evidence witnesses entry refs :
 (polynomial_indexed_rows (polynomial_dense_source total text initial sites evidence witnesses entry refs)+
 polynomial_indexed_edges (polynomial_dense_source total text initial sites evidence witnesses entry refs) <=
 List.length (polynomial_total_rows evidence)+invariant_list_coverage_slots refs)%nat.
Proof.
 unfold polynomial_dense_source.
 destruct (value_pc (order_value_core initial)=?0); [|cbn; lia].
 destruct (order_load_source text) as [code|]; [|cbn; lia].
 destruct (build_polynomial_tables _ _ _ _ _) as [t|]; [|cbn; lia].
 cbn [polynomial_indexed_rows polynomial_indexed_edges]; apply order_indexed_work_bound.
Qed.
