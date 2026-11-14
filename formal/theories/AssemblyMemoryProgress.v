(* SPDX-License-Identifier: BSD-3-Clause
   Separate immutable progress ranks for uncounted memory CFG transitions. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyValues AssemblyOrderSemantics AssemblyOrderValues
 AssemblyMemoryCFG AssemblyMemoryPotential AssemblyPotentialBase Invariant.
Import ListNotations.
Open Scope Z_scope.
Definition memory_progress_row p sites ranks cap a :=
 let pc:=value_pc(order_value_core(fst a)) in
 (0<=?potential_offset ranks pc) && (potential_offset ranks pc<=?cap) &&
 if existsb(Z.eqb pc)sites then true else
 match memory_cfg_outputs p a with
 |None=>false |Some outputs=>forallb(fun b=>potential_offset ranks(value_pc(order_value_core(fst b)))
 <?potential_offset ranks pc)outputs end.
Definition memory_progress_check p evidence sites ranks cap :=
 (0<=?cap) && (match memory_cfg_image p (memory_cfg_exit p) with None=>true|Some _=>false end) &&
 forallb(fun i=>match bounded_annotation evidence i with None=>false
 |Some a=>memory_cfg_admitted p a && memory_progress_row p sites ranks cap a end)(seq 0(annotation_count evidence)).
Lemma memory_progress_checked_row p evidence sites ranks cap s :
 memory_progress_check p evidence sites ranks cap=true -> covered memory_cfg_gamma evidence s ->
 exists a,memory_cfg_gamma a s /\ memory_cfg_admitted p a=true /\ memory_progress_row p sites ranks cap a=true.
Proof.
 unfold memory_progress_check; rewrite !andb_true_iff.
 intros [_ Hrows] [i [a [Hget Hg]]].
 apply forallb_forall with (x:=i) in Hrows.
 - rewrite Hget in Hrows; apply andb_true_iff in Hrows; exists a; tauto.
 - apply in_seq; split; [lia|eapply bounded_annotation_some;exact Hget].
Qed.
Lemma memory_progress_bounds p evidence sites ranks cap s :
 memory_progress_check p evidence sites ranks cap=true -> covered memory_cfg_gamma evidence s ->
 0<=potential_offset ranks(order_pc(fst s))<=cap.
Proof.
 intros Hcheck Hcover; destruct(memory_progress_checked_row _ _ _ _ _ _ Hcheck Hcover) as [a [Hg [Had Hr]]].
 unfold memory_progress_row in Hr; apply andb_true_iff in Hr as [Hb _]; apply andb_true_iff in Hb as [Hl Hu].
 apply Z.leb_le in Hl,Hu; unfold order_pc; rewrite(proj1(proj1(proj1 Hg))); auto.
Qed.
Lemma memory_progress_uncounted p evidence sites ranks cap s t :
 memory_progress_check p evidence sites ranks cap=true -> covered memory_cfg_gamma evidence s ->
 memory_cfg_next p s=Some t -> potential_charge sites(order_pc(fst s))=0 ->
 potential_offset ranks(order_pc(fst t))<potential_offset ranks(order_pc(fst s)).
Proof.
 intros Hcheck Hcover Hstep Hz.
 destruct(memory_progress_checked_row _ _ _ _ _ _ Hcheck Hcover) as [a [Hg [Had Hr]]].
 unfold memory_progress_row in Hr; apply andb_true_iff in Hr as [_ Hr].
 unfold potential_charge,order_pc in Hz; rewrite(proj1(proj1(proj1 Hg))) in Hz.
 destruct(existsb(Z.eqb(value_pc(order_value_core(fst a))))sites); try discriminate.
 destruct(memory_cfg_outputs p a) as [outputs|] eqn:Ho; try discriminate.
 destruct(memory_cfg_outputs_contains _ _ _ _ _ Had Ho Hg Hstep) as [b [Hb Hbg]].
 apply forallb_forall with (x:=b) in Hr; [|exact Hb]. apply Z.ltb_lt in Hr.
 unfold order_pc; rewrite(proj1(proj1(proj1 Hg))),(proj1(proj1(proj1 Hbg))); exact Hr.
Qed.

From WcetProof Require Import AssemblyAffineForm PotentialCount CountProgress.
Definition memory_total_check p evidence sites terms offsets upper ranks cap :=
 memory_potential_check p evidence sites terms offsets upper && memory_progress_check p evidence sites ranks cap.
Definition memory_total_rank terms offsets ranks cap s :=
 counted_progress_rank cap (memory_potential terms offsets s)(potential_offset ranks(order_pc(fst s))).
Theorem memory_total_rank_decreases p evidence sites terms offsets upper ranks cap s t :
 memory_total_check p evidence sites terms offsets upper ranks cap=true ->
 reachable(memory_cfg_initial p)(memory_cfg_step p) tt s -> memory_cfg_next p s=Some t ->
 (memory_total_rank terms offsets ranks cap t<memory_total_rank terms offsets ranks cap s)%nat.
Proof.
 unfold memory_total_check; rewrite andb_true_iff; intros [Hpotential Hprogress] Hs Hstep.
 pose proof Hpotential as Hparts; unfold memory_potential_check in Hparts; rewrite !andb_true_iff in Hparts.
 destruct Hparts as [[[Hv Hterms] Hu] Hrows].
 assert(Ht:reachable(memory_cfg_initial p)(memory_cfg_step p) tt t) by(eapply reachable_step;eauto).
 pose proof(memory_cfg_invariant_sound _ _ Hv _ Hs) as Hcs.
 pose proof(memory_cfg_invariant_sound _ _ Hv _ Ht) as Hct.
 destruct(memory_potential_checked_row _ _ _ _ _ _ _ Hpotential Hcs) as [a [Hg [Had Hr]]].
 destruct(memory_potential_checked_row _ _ _ _ _ _ _ Hpotential Hct) as [b [Hbg [Hbad Hbr]]].
 unfold memory_total_rank; eapply counted_progress_decreases with (charge:=potential_charge sites(order_pc(fst s))).
 - unfold memory_progress_check in Hprogress; rewrite !andb_true_iff in Hprogress.
   destruct Hprogress as [[Hcap _] _]; apply Z.leb_le; exact Hcap.
 - eapply memory_potential_row_nonnegative; eauto.
 - eapply memory_potential_row_nonnegative; eauto.
 - eapply memory_progress_bounds; eauto.
 - eapply memory_progress_bounds; eauto.
 - unfold potential_charge; destruct(existsb(Z.eqb(order_pc(fst s)))sites); auto.
 - exact(proj2(memory_potential_row_local _ _ _ _ _ _ _ Hterms Had Hg Hr Hstep)).
 - eapply memory_progress_uncounted; eauto.
Qed.
Theorem memory_total_no_infinite p evidence sites terms offsets upper ranks cap run :
 memory_total_check p evidence sites terms offsets upper ranks cap=true ->
 memory_cfg_gamma(memory_cfg_entry p)(run 0%nat) ->
 ~(forall n,memory_cfg_next p (run n)=Some(run(S n))).
Proof.
 intros Hcheck Hi.
 eapply (ranked_no_infinite (fun s t=>memory_cfg_next p s=Some t)) with
 (invariant:=reachable(memory_cfg_initial p)(memory_cfg_step p) tt)
 (rank:=memory_total_rank terms offsets ranks cap).
 - intros s t Hs Hstep; eapply reachable_step; eauto.
 - intros s t Hs Hstep; eapply memory_total_rank_decreases; eauto.
 - apply reachable_initial; exact Hi.
Qed.

Lemma memory_checked_architectural_progress p evidence s :
 check_invariant(memory_cfg_ops p) tt evidence=true -> covered memory_cfg_gamma evidence s ->
 (memory_cfg_image p (order_pc(fst s))=None /\ order_pc(fst s)=memory_cfg_exit p) \/
 exists t,memory_cfg_next p s=Some t.
Proof.
 intros Hcheck [i [a [Hget Hg]]].
 pose proof(@check_invariant_row unit memory_cfg_annotation (memory_cfg_ops p) tt evidence i Hcheck
 (@bounded_annotation_some memory_cfg_annotation evidence i a Hget)) as Hrow.
 unfold check_annotation in Hrow; rewrite Hget in Hrow.
 destruct(coverage_at evidence i); try discriminate.
 apply andb_true_iff in Hrow as [Had Hrow].
 cbn [derived_successors memory_cfg_ops] in Hrow.
 destruct(memory_cfg_outputs p a) as [outputs|] eqn:Ho; try discriminate.
 eapply memory_cfg_outputs_progress; [exact Had|exact Ho|exact Hg].
Qed.
Theorem memory_total_terminates p evidence sites terms offsets upper ranks cap s :
 memory_total_check p evidence sites terms offsets upper ranks cap=true -> memory_cfg_gamma(memory_cfg_entry p) s ->
 exists t count length,
 counted_path (fun s t=>memory_cfg_next p s=Some t)
 (fun s (_:memory_cfg_state)=>potential_charge sites(order_pc(fst s))) s t count length /\
 memory_cfg_image p (order_pc(fst t))=None /\ order_pc(fst t)=memory_cfg_exit p /\ 0<=count<=upper.
Proof.
 intros Hcheck Hi.
 pose proof Hcheck as Hparts; unfold memory_total_check in Hparts; apply andb_true_iff in Hparts as [Hpotential Hprogress].
 assert(Hv:check_invariant(memory_cfg_ops p) tt evidence=true).
 { unfold memory_potential_check in Hpotential; rewrite !andb_true_iff in Hpotential; tauto. }
 assert(Hclosed:count_invariant_closed(fun s t=>memory_cfg_next p s=Some t)
 (reachable(memory_cfg_initial p)(memory_cfg_step p)tt)).
 { intros x y Hx Hstep; eapply reachable_step; eauto. }
 assert(Hinitial:reachable(memory_cfg_initial p)(memory_cfg_step p)tt s) by(apply reachable_initial;exact Hi).
 destruct(ranked_terminal_path (fun s t=>memory_cfg_next p s=Some t)
 (reachable(memory_cfg_initial p)(memory_cfg_step p)tt)
 (fun t=>memory_cfg_image p (order_pc(fst t))=None /\ order_pc(fst t)=memory_cfg_exit p)
 (memory_total_rank terms offsets ranks cap) Hclosed
 (fun x y Hx Hxy=>memory_total_rank_decreases _ _ _ _ _ _ _ _ _ _ Hcheck Hx Hxy)
 (fun x Hx=>memory_checked_architectural_progress _ _ _ Hv (memory_cfg_invariant_sound _ _ Hv _ Hx))
 (fun s (_:memory_cfg_state)=>potential_charge sites(order_pc(fst s))) s Hinitial)
 as [t [count [length [Hpath [Hnone Hexit]]]]].
 exists t,count,length; split; [exact Hpath|]. split; [exact Hnone|]. split; [exact Hexit|].
 eapply memory_checked_potential_prefix_bound; eauto.
Qed.

(* Architectural steps, including uncounted instructions; this is not a cycle
   bound and contains no pipeline timing constant. *)
Theorem memory_total_prefix_length p evidence sites terms offsets upper ranks cap s t count length :
 memory_total_check p evidence sites terms offsets upper ranks cap=true -> memory_cfg_gamma(memory_cfg_entry p) s ->
 counted_path (fun s t=>memory_cfg_next p s=Some t)
 (fun s (_:memory_cfg_state)=>potential_charge sites(order_pc(fst s))) s t count length ->
 (length<=Z.to_nat((cap+1)*upper+cap))%nat.
Proof.
 intros Hcheck Hi Hpath.
 assert(Hinitial:reachable(memory_cfg_initial p)(memory_cfg_step p)tt s) by(apply reachable_initial;exact Hi).
 assert(Hlen:(memory_total_rank terms offsets ranks cap t+length<=memory_total_rank terms offsets ranks cap s)%nat).
 { eapply ranked_prefix_length with (invariant:=reachable(memory_cfg_initial p)(memory_cfg_step p)tt).
   - intros x y Hx Hxy; eapply reachable_step; eauto.
   - intros x y Hx Hxy; eapply memory_total_rank_decreases; eauto.
   - exact Hpath.
   - exact Hinitial. }
 unfold memory_total_check in Hcheck; apply andb_true_iff in Hcheck as [Hpotential Hprogress].
 pose proof Hpotential as Hparts; unfold memory_potential_check in Hparts; rewrite !andb_true_iff in Hparts.
 destruct Hparts as [[[Hv Hterms] Hu] Hrows]. apply Z.leb_le in Hu.
 pose proof(memory_cfg_invariant_sound _ _ Hv _ Hinitial) as Hcover.
 pose proof(memory_progress_bounds _ _ _ _ _ _ Hprogress Hcover) as Hrank.
 destruct(memory_potential_checked_row _ _ _ _ _ _ _ Hpotential Hcover) as [a [Hg [Had Hr]]].
 pose proof(memory_potential_row_nonnegative _ _ _ _ _ _ Hterms Hg Hr) as Hnonneg.
 assert(Hupper:memory_potential terms offsets s<=upper).
 { pose proof(affine_bounds _ _ _ Hterms (proj1(proj1 Hi))).
   unfold memory_potential,AssemblyOrderPotential.order_potential,AssemblyAffinePotential.affine_potential.
   rewrite(proj1(proj1(proj1 Hi))); lia. }
 assert(Hcap:0<=cap).
 { unfold memory_progress_check in Hprogress; rewrite !andb_true_iff in Hprogress.
   destruct Hprogress as [[Hcap _] _]; apply Z.leb_le;exact Hcap. }
 assert(Hbound:(memory_total_rank terms offsets ranks cap s<=Z.to_nat((cap+1)*upper+cap))%nat).
 { unfold memory_total_rank,counted_progress_rank; apply Z2Nat.inj_le; nia. }
 lia.
Qed.
