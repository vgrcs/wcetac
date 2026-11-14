(* SPDX-License-Identifier: BSD-3-Clause
   Affine local count obligations over the independently checked memory/value
   domain. Ordinary instructions retain their existing calculated differences;
   memory differences use checked successor intervals and Word32 semantics. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics
 AssemblyOrderValues AssemblyMemoryCFG AssemblyAffineForm AssemblyAffinePotential
 AssemblyPotentialBase AssemblyOrderPotential AssemblyWordMemory WordMemory WordMemoryAddress RegisterIdentity.
Import ListNotations.
Open Scope Z_scope.
Definition memory_access_delta terms ins (a b:memory_cfg_annotation) := match word_memory_effect_of ins with
 |WordStore _=>0
 |WordLoad rd=>if affine_coefficient terms rd =? 0 then 0 else affine_upper terms(value_registers(order_value_core(fst b)))-
 affine_lower terms(value_registers(order_value_core(fst a))) end.
Lemma memory_store_registers size ins s memory after rs :
 word_memory_effect_of ins=WordStore rs ->
 word_memory_next size ins s memory=Some after ->
 loop_registers(order_core(fst after))=loop_registers(order_core s).
Proof.
 intros He; unfold word_memory_next.
 destruct(word_memory_instruction_admitted ins); try discriminate.
 destruct(checked_word_index _ _ _) as [index|]; try discriminate.
 rewrite He; intro H; inversion H; reflexivity.
Qed.
Lemma memory_load_zero_coefficient size ins s memory after rd terms :
 word_memory_effect_of ins=WordLoad rd -> affine_coefficient terms rd=0 ->
 word_memory_next size ins s memory=Some after ->
 affine_eval terms(loop_registers(order_core(fst after)))=affine_eval terms(loop_registers(order_core s)).
Proof.
 intros He Hzero; unfold word_memory_next.
 destruct(word_memory_instruction_admitted ins); try discriminate.
 destruct(checked_word_index _ _ _) as [index|]; try discriminate.
 rewrite He; intro H; inversion H; cbn [fst memory_state_load order_core loop_registers].
 rewrite affine_eval_write,Hzero; lia.
Qed.
Definition memory_affine_effects p terms a :=
 match memory_cfg_image p (value_pc(order_value_core(fst a))) with
 |None=>Some []
 |Some(MemoryCfgOrder ins)=>order_effects terms (fst a) ins
 |Some(MemoryCfgAccess ins)=>option_map
 (map(fun b=>(memory_access_delta terms ins a b,value_pc(order_value_core(fst b)))))
 (memory_cfg_outputs p a) end.
Theorem memory_affine_effects_sound p terms a s t effects :
 affine_valid terms=true -> memory_cfg_admitted p a=true -> memory_cfg_gamma a s ->
 memory_affine_effects p terms a=Some effects -> memory_cfg_next p s=Some t ->
 exists delta next,In(delta,next) effects /\
 affine_eval terms(loop_registers(order_core(fst t)))<=affine_eval terms(loop_registers(order_core(fst s)))+delta /\
 order_pc(fst t)=next.
Proof.
 intros Hvalid Had Hg He Hstep.
 pose proof(proj1(proj1(proj1 Hg))) as Hpc.
 unfold memory_affine_effects in He.
 destruct(memory_cfg_image p (value_pc(order_value_core(fst a)))) as [[ins|ins]|] eqn:Hi.
 - unfold memory_cfg_next,order_pc in Hstep; rewrite Hpc,Hi in Hstep.
   destruct(order_next(fun _=>Some ins)(fst s)) as [next|] eqn:Hn; try discriminate.
   inversion Hstep; subst t; cbn [fst].
   eapply (order_effects_sound (fun _=>Some ins)); [exact(proj1 Hg)|reflexivity|exact He|exact Hn].
 - destruct(memory_cfg_outputs p a) as [outputs|] eqn:Ho; try discriminate.
   inversion He; subst effects.
   destruct(memory_cfg_outputs_contains _ _ _ _ _ Had Ho Hg Hstep) as [b [Hb Hbg]].
   exists(memory_access_delta terms ins a b),(value_pc(order_value_core(fst b))).
   split; [apply in_map_iff;exists b;auto|]. split.
   + unfold memory_access_delta; destruct(word_memory_effect_of ins) as [rd|rs] eqn:Haccess.
     * destruct(affine_coefficient terms rd =? 0) eqn:Hcoef.
       -- apply Z.eqb_eq in Hcoef.
          unfold memory_cfg_next,order_pc in Hstep; rewrite Hpc,Hi in Hstep.
          setoid_rewrite(memory_load_zero_coefficient _ _ _ _ _ _ _ Haccess Hcoef Hstep); lia.
       -- pose proof(affine_bounds _ _ _ Hvalid (proj1(proj1 Hg))).
          pose proof(affine_bounds _ _ _ Hvalid (proj1(proj1 Hbg))). lia.
     * unfold memory_cfg_next,order_pc in Hstep; rewrite Hpc,Hi in Hstep.
       setoid_rewrite(memory_store_registers _ _ _ _ _ _ Haccess Hstep); lia.
   + exact(proj1(proj1(proj1 Hbg))).
 - unfold memory_cfg_next,order_pc in Hstep; rewrite Hpc,Hi in Hstep; discriminate.
Qed.

Definition memory_potential terms offsets (s:memory_cfg_state) := order_potential terms offsets (fst s).
Definition memory_potential_row p sites terms offsets a :=
 (0<=?affine_lower terms(value_registers(order_value_core(fst a)))+
 potential_offset offsets(value_pc(order_value_core(fst a)))) &&
 match memory_affine_effects p terms a with
 |None=>false
 |Some effects=>forallb(fun e=>fst e+potential_offset offsets(snd e)+
 potential_charge sites(value_pc(order_value_core(fst a)))<=?
 potential_offset offsets(value_pc(order_value_core(fst a)))) effects end.
Theorem memory_potential_row_nonnegative p sites terms offsets a s :
 affine_valid terms=true -> memory_cfg_gamma a s ->
 memory_potential_row p sites terms offsets a=true -> 0<=memory_potential terms offsets s.
Proof.
 intros Hterms Hg Hrow; unfold memory_potential_row in Hrow; apply andb_true_iff in Hrow as [Hn _]; apply Z.leb_le in Hn.
 pose proof(affine_bounds _ _ _ Hterms (proj1(proj1 Hg))).
 unfold memory_potential,order_potential,affine_potential.
 rewrite(proj1(proj1(proj1 Hg))); lia.
Qed.
Theorem memory_potential_row_local p sites terms offsets a s t :
 affine_valid terms=true -> memory_cfg_admitted p a=true -> memory_cfg_gamma a s ->
 memory_potential_row p sites terms offsets a=true -> memory_cfg_next p s=Some t ->
 0<=potential_charge sites(order_pc(fst s)) /\
 memory_potential terms offsets t+potential_charge sites(order_pc(fst s))<=memory_potential terms offsets s.
Proof.
 intros Hvalid Had Hg Hrow Hstep; unfold memory_potential_row in Hrow; apply andb_true_iff in Hrow as [_ Hrow].
 destruct(memory_affine_effects p terms a) as [effects|] eqn:He; try discriminate.
 destruct(memory_affine_effects_sound _ _ _ _ _ _ Hvalid Had Hg He Hstep) as [d [n [Hin [Hd Hn]]]].
 apply forallb_forall with (x:=(d,n)) in Hrow; [|exact Hin]. apply Z.leb_le in Hrow; cbn [fst snd] in Hrow.
 unfold memory_potential,order_potential,affine_potential.
 change(loop_pc(order_core(fst t))=n) in Hn; rewrite Hn.
 unfold order_pc; rewrite(proj1(proj1(proj1 Hg))).
 unfold potential_charge in *; destruct(existsb(Z.eqb(value_pc(order_value_core(fst a))))sites); split; lia.
Qed.

From WcetProof Require Import Invariant PotentialCount.
Definition memory_potential_check p evidence sites terms offsets upper :=
 check_invariant(memory_cfg_ops p) tt evidence && affine_valid terms &&
 (affine_upper terms(value_registers(order_value_core(fst(memory_cfg_entry p))))+
 potential_offset offsets(value_pc(order_value_core(fst(memory_cfg_entry p))))<=?upper) &&
 forallb(fun i=>match bounded_annotation evidence i with
 |None=>false |Some a=>memory_cfg_admitted p a && memory_potential_row p sites terms offsets a end)
 (seq 0 (annotation_count evidence)).
Lemma memory_potential_checked_row p evidence sites terms offsets upper s :
 memory_potential_check p evidence sites terms offsets upper=true ->
 covered memory_cfg_gamma evidence s ->
 exists a,memory_cfg_gamma a s /\ memory_cfg_admitted p a=true /\ memory_potential_row p sites terms offsets a=true.
Proof.
 unfold memory_potential_check; rewrite !andb_true_iff.
 intros [[[Hv Hterms] Hu] Hrows] [i [a [Hget Hg]]].
 apply forallb_forall with (x:=i) in Hrows.
 - rewrite Hget in Hrows; apply andb_true_iff in Hrows as [Had Hr]; exists a; auto.
 - apply in_seq; split; [lia|eapply bounded_annotation_some;exact Hget].
Qed.
Theorem memory_checked_potential_prefix_bound p evidence sites terms offsets upper s t count length :
 memory_potential_check p evidence sites terms offsets upper=true -> memory_cfg_gamma(memory_cfg_entry p) s ->
 counted_path (fun s t=>memory_cfg_next p s=Some t)
 (fun s (_:memory_cfg_state)=>potential_charge sites(order_pc(fst s))) s t count length -> 0<=count<=upper.
Proof.
 intros Hcheck Hinitial Hpath.
 pose proof Hcheck as Hparts; unfold memory_potential_check in Hparts; rewrite !andb_true_iff in Hparts.
 destruct Hparts as [[[Hv Hterms] Hu] Hrows].
 eapply potential_prefix_bound with
 (invariant:=reachable(memory_cfg_initial p)(memory_cfg_step p) tt)
 (potential:=memory_potential terms offsets) (s:=s)(t:=t)(length:=length).
 - intros x y Hx Hstep; eapply reachable_step; eauto.
 - intros x y Hx Hstep.
   pose proof(memory_cfg_invariant_sound _ _ Hv _ Hx) as Hcover.
   destruct(memory_potential_checked_row _ _ _ _ _ _ _ Hcheck Hcover) as [a [Hg [Had Hr]]].
   eapply memory_potential_row_local; eauto.
 - intros x Hx.
   pose proof(memory_cfg_invariant_sound _ _ Hv _ Hx) as Hcover.
   destruct(memory_potential_checked_row _ _ _ _ _ _ _ Hcheck Hcover) as [a [Hg [Had Hr]]].
   eapply memory_potential_row_nonnegative; eauto.
 - apply reachable_initial; exact Hinitial.
 - apply Z.leb_le in Hu.
   pose proof(affine_bounds _ _ _ Hterms (proj1(proj1 Hinitial))).
   unfold memory_potential,order_potential,affine_potential; rewrite(proj1(proj1(proj1 Hinitial))); lia.
 - exact Hpath.
Qed.
