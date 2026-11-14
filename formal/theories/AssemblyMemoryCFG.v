(* SPDX-License-Identifier: BSD-3-Clause
   Architectural CFG product: existing backward-calculated register/flag
   semantics plus finite word memory. No pipeline or traversal evidence. *)
From Stdlib Require Import List Bool Arith ZArith Lia.
From WcetProof Require Import WordMemory WordMemoryFinite AssemblyWordMemory
 AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics AssemblyOrderValues AssemblyOrderInvariant Invariant.
Import ListNotations.
Inductive memory_cfg_instruction := MemoryCfgOrder (instruction:order_instruction)
 | MemoryCfgAccess (instruction:word_memory_instruction).
Definition memory_cfg_annotation := (order_value*finite_word_memory)%type.
Definition memory_cfg_state := (order_state*concrete_word_memory)%type.
Record memory_cfg_problem := MemoryCfgProblem {
 memory_cfg_image:Z->option memory_cfg_instruction;
 memory_cfg_exit:Z; memory_cfg_size:nat; memory_cfg_address_budget:nat;
 memory_cfg_entry:memory_cfg_annotation }.
Definition memory_cfg_gamma (a:memory_cfg_annotation) (s:memory_cfg_state) :=
 order_gamma (fst a) (fst s) /\ finite_memory_gamma (snd a) (snd s).
Definition memory_cfg_included (a b:memory_cfg_annotation) :=
 order_included (fst a) (fst b) && finite_memory_includedb (snd a) (snd b).
Definition memory_cfg_admitted p (a:memory_cfg_annotation) := Nat.eqb (length(snd a)) (memory_cfg_size p).
Definition memory_cfg_next p (s:memory_cfg_state) : option memory_cfg_state :=
 match memory_cfg_image p (order_pc (fst s)) with
 | None=>None
 | Some(MemoryCfgOrder ins)=>option_map (fun next=>(next,snd s)) (order_next (fun _=>Some ins) (fst s))
 | Some(MemoryCfgAccess ins)=>word_memory_next (memory_cfg_size p) ins (fst s) (snd s) end.
Definition memory_cfg_outputs p (a:memory_cfg_annotation) : option (list memory_cfg_annotation) :=
 match memory_cfg_image p (value_pc (order_value_core (fst a))) with
 | None=>if Z.eqb (value_pc(order_value_core(fst a))) (memory_cfg_exit p) then Some [] else None
 | Some(MemoryCfgOrder ins)=>option_map (map (fun next=>(next,snd a))) (order_successors (fun _=>Some ins) (fst a))
 | Some(MemoryCfgAccess ins)=>option_map (fun next=>[next])
   (word_memory_value_next (memory_cfg_address_budget p) ins (fst a) (snd a)) end.
Lemma memory_cfg_included_sound a b : memory_cfg_included a b=true -> forall s,
 memory_cfg_gamma a s -> memory_cfg_gamma b s.
Proof.
 unfold memory_cfg_included,memory_cfg_gamma; rewrite andb_true_iff; intros [Ho Hm] s [Hg Hmem].
 split; [eapply order_included_sound|eapply finite_memory_includedb_sound]; eauto.
Qed.
Theorem memory_cfg_outputs_contains p a outputs s t :
 memory_cfg_admitted p a=true -> memory_cfg_outputs p a=Some outputs ->
 memory_cfg_gamma a s -> memory_cfg_next p s=Some t ->
 exists output,In output outputs /\ memory_cfg_gamma output t.
Proof.
 intros Had Ho [Hg Hmem] Hstep. pose proof (proj1(proj1 Hg)) as Hpc.
 unfold memory_cfg_outputs in Ho; unfold memory_cfg_next,order_pc in Hstep; rewrite Hpc in Hstep.
 destruct (memory_cfg_image p (value_pc(order_value_core(fst a)))) as [[ins|ins]|] eqn:Hi; [| |discriminate].
 - destruct (order_successors (fun _=>Some ins) (fst a)) as [values|] eqn:Hv; [|discriminate].
   destruct (order_next (fun _=>Some ins) (fst s)) as [next|] eqn:Hn; [|discriminate].
   inversion Ho; inversion Hstep; subst.
   destruct (order_successors_sound _ _ _ _ _ Hg Hv Hn) as [b [Hb Hbg]].
   exists (b,snd a); split; [apply in_map_iff; exists b; split; [reflexivity|exact Hb]|split;assumption].
 - destruct (word_memory_value_next (memory_cfg_address_budget p) ins (fst a) (snd a)) as [[next cells]|] eqn:Hv; [|discriminate].
   inversion Ho; subst outputs. unfold memory_cfg_admitted in Had; apply Nat.eqb_eq in Had.
   destruct (word_memory_value_next_sound _ _ _ _ _ _ _ _ Hv Hg Hmem) as [actual [mem [Hn Hgamma]]].
   rewrite Had in Hn; rewrite Hn in Hstep; inversion Hstep; subst.
   exists (next,cells); split; [left;reflexivity|exact Hgamma].
Qed.
Definition memory_cfg_ops p : invariant_interface unit memory_cfg_annotation :=
 {| initial_annotation:=fun _=>memory_cfg_entry p;
 annotation_admitted:=memory_cfg_admitted p;annotation_included:=memory_cfg_included;
 derived_successors:=fun _ a=>option_map (map (@Some memory_cfg_annotation)) (memory_cfg_outputs p a) |}.
Definition memory_cfg_initial p (_:unit) s := memory_cfg_gamma (memory_cfg_entry p) s.
Definition memory_cfg_step p (_:unit) s t := memory_cfg_next p s=Some t.
Lemma memory_cfg_derived_contains p a outputs s t :
 annotation_admitted (memory_cfg_ops p) a=true ->
 derived_successors (memory_cfg_ops p) tt a=Some outputs ->
 memory_cfg_gamma a s -> memory_cfg_step p tt s t ->
 exists output,In (Some output) outputs /\ memory_cfg_gamma output t.
Proof.
 cbn; destruct (memory_cfg_outputs p a) as [values|] eqn:Hv; [|discriminate].
 intros Ha Hout Hg Hstep; inversion Hout; subst outputs.
 destruct (memory_cfg_outputs_contains _ _ _ _ _ Ha Hv Hg Hstep) as [b [Hb Hbg]].
 exists b; split; [apply in_map;exact Hb|exact Hbg].
Qed.
Theorem memory_cfg_invariant_sound p evidence :
 check_invariant (memory_cfg_ops p) tt evidence=true -> forall s,
 reachable (memory_cfg_initial p) (memory_cfg_step p) tt s -> covered memory_cfg_gamma evidence s.
Proof.
 apply check_invariant_sound.
 - intros [] s H; exact H.
 - apply memory_cfg_included_sound.
 - intros [] a outputs s t; apply memory_cfg_derived_contains.
Qed.
Theorem memory_cfg_outputs_progress p a outputs s :
 memory_cfg_admitted p a=true -> memory_cfg_outputs p a=Some outputs -> memory_cfg_gamma a s ->
 (memory_cfg_image p (order_pc (fst s))=None /\ order_pc(fst s)=memory_cfg_exit p) \/
 exists t,memory_cfg_next p s=Some t.
Proof.
 intros Had Ho [Hg Hmem]. pose proof (proj1(proj1 Hg)) as Hpc.
 unfold memory_cfg_outputs in Ho.
 destruct (memory_cfg_image p (value_pc(order_value_core(fst a)))) as [[ins|ins]|] eqn:Hi.
 - destruct (order_successors (fun _=>Some ins) (fst a)) as [values|] eqn:Hv; [|discriminate].
   destruct (order_successors_progress _ _ _ _ Hg Hv) as [next Hnext]. right; exists (next,snd s).
   unfold memory_cfg_next,order_pc; rewrite Hpc,Hi,Hnext; reflexivity.
 - destruct (word_memory_value_next (memory_cfg_address_budget p) ins (fst a) (snd a)) as [[next cells]|] eqn:Hv; [|discriminate].
   unfold memory_cfg_admitted in Had; apply Nat.eqb_eq in Had.
   destruct (word_memory_value_next_sound _ _ _ _ _ _ _ _ Hv Hg Hmem) as [actual [mem [Hnext _]]].
   right; exists (actual,mem). unfold memory_cfg_next,order_pc; rewrite Hpc,Hi,<-Had; exact Hnext.
 - destruct (Z.eqb _ _) eqn:He; [|discriminate]. apply Z.eqb_eq in He.
   left; unfold order_pc; rewrite Hpc; auto.
Qed.
