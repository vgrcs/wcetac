(* SPDX-License-Identifier: BSD-3-Clause
   Location-dependent affine forms. Reuse existing Word32 instruction effects;
   account for coefficient changes in the computed successor environment. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import AssemblyValueSemantics AssemblyValues AssemblyOrderSemantics
  AssemblyOrderValues AssemblyOrderInvariant AssemblyAffineForm AssemblyAffinePotential AssemblyOrderPotential.
Import ListNotations.
Open Scope Z_scope.
Definition location_forms := list (Z * affine_terms).
Fixpoint location_terms (forms : location_forms) pc := match forms with
  | [] => [] | (p,terms)::rest => if Z.eqb pc p then affine_normalize terms else location_terms rest pc end.
Definition affine_delta after before := affine_normalize (after ++ map (fun rc => (fst rc,-snd rc)) before).
Lemma affine_eval_append a b regs : affine_eval (a++b) regs=affine_eval a regs+affine_eval b regs.
Proof. induction a as [|[r c] a IH]; cbn; [lia|rewrite IH; lia]. Qed.
Lemma affine_eval_neg a regs : affine_eval (map (fun rc => (fst rc,-snd rc)) a) regs= -affine_eval a regs.
Proof. induction a as [|[r c] a IH]; cbn; [lia|rewrite IH; ring]. Qed.
Lemma affine_delta_eval a b regs : affine_eval (affine_delta a b) regs=affine_eval a regs-affine_eval b regs.
Proof. unfold affine_delta; rewrite affine_normalize_eval,affine_eval_append,affine_eval_neg; lia. Qed.
Definition location_effects forms a ins :=
  let before := location_terms forms (value_pc (order_value_core a)) in
  match order_effects before a ins, order_successors (fun _ => Some ins) a with
  | Some effects,Some outputs =>
    if forallb (fun b => affine_valid (affine_delta
      (location_terms forms (value_pc (order_value_core b))) before)) outputs then
      Some (flat_map (fun e => map (fun b =>
        (fst e + affine_upper (affine_delta (location_terms forms (value_pc (order_value_core b))) before)
           (value_registers (order_value_core b)),snd e))
        (filter (fun b => Z.eqb (value_pc (order_value_core b)) (snd e)) outputs)) effects)
    else None
  | _,_ => None end.
Lemma location_effects_sound program forms a s t ins effects :
  order_gamma a s -> program (value_pc (order_value_core a))=Some ins ->
  location_effects forms a ins=Some effects -> order_step program s t ->
  exists delta next, In (delta,next) effects /\
    affine_eval (location_terms forms (order_pc t)) (loop_registers (order_core t)) <=
      affine_eval (location_terms forms (order_pc s)) (loop_registers (order_core s))+delta /\ order_pc t=next.
Proof.
  intros Hg Hi He Hstep.
  assert (Hs : order_step (fun _ => Some ins) s t).
  { unfold order_step,order_next,order_pc in *.
    rewrite (proj1 (proj1 Hg)),Hi in Hstep; rewrite (proj1 (proj1 Hg)); exact Hstep. }
  unfold location_effects in He.
  destruct (order_effects (location_terms forms (value_pc (order_value_core a))) a ins) as [es|] eqn:E; [|discriminate].
  destruct (order_successors (fun _ => Some ins) a) as [bs|] eqn:F; [|discriminate].
  destruct (forallb _ bs) eqn:V; [|discriminate]. inversion He; subst effects.
  destruct (order_effects_sound _ _ _ _ _ _ _ Hg Hi E Hstep) as [d [n [Hin [Hd Hn]]]].
  destruct (order_successors_sound _ _ _ _ _ Hg F Hs) as [b [Hb Hbg]].
  pose proof (proj1 (proj1 Hbg)) as Hpc.
  change (order_pc t=value_pc (order_value_core b)) in Hpc.
  apply forallb_forall with (x:=b) in V; [|exact Hb].
  pose proof (affine_bounds _ _ _ V (proj1 Hbg)) as Hbounds.
  rewrite affine_delta_eval in Hbounds.
  exists (d+affine_upper (affine_delta (location_terms forms (value_pc (order_value_core b)))
    (location_terms forms (value_pc (order_value_core a)))) (value_registers (order_value_core b))),n.
  split.
  - apply in_flat_map; exists (d,n); split; [exact Hin|].
    apply in_map_iff; exists b; split; [reflexivity|]. apply filter_In; split; [exact Hb|].
    apply Z.eqb_eq; cbn; lia.
  - split; [|exact Hn].
    rewrite Hpc; unfold order_pc; rewrite (proj1 (proj1 Hg)); lia.
Qed.
Definition location_valid (forms : location_forms) := forallb (fun p => affine_valid (snd p)) forms.
Lemma location_valid_terms forms pc : location_valid forms=true -> affine_valid (location_terms forms pc)=true.
Proof.
  induction forms as [|[p terms] rest IH]; cbn; [auto|].
  unfold location_valid in *; cbn; rewrite andb_true_iff; intros [Ht Hr].
  destruct (pc =? p); [apply affine_normalize_valid|apply IH]; assumption.
Qed.
