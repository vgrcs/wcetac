(* SPDX-License-Identifier: BSD-3-Clause
   Instruction-level refinement of the positive-input seven-instruction loop.
   Arithmetic is the existing Word32 semantics, not integer replacement. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyOrderSemantics PotentialCount NestedProduct.
Import ListNotations.
Open Scope Z_scope.
Definition product_program p :=
  if p =? 0 then Some (OrderBase (LoopAdd R1 R2 0)) else
  if p =? 4 then Some (OrderBase (LoopSub R1 R1 1)) else
  if p =? 8 then Some (OrderBase (LoopCompareZero R1)) else
  if p =? 12 then Some (OrderBranch SignedGT 4) else
  if p =? 16 then Some (OrderBase (LoopSub R0 R0 1)) else
  if p =? 20 then Some (OrderBase (LoopCompareZero R0)) else
  if p =? 24 then Some (OrderBranch SignedGT 0) else None.
Definition product_outer s := register_read (loop_registers (order_core s)) R0.
Definition product_inner s := register_read (loop_registers (order_core s)) R1.
Definition product_limit s := register_read (loop_registers (order_core s)) R2.
Definition product_body p := (p =? 4) || (p =? 8) || (p =? 12) || (p =? 16).
Definition product_project s := NestedState (product_outer s) (product_inner s)
  (product_limit s) (product_body (order_pc s)).
Definition product_charge s (_ : order_state) := if order_pc s =? 4 then 1 else 0.
Definition product_phase p := if p =? 8 then 2%nat else if p =? 20 then 2%nat else
  if p =? 12 then 1%nat else if p =? 24 then 1%nat else 0%nat.
Definition product_wf s :=
  let p := order_pc s in let n := product_outer s in
  let i := product_inner s in let m := product_limit s in
  0<=n<=word_maximum /\ 1<=m<=word_maximum /\
  ((p=0 /\ 1<=n) \/
   (p=4 /\ 1<=n /\ 1<=i<=m) \/
   (p=8 /\ 1<=n /\ 0<=i<m) \/
   (p=12 /\ 1<=n /\ 0<=i<m /\
     loop_zero (order_core s)=(i =? 0) /\ order_signed_less s=(i <? 0)) \/
   (p=16 /\ 1<=n /\ i=0) \/
   (p=20 /\ i=0) \/
   (p=24 /\ i=0 /\ loop_zero (order_core s)=(n =? 0) /\ order_signed_less s=(n <? 0)) \/
   (p=28 /\ n=0 /\ i=0)).
Lemma product_project_wf s : product_wf s -> nested_wf (product_project s).
Proof.
  unfold product_wf,product_project,nested_wf; cbn.
  intros [Hn [Hm Hcases]]; split; [lia|]; split; [lia|].
  repeat match type of Hcases with _ \/ _ => destruct Hcases as [Hcases|Hcases] end; destruct Hcases as [Hp H];
    rewrite Hp; cbn; intuition lia.
Qed.
Lemma product_wrap_reset m : 1<=m<=word_maximum -> word_wrap (m+0)=m.
Proof. intros H; rewrite Z.add_0_r; apply word_wrap_signed_identity; unfold word_minimum in *; lia. Qed.
Lemma product_wrap_decrement n : 1<=n<=word_maximum -> word_wrap (n-1)=n-1.
Proof. intros H; apply word_wrap_signed_identity; unfold word_minimum in *; lia. Qed.
Lemma product_step_refines s t : product_wf s -> order_step product_program s t ->
  product_wf t /\
  ((nested_step (product_project s) (product_project t) /\
    product_charge s t=nested_charge (product_project s) (product_project t)) \/
   (product_project s=product_project t /\ product_charge s t=0 /\
    (product_phase (order_pc t)<product_phase (order_pc s))%nat)).
Proof.
  destruct s as [[p regs zero] sl ul].
  unfold product_wf,product_outer,product_inner,product_limit,order_pc in *; cbn.
  intros [Hn [Hm Hcases]] Hstep.
  repeat match type of Hcases with _ \/ _ => destruct Hcases as [Hcases|Hcases] end; destruct Hcases as [Hp H]; subst p;
    unfold order_step,order_next,product_program,order_pc in Hstep; cbn in Hstep.
  all: try discriminate.
  - rewrite product_wrap_reset in Hstep by lia.
    inversion Hstep; subst t; clear Hstep.
    unfold product_project, product_outer, product_inner, product_limit, product_body, product_charge, product_phase, order_pc, register_read, register_write, register_key, canonical_register, nested_charge; cbn.
    split; [intuition lia|left; split; [constructor; lia|reflexivity]].
  - rewrite product_wrap_decrement in Hstep by lia.
    inversion Hstep; subst t; clear Hstep.
    unfold product_project, product_outer, product_inner, product_limit, product_body, product_charge, product_phase, order_pc, register_read, register_write, register_key, canonical_register, nested_charge; cbn.
    split; [intuition lia|left; split; [constructor; lia|]].
    assert ((0 <? regs 1%nat)=true) by (apply Z.ltb_lt; lia); now rewrite H0.
  - inversion Hstep; subst t; clear Hstep.
    unfold product_project, product_outer, product_inner, product_limit, product_body, product_charge, product_phase, order_pc, register_read, register_key, canonical_register; cbn.
    split; [intuition lia|right; repeat split; reflexivity || lia].
  - destruct H as [Hn' [Hi [Hz Hsl]]]; subst zero sl.
    assert ((regs 1%nat <? 0)=false) as El by (apply Z.ltb_ge; lia).
    rewrite El in Hstep; cbn in Hstep.
    destruct (regs 1%nat =? 0) eqn:Ez; cbn in Hstep;
      (apply Z.eqb_eq in Ez || apply Z.eqb_neq in Ez);
      inversion Hstep; subst t; clear Hstep;
      unfold product_project, product_outer, product_inner, product_limit, product_body, product_charge, product_phase, order_pc, register_read, register_key, canonical_register; cbn;
      (split; [intuition lia|right; repeat split; reflexivity || lia]).
  - rewrite product_wrap_decrement in Hstep by lia.
    inversion Hstep; subst t; clear Hstep.
    unfold product_project, product_outer, product_inner, product_limit, product_body, product_charge, product_phase, order_pc, register_read, register_write, register_key, canonical_register, nested_charge; cbn.
    destruct H as [Hpos Hi]; rewrite Hi.
    split; [intuition lia|left; split; [constructor|reflexivity]].
  - inversion Hstep; subst t; clear Hstep.
    unfold product_project, product_outer, product_inner, product_limit, product_body, product_charge, product_phase, order_pc, register_read, register_key, canonical_register; cbn.
    split; [intuition lia|right; repeat split; reflexivity || lia].
  - destruct H as [Hi [Hz Hsl]]; subst zero sl.
    assert ((regs 0%nat <? 0)=false) as El by (apply Z.ltb_ge; lia).
    rewrite El in Hstep; cbn in Hstep.
    destruct (regs 0%nat =? 0) eqn:Ez; cbn in Hstep;
      (apply Z.eqb_eq in Ez || apply Z.eqb_neq in Ez);
      inversion Hstep; subst t; clear Hstep;
      unfold product_project, product_outer, product_inner, product_limit, product_body, product_charge, product_phase, order_pc, register_read, register_key, canonical_register; cbn;
      (split; [intuition lia|right; repeat split; reflexivity || lia]).
Qed.
Definition product_entry s := order_pc s=0 /\
  1<=product_outer s<=word_maximum /\ 1<=product_limit s<=word_maximum.
Lemma product_entry_wf s : product_entry s -> product_wf s.
Proof. unfold product_entry,product_wf; intros [Hp [Hn Hm]]; repeat split; try lia; left; auto. Qed.
Lemma product_preservation : count_invariant_closed (order_step product_program) product_wf.
Proof. intros s t Hs Hstep; exact (proj1 (product_step_refines _ _ Hs Hstep)). Qed.
Lemma product_phase_bound p : (product_phase p<=2)%nat.
Proof. unfold product_phase; repeat destruct (_ =? _); lia. Qed.
Definition product_rank s := (3*nested_rank (product_project s)+product_phase (order_pc s))%nat.
Lemma product_rank_decreases s t : product_wf s -> order_step product_program s t ->
  (product_rank t<product_rank s)%nat.
Proof.
  intros Hs Hstep; destruct (product_step_refines _ _ Hs Hstep) as [Ht [[Hmodel Hcharge]|[Hsame [Hz Hphase]]]].
  - pose proof (nested_rank_decreases _ _ (product_project_wf _ Hs) Hmodel).
    pose proof (product_phase_bound (order_pc t)); unfold product_rank; lia.
  - unfold product_rank; rewrite Hsame; lia.
Qed.
Lemma product_terminal_iff s : product_wf s -> (order_pc s=28 <-> order_next product_program s=None).
Proof.
  destruct s as [[p regs zero] sl ul]; unfold product_wf,order_pc; cbn.
  intros [Hn [Hm Hcases]].
  repeat match type of Hcases with _ \/ _ => destruct Hcases as [Hcases|Hcases] end; destruct Hcases as [Hp H]; subst p;
    unfold order_next,order_pc,product_program; cbn; split; intros E; try discriminate; reflexivity.
Qed.
Lemma product_can_progress s : product_wf s -> order_pc s=28 \/ exists t,order_step product_program s t.
Proof.
  intro Hs; destruct (order_next product_program s) as [t|] eqn:E.
  - right; exists t; exact E.
  - left; apply (product_terminal_iff s Hs); exact E.
Qed.
Lemma product_exit_projection s : product_wf s -> order_pc s=28 -> nested_terminal (product_project s).
Proof.
  unfold product_wf; intros [Hn [Hm Hcases]] Hp.
  unfold product_project,nested_terminal; cbn; rewrite Hp; cbn; split; [reflexivity|].
  repeat match type of Hcases with _ \/ _ => destruct Hcases as [Hcases|Hcases] end; intuition lia.
Qed.
Theorem product_path_projection s t count length : product_wf s ->
  counted_path (order_step product_program) product_charge s t count length ->
  exists model_length, counted_path nested_step nested_charge
    (product_project s) (product_project t) count model_length.
Proof.
  intros Hwf Hpath; induction Hpath.
  - exists 0%nat; constructor.
  - destruct (IHHpath Hwf) as [model_length Hmodel].
    assert (Ht : product_wf t) by (eapply counted_path_invariant; [exact product_preservation|exact Hpath|exact Hwf]).
    destruct (product_step_refines _ _ Ht H) as [Hu [[Hstep Hcharge]|[Heq [Hz _]]]].
    + exists (S model_length); rewrite Hcharge; econstructor; eauto.
    + exists model_length; rewrite Hz,Z.add_0_r; rewrite <-Heq; exact Hmodel.
Qed.
Theorem product_prefix_bound s t count length : product_entry s ->
  counted_path (order_step product_program) product_charge s t count length ->
  0<=count<=product_outer s*product_limit s.
Proof.
  intros He Hpath.
  destruct (product_path_projection _ _ _ _ (product_entry_wf _ He) Hpath) as [ml Hmodel].
  destruct He as [Hp [Hn Hm]].
  unfold product_project at 1 in Hmodel; rewrite Hp in Hmodel; cbn in Hmodel.
  eapply nested_product_prefix; [lia|lia|exact Hmodel].
Qed.
Theorem product_terminates s : product_entry s -> exists t count length,
  counted_path (order_step product_program) product_charge s t count length /\
  order_pc t=28 /\ order_next product_program t=None /\ count=product_outer s*product_limit s.
Proof.
  intro He; pose proof (product_entry_wf _ He) as Hwf.
  destruct (ranked_terminal_path (order_step product_program) product_wf (fun s=>order_pc s=28)
    product_rank product_preservation product_rank_decreases product_can_progress product_charge s Hwf)
    as [t [count [length [Hpath Hexit]]]].
  assert (Ht : product_wf t) by (eapply counted_path_invariant; [exact product_preservation|exact Hpath|exact Hwf]).
  exists t,count,length; split; [exact Hpath|]; split; [exact Hexit|]; split.
  - apply (product_terminal_iff _ Ht); exact Hexit.
  - destruct (product_path_projection _ _ _ _ Hwf Hpath) as [ml Hmodel].
    pose proof (nested_path_accounting _ _ _ _ Hmodel).
    pose proof (product_exit_projection _ Ht Hexit) as [Hb Hzero].
    unfold nested_polynomial in H; rewrite Hb,Hzero in H.
    unfold product_project in H; cbn in H; destruct He as [Hp _]; rewrite Hp in H; cbn in H; lia.
Qed.
Theorem product_no_infinite s run : product_entry s -> run 0%nat=s ->
  ~ (forall n,order_step product_program (run n) (run (S n))).
Proof.
  intros He Hrun; eapply ranked_no_infinite with (invariant:=product_wf) (rank:=product_rank).
  - exact product_preservation.
  - exact product_rank_decreases.
  - rewrite Hrun; now apply product_entry_wf.
Qed.
Theorem product_maximal_finite s t count length : product_entry s ->
  counted_path (order_step product_program) product_charge s t count length ->
  order_next product_program t=None -> order_pc t=28 /\ count=product_outer s*product_limit s.
Proof.
  intros He Hpath Hnone; pose proof (product_entry_wf _ He) as Hwf.
  assert (Ht : product_wf t) by (eapply counted_path_invariant; [exact product_preservation|exact Hpath|exact Hwf]).
  assert (Hexit : order_pc t=28) by (apply (product_terminal_iff _ Ht); exact Hnone).
  split; [exact Hexit|].
  destruct (product_path_projection _ _ _ _ Hwf Hpath) as [ml Hmodel].
  pose proof (nested_path_accounting _ _ _ _ Hmodel).
  pose proof (product_exit_projection _ Ht Hexit) as [Hb Hzero].
  unfold nested_polynomial in H; rewrite Hb,Hzero in H.
  unfold product_project in H; cbn in H; destruct He as [Hp _]; rewrite Hp in H; cbn in H; lia.
Qed.
