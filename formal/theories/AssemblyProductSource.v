(* SPDX-License-Identifier: BSD-3-Clause
   Source-facing symbolic product theorem for a precisely recognized loop. *)
From Stdlib Require Import List String ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyOrderSemantics
  AssemblyParse NumericInputWire AssemblySourceMeaning AssemblySourceCorrespondence
  AssemblyOrderSourceMeaning AssemblyOrderSource AssemblyOrderSourceCorrespondence AssemblyProductBridge PotentialCount.
Import ListNotations.
Open Scope Z_scope.
Definition product_code := [
  (0,OrderBase (LoopAdd R1 R2 0)); (4,OrderBase (LoopSub R1 R1 1));
  (8,OrderBase (LoopCompareZero R1)); (12,OrderBranch SignedGT 4);
  (16,OrderBase (LoopSub R0 R0 1)); (20,OrderBase (LoopCompareZero R0));
  (24,OrderBranch SignedGT 0)].
Lemma product_code_image pc : order_code_image product_code pc=product_program pc.
Proof. rewrite order_code_image_reference; reflexivity. Qed.
Theorem product_source_sound text : order_load_source text=Some product_code ->
  exists statements, assembly_parse_source text=NumericInputDecoded statements /\
    source_document_meaning text statements /\
    forall s, product_entry s ->
      (forall t count length, counted_path (order_source_step statements) product_charge s t count length ->
        0<=count<=product_outer s*product_limit s) /\
      (exists t count length, counted_path (order_source_step statements) product_charge s t count length /\
        order_pc t=28 /\ (~ exists u,order_source_step statements t u) /\ count=product_outer s*product_limit s) /\
      (forall run,run 0%nat=s -> ~ (forall n,order_source_step statements (run n) (run (S n)))) /\
      (forall t count length, counted_path (order_source_step statements) product_charge s t count length ->
        (~ exists u,order_source_step statements t u) -> order_pc t=28 /\ count=product_outer s*product_limit s).
Proof.
  intro Hload; destruct (order_source_load_sound _ _ Hload) as [statements [Hp [Hmeaning [Hnd Hlayout]]]].
  assert (Hsteps : forall x y,order_source_step statements x y <-> order_step product_program x y).
  { intros; pose proof (order_source_layout_step _ _ x y Hnd Hlayout) as H.
    unfold order_step,order_next in H |- *; now rewrite product_code_image in H. }
  assert (Hpaths : forall x y c l,counted_path (order_source_step statements) product_charge x y c l <->
    counted_path (order_step product_program) product_charge x y c l).
  { intros; split; intro H; induction H; [constructor| |constructor|];
    eapply CountedNext; [exact IHcounted_path|now apply Hsteps|exact IHcounted_path|now apply Hsteps]. }
  assert (Hdead : forall x,(~ exists y,order_source_step statements x y) <-> order_next product_program x=None).
  { intros; pose proof (order_source_layout_deadend _ _ x Hnd Hlayout) as H.
    unfold order_next in H |- *; now rewrite product_code_image in H. }
  exists statements; split; [exact Hp|]; split; [exact Hmeaning|]; intros s He; split.
  - intros t c l Hpath; apply Hpaths in Hpath; eapply product_prefix_bound; eauto.
  - split.
    + destruct (product_terminates _ He) as [t [c [l [Hpath [Hexit [Hnone Hcount]]]]]].
      exists t,c,l; split; [now apply Hpaths|]; split; [exact Hexit|]; split; [now apply Hdead|exact Hcount].
    + split.
      * intros run Hr Hrun; eapply (product_no_infinite _ _ He Hr); intro n; apply Hsteps; apply Hrun.
      * intros t c l Hpath Hnone; apply Hpaths in Hpath; apply Hdead in Hnone; eapply product_maximal_finite; eauto.
Qed.
Definition product_instruction_eq_dec (x y : order_instruction) : {x=y}+{x<>y}.
Proof. decide equality; try apply Z.eq_dec; decide equality; try apply Z.eq_dec; decide equality. Defined.
Definition product_pair_eq_dec (x y : Z*order_instruction) : {x=y}+{x<>y}.
Proof. decide equality; [apply product_instruction_eq_dec|apply Z.eq_dec]. Defined.
Definition product_source_admit text := match order_load_source text with
  | Some code => if list_eq_dec product_pair_eq_dec code product_code then true else false
  | None => false end.
Lemma product_source_admit_sound text : product_source_admit text=true -> order_load_source text=Some product_code.
Proof.
  unfold product_source_admit; destruct (order_load_source text) as [code|] eqn:E; [|discriminate].
  destruct (list_eq_dec product_pair_eq_dec code product_code); [now subst|discriminate].
Qed.
Definition product_input_check text nlo nhi mlo mhi bound :=
  product_source_admit text && (1<=?nlo) && (nlo<=?nhi) && (nhi<=?word_maximum) &&
  (1<=?mlo) && (mlo<=?mhi) && (mhi<=?word_maximum) && (nhi*mhi<=?bound).
Theorem product_input_check_sound text nlo nhi mlo mhi bound :
  product_input_check text nlo nhi mlo mhi bound=true ->
  order_load_source text=Some product_code /\
  forall s,order_pc s=0 -> nlo<=product_outer s<=nhi -> mlo<=product_limit s<=mhi ->
    product_entry s /\ product_outer s*product_limit s<=bound.
Proof.
  unfold product_input_check; rewrite !andb_true_iff.
  intros [[[[[[[Hp Hnl] Hnh] Hnw] Hml] Hmh] Hmw] Hb].
  apply Z.leb_le in Hnl,Hnh,Hnw,Hml,Hmh,Hmw,Hb.
  split; [now apply product_source_admit_sound|].
  intros s Hpc Hn Hm; split; [unfold product_entry; intuition lia|nia].
Qed.
Theorem product_checked_source_bound text nlo nhi mlo mhi bound :
  product_input_check text nlo nhi mlo mhi bound=true ->
  exists statements, assembly_parse_source text=NumericInputDecoded statements /\
    source_document_meaning text statements /\
    forall s,order_pc s=0 -> nlo<=product_outer s<=nhi -> mlo<=product_limit s<=mhi ->
      (forall t count length,counted_path (order_source_step statements) product_charge s t count length -> 0<=count<=bound) /\
      (exists t count length,counted_path (order_source_step statements) product_charge s t count length /\
        order_pc t=28 /\ (~ exists u,order_source_step statements t u) /\ count=product_outer s*product_limit s) /\
      (forall run,run 0%nat=s -> ~ (forall n,order_source_step statements (run n) (run (S n)))) /\
      (forall t count length,counted_path (order_source_step statements) product_charge s t count length ->
        (~ exists u,order_source_step statements t u) -> order_pc t=28 /\ count=product_outer s*product_limit s).
Proof.
  intro Hcheck; destruct (product_input_check_sound _ _ _ _ _ _ Hcheck) as [Hload Hentry].
  destruct (product_source_sound _ Hload) as [statements [Hp [Hmeaning Hsound]]].
  exists statements; split; [exact Hp|]; split; [exact Hmeaning|].
  intros s Hpc Hn Hm; destruct (Hentry _ Hpc Hn Hm) as [He Hb].
  destruct (Hsound _ He) as [Hprefix Hrest]; split; [|exact Hrest].
  intros t c l Hpath; specialize (Hprefix _ _ _ Hpath); lia.
Qed.
