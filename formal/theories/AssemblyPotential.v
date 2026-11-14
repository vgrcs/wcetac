(* SPDX-License-Identifier: BSD-3-Clause
   Legacy single-register APIs are coefficient-one affine checker wrappers.
   Exact update helpers remain available for compatibility and regression proofs. *)
From Stdlib Require Import List ZArith Bool Lia.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis PotentialCount AssemblyAffinePotential.
From WcetProof Require Export AssemblyPotentialBase.
Import ListNotations.
Open Scope Z_scope.
Definition potential_nonnegative r offsets a :=
  0 <=? interval_lower (register_read (value_registers a) r) + potential_offset offsets (value_pc a).
Definition potential_check_row program sites r offsets a :=
  potential_nonnegative r offsets a &&
  match program (value_pc a) with
  | None => true
  | Some instruction => match potential_effect a r instruction with
    | None => false
    | Some (delta,next) =>
      delta + potential_offset offsets next + potential_charge sites (value_pc a)
        <=? potential_offset offsets (value_pc a)
    end end.
Definition potential_check program exit initial rows sites r offsets upper :=
  affine_check program exit initial rows sites [(r,1)] offsets upper.
Lemma single_affine_potential r offsets s :
  affine_potential [(r,1)] offsets s = assembly_potential r offsets s.
Proof. unfold affine_potential,assembly_potential.
  change (1*register_read (loop_registers s) r+0+potential_offset offsets (loop_pc s) =
    register_read (loop_registers s) r+potential_offset offsets (loop_pc s)); ring. Qed.

Lemma potential_row_nonnegative r offsets a s : loop_regular r = true ->
  potential_nonnegative r offsets a = true -> value_gamma a s ->
  0 <= assembly_potential r offsets s.
Proof.
  intros Hr Hn [Hp [_ Hg]]; unfold loop_regular in Hr; apply Nat.ltb_lt in Hr.
  unfold potential_nonnegative in Hn; apply Z.leb_le in Hn.
  specialize (Hg _ Hr); unfold interval_gamma in Hg.
  unfold assembly_potential; rewrite Hp; unfold register_read in *; lia.
Qed.

Lemma potential_row_local program sites r offsets a s t :
  loop_regular r = true -> potential_check_row program sites r offsets a = true ->
  value_gamma a s -> loop_step program s t ->
  0 <= potential_increment sites s t /\
  assembly_potential r offsets t + potential_increment sites s t <= assembly_potential r offsets s.
Proof.
  intros Hr Hc Hg Hstep; unfold potential_check_row in Hc.
  apply andb_true_iff in Hc as [_ Hc].
  destruct (program (value_pc a)) as [ins|] eqn:Hi.
  - destruct (potential_effect a r ins) as [[delta next]|] eqn:He; [|discriminate].
    apply Z.leb_le in Hc.
    destruct (potential_effect_bound_sound _ _ _ _ _ _ _ _ Hg Hr Hi He Hstep) as [Hd Hp].
    destruct Hg as [Hpc _]; unfold assembly_potential, potential_increment.
    rewrite Hp, Hpc. unfold potential_charge in Hc.
    destruct (existsb (Z.eqb (value_pc a)) sites); split; lia.
  - destruct Hg as [Hp _]; unfold loop_step, loop_next in Hstep.
    rewrite Hp, Hi in Hstep; discriminate.
Qed.

Theorem potential_check_prefix_bound program exit initial rows sites r offsets upper s t count length :
  potential_check program exit initial rows sites r offsets upper = true ->
  value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  0 <= count <= upper.
Proof.
  unfold potential_check; apply affine_check_prefix_bound.
Qed.
