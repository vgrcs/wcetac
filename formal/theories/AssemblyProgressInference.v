(* SPDX-License-Identifier: BSD-3-Clause
   Bounded rank proposal generation, separate from count/potential inference.
   No convergence or producer correctness premise is used by the checker. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis PotentialCount AssemblyPotential
  AssemblyPotentialInference AssemblyProgress.
Import ListNotations.
Open Scope Z_scope.

Definition progress_relax_row program sites ranks a :=
  if existsb (Z.eqb (value_pc a)) sites then ranks else
  match value_successors program a with
  | None => ranks
  | Some outputs => fold_left (fun acc b => potential_raise acc (value_pc a)
      (1 + potential_offset acc (value_pc b))) outputs ranks
  end.
Fixpoint progress_relax fuel program sites rows ranks :=
  match fuel with
  | O => ranks
  | S remaining => progress_relax remaining program sites rows
      (fold_left (progress_relax_row program sites) rows ranks)
  end.
Definition progress_infer fuel program exit rows sites :=
  let ranks := progress_relax fuel program sites rows [] in
  let cap := fold_left (fun bound a => Z.max bound (potential_offset ranks (value_pc a))) rows 0 in
  if progress_check program exit rows sites ranks cap then Some (ranks,cap) else None.
Theorem progress_infer_checked fuel program exit rows sites ranks cap :
  progress_infer fuel program exit rows sites = Some (ranks,cap) ->
  progress_check program exit rows sites ranks cap = true.
Proof.
  unfold progress_infer.
  destruct (progress_check program exit rows sites
    (progress_relax fuel program sites rows [])
    (fold_left (fun bound a => Z.max bound (potential_offset
      (progress_relax fuel program sites rows []) (value_pc a))) rows 0)) eqn:E; [|discriminate].
  intro H; inversion H; subst; exact E.
Qed.

Record assembly_total_evidence := AssemblyTotalEvidence {
  total_value_rows : list value_state;
  total_count_witness : potential_witness;
  total_progress_ranks : list (Z * Z);
  total_progress_cap : Z
}.
Definition assembly_total_evidence_check program exit initial sites evidence :=
  let witness := total_count_witness evidence in
  assembly_total_check program exit initial (total_value_rows evidence) sites
    (witness_register witness) (witness_offsets witness) (witness_upper witness)
    (total_progress_ranks evidence) (total_progress_cap evidence).
Definition assembly_total_analyze value_fuel potential_fuel progress_fuel program exit initial sites :=
  match assembly_count_analyze value_fuel potential_fuel program exit initial sites with
  | None => None
  | Some (rows,witness) => match progress_infer progress_fuel program exit rows sites with
    | None => None
    | Some (ranks,cap) =>
      let evidence := AssemblyTotalEvidence rows witness ranks cap in
      if assembly_total_evidence_check program exit initial sites evidence then Some evidence else None
    end end.
Theorem assembly_total_analyze_checked value_fuel potential_fuel progress_fuel program exit initial sites evidence :
  assembly_total_analyze value_fuel potential_fuel progress_fuel program exit initial sites = Some evidence ->
  assembly_total_evidence_check program exit initial sites evidence = true.
Proof.
  unfold assembly_total_analyze.
  destruct (assembly_count_analyze value_fuel potential_fuel program exit initial sites) as [[rows witness]|];
    [|discriminate].
  destruct (progress_infer progress_fuel program exit rows sites) as [[ranks cap]|]; [|discriminate].
  destruct (assembly_total_evidence_check program exit initial sites
    (AssemblyTotalEvidence rows witness ranks cap)) eqn:E; [|discriminate].
  intro H; inversion H; subst; exact E.
Qed.
Theorem assembly_total_analyze_terminates value_fuel potential_fuel progress_fuel program exit initial sites evidence s :
  assembly_total_analyze value_fuel potential_fuel progress_fuel program exit initial sites = Some evidence ->
  value_gamma initial s -> exists t count length,
    counted_path (loop_step program) (potential_increment sites) s t count length /\
    loop_pc t=exit /\ loop_next program t=None /\
    0 <= count <= witness_upper (total_count_witness evidence).
Proof.
  intro H; apply assembly_total_analyze_checked in H; eapply assembly_total_terminates; exact H.
Qed.

Theorem assembly_total_analyze_no_infinite value_fuel potential_fuel progress_fuel program exit initial sites evidence run :
  assembly_total_analyze value_fuel potential_fuel progress_fuel program exit initial sites = Some evidence ->
  value_gamma initial (run 0%nat) ->
  ~ (forall n, loop_step program (run n) (run (S n))).
Proof.
  intro H; apply assembly_total_analyze_checked in H; eapply assembly_total_no_infinite; exact H.
Qed.

Theorem assembly_total_analyze_maximal_finite value_fuel potential_fuel progress_fuel program exit initial sites
    evidence s t count length :
  assembly_total_analyze value_fuel potential_fuel progress_fuel program exit initial sites = Some evidence ->
  value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  loop_next program t = None ->
  loop_pc t = exit /\ 0 <= count <= witness_upper (total_count_witness evidence).
Proof.
  intro H; apply assembly_total_analyze_checked in H; eapply assembly_total_maximal_finite; exact H.
Qed.
