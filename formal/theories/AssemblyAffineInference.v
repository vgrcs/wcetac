(* SPDX-License-Identifier: BSD-3-Clause
   Untrusted bounded proposals: signed/scaled singles followed by register pairs.
   Candidate, value, offset and progress budgets are independent. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics AssemblyValues
  AssemblyValueAnalysis AssemblyValueThresholds PotentialCount AssemblyPotential AssemblyPotentialInference
  AssemblyProgressInference AssemblyAffineForm AssemblyAffinePotential AssemblyAffineProgress.
Import ListNotations.
Open Scope Z_scope.
Definition affine_seed terms rows :=
  fold_left (fun offsets a =>
    let pc := value_pc a in let lower := - affine_lower terms (value_registers a) in
    if existsb (fun pair => fst pair =? pc) offsets then potential_raise offsets pc lower
    else (pc,lower)::offsets) rows [].
Definition affine_relax_row program sites terms offsets a :=
  let offsets' := potential_raise offsets (value_pc a) (-affine_lower terms (value_registers a)) in
  match program (value_pc a) with
  | None => offsets'
  | Some instruction => match affine_effect terms a instruction with
    | None => offsets'
    | Some (delta,next) => potential_raise offsets' (value_pc a)
        (potential_offset offsets' next+delta+potential_charge sites (value_pc a))
    end end.
Fixpoint affine_relax fuel program sites terms rows offsets :=
  match fuel with O => offsets | S fuel' => affine_relax fuel' program sites terms rows
    (fold_left (affine_relax_row program sites terms) rows offsets) end.
Definition affine_candidate fuel program sites raw initial rows :=
  let terms := affine_normalize raw in
  let offsets := affine_relax fuel program sites terms rows (affine_seed terms rows) in
  AffineWitness terms offsets (Z.max 0
    (affine_upper terms (value_registers initial)+potential_offset offsets (value_pc initial))).
Definition affine_coefficients := [1;-1;2;-2].
Fixpoint affine_pairs registers : list affine_terms :=
  match registers with
  | [] => []
  | r::rest => flat_map (fun s => flat_map (fun c =>
        map (fun d => [(r,c);(s,d)]) affine_coefficients) affine_coefficients) rest
      ++ affine_pairs rest
  end.
Definition affine_candidates := map (fun r => [(r,1)]) potential_registers ++
  flat_map (fun c => map (fun r => [(r,c)]) potential_registers) [-1;2;-2] ++
  affine_pairs potential_registers.
Definition affine_default_budget := 256%nat.
Fixpoint affine_try budget candidates fuel program exit initial rows sites :=
  match budget,candidates with
  | S remaining,terms::rest =>
      let witness := affine_candidate fuel program sites terms initial rows in
      if affine_witness_check program exit initial rows sites witness then Some witness
      else affine_try remaining rest fuel program exit initial rows sites
  | _,_ => None end.
Definition affine_infer budget fuel program exit initial rows sites :=
  affine_try budget affine_candidates fuel program exit initial rows sites.
Theorem affine_try_checked budget candidates fuel program exit initial rows sites witness :
  affine_try budget candidates fuel program exit initial rows sites=Some witness ->
  affine_witness_check program exit initial rows sites witness=true.
Proof.
  revert candidates; induction budget as [|budget IH]; intros [|terms rest]; cbn; try discriminate.
  destruct (affine_witness_check program exit initial rows sites
    (affine_candidate fuel program sites terms initial rows)) eqn:E.
  - intro H; inversion H; subst; exact E.
  - apply IH.
Qed.
Theorem affine_infer_bound budget fuel program exit initial rows sites witness s t count length :
  affine_infer budget fuel program exit initial rows sites=Some witness -> value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  0 <= count <= affine_witness_upper witness.
Proof. intro H; apply affine_try_checked in H; eapply affine_check_prefix_bound; exact H. Qed.
Definition affine_count_analyze vf budget pf program exit initial sites :=
  match value_analyze vf true program exit initial with
  | None => None
  | Some rows => option_map (fun w => (rows,w)) (affine_infer budget pf program exit initial rows sites) end.
Definition affine_total_analyze vf budget pf rf program exit initial sites :=
  match affine_count_analyze vf budget pf program exit initial sites with
  | Some (rows,w) => match progress_infer rf program exit rows sites with
    | Some (ranks,cap) => let e := AffineTotalEvidence rows w ranks cap in
        if affine_total_evidence_check program exit initial sites e then Some e else None
    | None => None end
  | None => None end.
Theorem affine_total_analyze_checked vf budget pf rf program exit initial sites evidence :
  affine_total_analyze vf budget pf rf program exit initial sites=Some evidence ->
  affine_total_evidence_check program exit initial sites evidence=true.
Proof.
  unfold affine_total_analyze.
  destruct (affine_count_analyze vf budget pf program exit initial sites) as [[rows w]|]; [|discriminate].
  destruct (progress_infer rf program exit rows sites) as [[ranks cap]|]; [|discriminate].
  destruct (affine_total_evidence_check program exit initial sites (AffineTotalEvidence rows w ranks cap)) eqn:E;
    [|discriminate]. intro H; inversion H; subst; exact E.
Qed.

(* The source frontend supplies finite comparison thresholds. Count and progress
   inference still consume only the separately checked value rows. *)
Definition affine_count_analyze_thresholds vf thresholds budget pf program exit initial sites :=
  match value_analyze_thresholds vf thresholds program exit initial with
  | None => None
  | Some rows => option_map (fun w => (rows,w)) (affine_infer budget pf program exit initial rows sites) end.
Definition affine_total_analyze_thresholds vf thresholds budget pf rf program exit initial sites :=
  match affine_count_analyze_thresholds vf thresholds budget pf program exit initial sites with
  | Some (rows,w) => match progress_infer rf program exit rows sites with
    | Some (ranks,cap) => let e := AffineTotalEvidence rows w ranks cap in
        if affine_total_evidence_check program exit initial sites e then Some e else None
    | None => None end
  | None => None end.
Theorem affine_total_analyze_thresholds_checked vf thresholds budget pf rf program exit initial sites evidence :
  affine_total_analyze_thresholds vf thresholds budget pf rf program exit initial sites=Some evidence ->
  affine_total_evidence_check program exit initial sites evidence=true.
Proof.
  unfold affine_total_analyze_thresholds.
  destruct (affine_count_analyze_thresholds vf thresholds budget pf program exit initial sites) as [[rows w]|]; [|discriminate].
  destruct (progress_infer rf program exit rows sites) as [[ranks cap]|]; [|discriminate].
  destruct (affine_total_evidence_check program exit initial sites (AffineTotalEvidence rows w ranks cap)) eqn:E;
    [|discriminate]. intro H; inversion H; subst; exact E.
Qed.
