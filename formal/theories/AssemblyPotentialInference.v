(* SPDX-License-Identifier: BSD-3-Clause
   Bounded proposal generation. Soundness comes only from potential_check;
   neither the search order nor offset relaxation is a trusted premise. *)
From Stdlib Require Import List ZArith Bool.
From WcetProof Require Import RegisterIdentity Word32 AssemblyValueSemantics
  AssemblyValues AssemblyValueAnalysis PotentialCount AssemblyPotential.
Import ListNotations.
Open Scope Z_scope.

Record potential_witness := PotentialWitness {
  witness_register : register_name;
  witness_offsets : list (Z * Z);
  witness_upper : Z
}.
Definition potential_witness_check program exit initial rows sites witness :=
  potential_check program exit initial rows sites (witness_register witness)
    (witness_offsets witness) (witness_upper witness).

Definition potential_raise offsets pc needed :=
  (pc, Z.max needed (potential_offset offsets pc)) ::
    filter (fun pair => negb (fst pair =? pc)) offsets.
Definition potential_seed r rows :=
  fold_left (fun offsets a =>
    let pc := value_pc a in
    let lower := - interval_lower (register_read (value_registers a) r) in
    if existsb (fun pair => fst pair =? pc) offsets then potential_raise offsets pc lower
    else (pc,lower)::offsets) rows [].
Definition potential_relax_row program sites r offsets a :=
  let offsets' := potential_raise offsets (value_pc a)
      (- interval_lower (register_read (value_registers a) r)) in
  match program (value_pc a) with
  | None => offsets'
  | Some instruction => match potential_effect a r instruction with
    | None => offsets'
    | Some (delta,next) => potential_raise offsets' (value_pc a)
        (potential_offset offsets' next + delta + potential_charge sites (value_pc a))
    end end.
Fixpoint potential_relax fuel program sites r rows offsets :=
  match fuel with
  | O => offsets
  | S remaining => potential_relax remaining program sites r rows
      (fold_left (potential_relax_row program sites r) rows offsets)
  end.
Definition potential_candidate fuel program sites r initial rows :=
  let offsets := potential_relax fuel program sites r rows (potential_seed r rows) in
  PotentialWitness r offsets
    (Z.max 0 (interval_upper (register_read (value_registers initial) r) +
       potential_offset offsets (value_pc initial))).
Definition potential_registers := [R0;R1;R2;R3;R4;R5;R6;R7;R8;R9;R10;R11;R12;R13;R14].
Fixpoint potential_try registers fuel program exit initial rows sites :=
  match registers with
  | [] => None
  | r::rest =>
      let candidate := potential_candidate fuel program sites r initial rows in
      if potential_witness_check program exit initial rows sites candidate then Some candidate
      else potential_try rest fuel program exit initial rows sites
  end.
Definition potential_infer fuel program exit initial rows sites :=
  potential_try potential_registers fuel program exit initial rows sites.

Theorem potential_try_checked registers fuel program exit initial rows sites witness :
  potential_try registers fuel program exit initial rows sites = Some witness ->
  potential_witness_check program exit initial rows sites witness = true.
Proof.
  induction registers as [|r rest IH]; cbn; [discriminate|].
  destruct (potential_witness_check program exit initial rows sites
    (potential_candidate fuel program sites r initial rows)) eqn:E.
  - intro H; inversion H; subst; exact E.
  - exact IH.
Qed.

Theorem potential_infer_bound fuel program exit initial rows sites witness s t count length :
  potential_infer fuel program exit initial rows sites = Some witness ->
  value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  0 <= count <= witness_upper witness.
Proof.
  intro H; apply potential_try_checked in H.
  eapply potential_check_prefix_bound; exact H.
Qed.

(* Convenience composition; the two budgets and the two evidence layers stay
   distinct. The checker above can also validate independently supplied rows. *)
Definition assembly_count_analyze value_fuel potential_fuel program exit initial sites :=
  match value_analyze value_fuel true program exit initial with
  | None => None
  | Some rows => option_map (fun witness => (rows,witness))
      (potential_infer potential_fuel program exit initial rows sites)
  end.
Theorem assembly_count_analyze_bound value_fuel potential_fuel program exit initial sites
    rows witness s t count length :
  assembly_count_analyze value_fuel potential_fuel program exit initial sites = Some (rows,witness) ->
  value_gamma initial s ->
  counted_path (loop_step program) (potential_increment sites) s t count length ->
  0 <= count <= witness_upper witness.
Proof.
  unfold assembly_count_analyze.
  destruct (value_analyze value_fuel true program exit initial) as [invariants|]; [|discriminate].
  destruct (potential_infer potential_fuel program exit initial invariants sites) as [candidate|] eqn:H;
    [|discriminate].
  intro E; inversion E; subst; eapply potential_infer_bound; exact H.
Qed.
