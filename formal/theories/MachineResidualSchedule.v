(* SPDX-License-Identifier: BSD-3-Clause
   Residual logical scheduling from an explicit current phase inventory.
   This projection has no architectural values, LR clock or fabricated past
   issue/decode times. A source/cache classifier supplies the current offered
   fetch before capacity is tested. Its mask interpretation and correspondence
   to actual machine preparation are separate theorems. *)
From Stdlib Require Import List Bool Arith Lia Sorting.Permutation.
From WcetProof Require Import MachineRoundCore MachineResidualSeed.
Import ListNotations.
Local Open Scope nat_scope.

Record machine_residual_state := MachineResidualState {
  residual_live : list machine_residual_seed_entry;
  residual_next_issue : nat
}.
Definition machine_residual_view core :=
  MachineResidualState (machine_residual_seed core) (round_core_next_issue core).

Fixpoint residual_oldest_di (live : list machine_residual_seed_entry) : option nat :=
  match live with
  | [] => None
  | (serial,phase)::rest =>
      let later := residual_oldest_di rest in
      match phase with
      | RoundDI => match later with
        | None => Some serial
        | Some older => if serial <=? older then Some serial else later end
      | _ => later end end.
Definition residual_reservations (resources : nat -> list nat) live :=
  flat_map (fun entry => match snd entry with
    | RoundEX | RoundMEM => resources (fst entry) | _ => [] end) live.
Definition residual_dependencies_clear resources live serial :=
  forallb (fun key => negb (existsb (Nat.eqb key) (residual_reservations resources live)))
    (resources serial).
Definition residual_decoding resources live :=
  match residual_oldest_di live with
  | None => None
  | Some serial => if residual_dependencies_clear resources live serial then Some serial else None end.
Definition residual_chosen selected serial := match selected with
  | Some chosen => Nat.eqb chosen serial | None => false end.
Definition residual_advance selected (entry : machine_residual_seed_entry) : list machine_residual_seed_entry :=
  let '(serial,phase) := entry in match phase with
  | RoundMissFI => [(serial,RoundDI)]
  | RoundDI => [(serial,if residual_chosen selected serial then RoundEX else RoundDI)]
  | RoundEX => [(serial,RoundMEM)]
  | RoundMEM => [] end.
Definition residual_retiring (live : list machine_residual_seed_entry) : list nat :=
  flat_map (fun entry => match snd entry with RoundMEM => [fst entry] | _ => [] end) live.
Definition residual_fresh (offered : option bool) (live : list machine_residual_seed_entry) (next : nat) : list machine_residual_seed_entry :=
  if length live <? 3 then match offered with
    | Some extra => [(next,if extra then RoundMissFI else RoundDI)] | None => [] end
  else [].
Definition residual_issuing (offered : option bool) (live : list machine_residual_seed_entry) (next : nat) :=
  if length live <? 3 then match offered with Some _ => Some next | None => None end else None.
Record machine_residual_prepared := MachineResidualPrepared {
  residual_after : machine_residual_state;
  residual_issue : option nat;
  residual_decode : option nat;
  residual_retires : list nat
}.
Definition machine_residual_step resources offered state :=
  let live := residual_live state in
  let next := residual_next_issue state in
  let selected := residual_decoding resources live in
  let issue := residual_issuing offered live next in
  MachineResidualPrepared
    (MachineResidualState
      (flat_map (residual_advance selected) live ++ residual_fresh offered live next)
      (match issue with Some _ => S next | None => next end))
    issue selected (residual_retiring live).

Inductive machine_residual_run resources : machine_residual_state ->
    list (option bool) -> list machine_residual_prepared -> machine_residual_state -> Prop :=
| machine_residual_run_nil state : machine_residual_run resources state [] [] state
| machine_residual_run_cons state offered rest steps final :
    machine_residual_run resources (residual_after (machine_residual_step resources offered state)) rest steps final ->
    machine_residual_run resources state (offered::rest)
      (machine_residual_step resources offered state::steps) final.

Lemma residual_oldest_di_none live :
  residual_oldest_di live = None <-> forall serial, ~ In (serial,RoundDI) live.
Proof.
  induction live as [|[serial phase] rest IH]; simpl.
  - split; [intros _ serial H; exact H|reflexivity].
  - destruct phase; simpl; try (rewrite IH; split; intros H candidate;
      specialize (H candidate); simpl in *; intuition congruence).
    destruct (residual_oldest_di rest) as [older|] eqn:Hrest; simpl;
      try destruct (serial <=? older); split; try discriminate;
      intros H; exfalso; apply (H serial); now left.
Qed.
Lemma residual_oldest_di_some live selected :
  residual_oldest_di live = Some selected ->
  In (selected,RoundDI) live /\ forall other, In (other,RoundDI) live -> selected <= other.
Proof.
  revert selected; induction live as [|[serial phase] rest IH]; intros selected H; [discriminate|].
  cbn [residual_oldest_di] in H. destruct phase;
    try (destruct (IH _ H) as [Hin Hmin]; split; [now right|];
      intros other [Heq|Hin']; [discriminate|now apply Hmin]).
  destruct (residual_oldest_di rest) as [older|] eqn:Hrest.
  - destruct (IH _ eq_refl) as [Hin Hmin]. destruct (serial <=? older) eqn:Hle;
      inversion H; subst selected.
    + split; [now left|]. intros other [Heq|Hin']; [inversion Heq; lia|].
      apply Nat.leb_le in Hle. specialize (Hmin _ Hin'); lia.
    + split; [now right|]. intros other [Heq|Hin']; [inversion Heq; apply Nat.leb_gt in Hle; lia|now apply Hmin].
  - inversion H; subst selected. split; [now left|]. intros other [Heq|Hin']; [inversion Heq; lia|].
    exfalso; exact ((proj1 (residual_oldest_di_none rest)) Hrest other Hin').
Qed.
Theorem residual_oldest_di_permutation first second :
  Permutation first second -> residual_oldest_di first = residual_oldest_di second.
Proof.
  intros Hperm.
  destruct (residual_oldest_di first) as [a|] eqn:Ha;
    destruct (residual_oldest_di second) as [b|] eqn:Hb; [| | |reflexivity].
  - destruct (residual_oldest_di_some _ _ Ha) as [Hina Hmina].
    destruct (residual_oldest_di_some _ _ Hb) as [Hinb Hminb].
    assert (Hab : a <= b) by (apply Hmina; eapply Permutation_in; [symmetry; exact Hperm|exact Hinb]).
    assert (Hba : b <= a) by (apply Hminb; eapply Permutation_in; eauto). f_equal; lia.
  - destruct (residual_oldest_di_some _ _ Ha) as [Hina _].
    pose proof ((proj1 (residual_oldest_di_none second)) Hb) as Hnone. exfalso; apply (Hnone a); eapply Permutation_in; eauto.
  - destruct (residual_oldest_di_some _ _ Hb) as [Hinb _].
    pose proof ((proj1 (residual_oldest_di_none first)) Ha) as Hnone. exfalso; apply (Hnone b); eapply Permutation_in; [symmetry; exact Hperm|exact Hinb].
Qed.
Theorem machine_residual_view_service_independent core service :
  machine_residual_view (machine_round_set_service core service) = machine_residual_view core.
Proof. reflexivity. Qed.
Theorem machine_residual_run_lengths resources initial inputs observations final :
  machine_residual_run resources initial inputs observations final -> length inputs = length observations.
Proof. intro H; induction H; simpl; congruence. Qed.
Print Assumptions residual_oldest_di_permutation.
Print Assumptions machine_residual_run_lengths.

Lemma residual_existsb_permutation {A : Type} (test : A -> bool) first second :
  Permutation first second -> existsb test first = existsb test second.
Proof.
  intros Hperm. apply Bool.eq_true_iff_eq; rewrite !existsb_exists. split.
  - intros [x [Hin Htest]]. exists x; split; [eapply Permutation_in; eauto|exact Htest].
  - intros [x [Hin Htest]]. exists x; split; [eapply Permutation_in; [symmetry; exact Hperm|exact Hin]|exact Htest].
Qed.
Theorem residual_reservations_permutation resources first second :
  Permutation first second ->
  Permutation (residual_reservations resources first) (residual_reservations resources second).
Proof. unfold residual_reservations. apply Permutation_flat_map. Qed.
Theorem residual_dependencies_permutation resources first second serial :
  Permutation first second ->
  residual_dependencies_clear resources first serial = residual_dependencies_clear resources second serial.
Proof.
  intro Hperm. unfold residual_dependencies_clear.
  assert (Hreserved := residual_reservations_permutation resources _ _ Hperm).
  generalize (resources serial); intro keys; induction keys as [|key keys IH]; simpl; [reflexivity|].
  rewrite (residual_existsb_permutation (Nat.eqb key) _ _ Hreserved),IH; reflexivity.
Qed.
Theorem residual_decoding_permutation resources first second :
  Permutation first second -> residual_decoding resources first = residual_decoding resources second.
Proof.
  intro Hperm; unfold residual_decoding. rewrite (residual_oldest_di_permutation _ _ Hperm).
  destruct (residual_oldest_di second); [rewrite (residual_dependencies_permutation _ _ _ _ Hperm)|]; reflexivity.
Qed.
Definition machine_residual_equivalent first second :=
  residual_next_issue first = residual_next_issue second /\
  Permutation (residual_live first) (residual_live second).
Definition machine_residual_prepared_equivalent first second :=
  machine_residual_equivalent (residual_after first) (residual_after second) /\
  residual_issue first = residual_issue second /\
  residual_decode first = residual_decode second /\
  Permutation (residual_retires first) (residual_retires second).

Theorem machine_residual_step_permutation resources offered first second :
  machine_residual_equivalent first second ->
  machine_residual_prepared_equivalent
    (machine_residual_step resources offered first) (machine_residual_step resources offered second).
Proof.
  destruct first as [first nextfirst], second as [second nextsecond].
  intros [Hnext Hperm]; simpl in Hnext,Hperm; subst nextsecond.
  pose proof (Permutation_length Hperm) as Hlength.
  pose proof (residual_decoding_permutation resources _ _ Hperm) as Hdecode.
  assert (Hissue : residual_issuing offered first nextfirst = residual_issuing offered second nextfirst).
  { unfold residual_issuing; now rewrite Hlength. }
  assert (Hfresh : residual_fresh offered first nextfirst = residual_fresh offered second nextfirst).
  { unfold residual_fresh; now rewrite Hlength. }
  unfold machine_residual_prepared_equivalent,machine_residual_equivalent,machine_residual_step;
    cbn [residual_live residual_next_issue residual_after residual_issue residual_decode residual_retires].
  rewrite Hissue,Hdecode,Hfresh. repeat split; try reflexivity.
  - apply Permutation_app; [apply Permutation_flat_map; exact Hperm|reflexivity].
  - unfold residual_retiring; apply Permutation_flat_map; exact Hperm.
Qed.
Theorem machine_residual_run_permutation resources first second inputs steps final :
  machine_residual_equivalent first second ->
  machine_residual_run resources first inputs steps final ->
  exists second_steps second_final,
    machine_residual_run resources second inputs second_steps second_final /\
    Forall2 machine_residual_prepared_equivalent steps second_steps /\
    machine_residual_equivalent final second_final.
Proof.
  intros Hequiv Hrun; revert second Hequiv. induction Hrun; intros second Hequiv.
  - exists [],second. split; [constructor|]. split; [constructor|exact Hequiv].
  - pose proof (machine_residual_step_permutation resources offered state second Hequiv) as Hstep.
    destruct (IHHrun _ (proj1 Hstep)) as [second_steps [second_final [Htail [Hsteps Hfinal]]]].
    exists (machine_residual_step resources offered second::second_steps),second_final.
    split; [now constructor|]. split; [now constructor|exact Hfinal].
Qed.
Theorem residual_retiring_member live serial :
  In serial (residual_retiring live) <-> In (serial,RoundMEM) live.
Proof.
  unfold residual_retiring; rewrite in_flat_map; split.
  - intros [[other phase] [Hin Hserial]]. simpl in Hserial. destruct phase; try contradiction.
    destruct Hserial as [<-|Hfalse]; [exact Hin|contradiction].
  - intro Hin. exists (serial,RoundMEM); split; [exact Hin|now left].
Qed.
Theorem residual_issuing_exact offered live next serial :
  residual_issuing offered live next = Some serial <->
  serial = next /\ length live < 3 /\ exists extra, offered = Some extra.
Proof.
  unfold residual_issuing; destruct (length live <? 3) eqn:Hcapacity.
  - destruct offered as [extra|].
    + split.
      * intro H; inversion H; subst serial; split; [reflexivity|].
        split; [now apply Nat.ltb_lt|eauto].
      * intros [-> _]; reflexivity.
    + split; [discriminate|]. intros [_ [_ [extra H]]]; discriminate.
  - split; [discriminate|]. intros [_ [Hlt _]]. apply Nat.ltb_ge in Hcapacity; lia.
Qed.
Theorem residual_decoding_exact resources live serial :
  residual_decoding resources live = Some serial <->
  residual_oldest_di live = Some serial /\ residual_dependencies_clear resources live serial = true.
Proof.
  unfold residual_decoding; destruct (residual_oldest_di live) as [selected|] eqn:Hselected; [|split; [discriminate|intros [H _]; discriminate]].
  destruct (residual_dependencies_clear resources live selected) eqn:Hclear; split.
  - intro H; inversion H; subst; auto.
  - intros [H _]; inversion H; subst; reflexivity.
  - discriminate.
  - intros [H Htrue]; inversion H; subst; congruence.
Qed.
Print Assumptions machine_residual_step_permutation.
Print Assumptions machine_residual_run_permutation.
