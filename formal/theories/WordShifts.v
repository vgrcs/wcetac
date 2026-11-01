(* BSD-3-Clause; see formal/LICENSE.
   Concrete interval LSL/LSR/ASR calculations in Analyzer.WordSemantics,
   including signed-to-unsigned splitting, the 0..255 shiftWord admission
   rule, register-count low-byte enumeration, interval hulls and the narrower
   immediate instruction guards. Value conversion, flag handling and machine
   execution are separate instantiation obligations. *)
From Stdlib Require Import ZArith Bool Lia Psatz List.
Import ListNotations.
From WcetProof Require Import Word32 WordBits.
Open Scope Z_scope.

Definition shift_admitted amount := (0 <=? amount) && (amount <=? 255).
Definition interval_lsl a amount : option signed_interval :=
  if shift_admitted amount then
    if 32 <=? amount then Some (SignedInterval 0 0)
    else machine_range (interval_lower a * 2^amount) (interval_upper a * 2^amount)
  else None.
Definition concrete_lsl x amount :=
  if 32 <=? amount then 0 else word_wrap (Z.shiftl x amount).
Definition interval_asr a amount : option signed_interval :=
  if shift_admitted amount then
    Some (SignedInterval (Z.shiftr (interval_lower a) (Z.min 31 amount))
      (Z.shiftr (interval_upper a) (Z.min 31 amount)))
  else None.
Definition concrete_asr x amount := Z.shiftr x (Z.min 31 amount).

Lemma shift_admitted_spec amount : shift_admitted amount = true <-> 0 <= amount <= 255.
Proof. unfold shift_admitted; rewrite Bool.andb_true_iff, !Z.leb_le; tauto. Qed.

Lemma signed_shiftr_range x amount : word_minimum <= x <= word_maximum ->
  0 <= amount -> word_minimum <= Z.shiftr x amount <= word_maximum.
Proof.
  intros Hx Ha; rewrite Z.shiftr_div_pow2 by exact Ha.
  assert (Hp : 0 < 2^amount) by (apply Z.pow_pos_nonneg; lia).
  assert (Hone : 1 <= 2^amount) by lia.
  split.
  - apply Z.div_le_lower_bound; [exact Hp|].
    unfold word_minimum in *; nia.
  - apply Z.div_le_upper_bound; [exact Hp|].
    unfold word_maximum in *; nia.
Qed.

Theorem interval_lsl_contains a amount result x :
  interval_lsl a amount = Some result -> interval_gamma a x ->
  interval_gamma result (concrete_lsl x amount).
Proof.
  unfold interval_lsl, concrete_lsl.
  destruct (shift_admitted amount) eqn:Ha; [|discriminate].
  apply shift_admitted_spec in Ha.
  destruct (32 <=? amount) eqn:Hlarge.
  - intros H [_ Hx]; inversion H; subst; unfold interval_gamma;
      cbn [interval_lower interval_upper]; unfold word_minimum, word_maximum; lia.
  - intros H [_ Hx]. rewrite Z.shiftl_mul_pow2 by lia.
    eapply machine_range_contains; [exact H|].
    pose proof (Z.pow_pos_nonneg 2 amount ltac:(lia) ltac:(lia)); nia.
Qed.

Theorem interval_lsl_defined a amount : interval_well_formed a ->
  0 <= amount <= 255 -> exists result, interval_lsl a amount = Some result.
Proof.
  intros Hwf Ha; unfold interval_lsl.
  rewrite (proj2 (shift_admitted_spec amount) Ha).
  destruct (32 <=? amount); [eauto|].
  apply machine_range_defined.
  pose proof (Z.pow_pos_nonneg 2 amount ltac:(lia) ltac:(lia)).
  unfold interval_well_formed in Hwf; nia.
Qed.

Theorem interval_asr_contains a amount result x :
  interval_asr a amount = Some result -> interval_gamma a x ->
  interval_gamma result (concrete_asr x amount).
Proof.
  unfold interval_asr; destruct (shift_admitted amount) eqn:Ha; [|discriminate].
  apply shift_admitted_spec in Ha.
  intros H [Hword Hx]; inversion H; subst result.
  unfold interval_gamma, concrete_asr; cbn [interval_lower interval_upper].
  assert (Hcount : 0 <= Z.min 31 amount) by lia.
  split; [apply signed_shiftr_range; assumption|].
  rewrite !Z.shiftr_div_pow2 by exact Hcount.
  assert (Hp : 0 < 2 ^ Z.min 31 amount) by (apply Z.pow_pos_nonneg; lia).
  split; apply Z.div_le_mono; lia.
Qed.

Theorem shift_unknown_outside a amount : amount < 0 \/ 255 < amount ->
  interval_lsl a amount = None /\ interval_asr a amount = None.
Proof.
  intro H; assert (shift_admitted amount = false) as Ha.
  { destruct (shift_admitted amount) eqn:Ha; [apply shift_admitted_spec in Ha; lia|reflexivity]. }
  unfold interval_lsl, interval_asr; rewrite Ha; auto.
Qed.

Definition lsr_piece lower upper amount :=
  SignedInterval (Z.shiftr lower amount) (Z.shiftr upper amount).
Definition interval_lsr a amount : option signed_interval :=
  if shift_admitted amount then
    if amount =? 0 then Some a else
    if 32 <=? amount then Some (SignedInterval 0 0) else
    if (interval_lower a <? 0) && (0 <=? interval_upper a) then
      Some (interval_join (lsr_piece 0 (word_unsigned (interval_upper a)) amount)
        (lsr_piece (word_unsigned (interval_lower a)) (word_modulus-1) amount))
    else Some (lsr_piece (word_unsigned (interval_lower a)) (word_unsigned (interval_upper a)) amount)
  else None.
Definition concrete_lsr x amount :=
  if amount =? 0 then x else
  if 32 <=? amount then 0 else Z.shiftr (word_unsigned x) amount.

Lemma logical_shift_range x amount : 0 <= x < word_modulus -> 1 <= amount ->
  word_minimum <= Z.shiftr x amount <= word_maximum.
Proof.
  intros Hx Ha; rewrite Z.shiftr_div_pow2 by lia.
  assert (Hp : 0 < 2^amount) by (apply Z.pow_pos_nonneg; lia).
  assert (Htwo : 2 <= 2^amount).
  { change 2 with (2^1) at 1; apply Z.pow_le_mono_r; lia. }
  pose proof (Z.div_pos x (2^amount) ltac:(lia) Hp) as Hnonnegative.
  assert (Hupper : x / 2^amount <= 2147483647).
  { pose proof (Z.div_le_compat_l x 2 (2^amount) ltac:(lia) ltac:(lia)).
    assert (x / 2 <= 2147483647).
    { apply Z.lt_succ_r. change (Z.succ 2147483647) with 2147483648.
      apply Z.div_lt_upper_bound; [lia|unfold word_modulus in Hx; lia]. }
    lia. }
  unfold word_minimum, word_maximum; lia.
Qed.
Lemma lsr_piece_contains lower upper amount x : 0 <= x < word_modulus ->
  lower <= x <= upper -> 1 <= amount ->
  interval_gamma (lsr_piece lower upper amount) (Z.shiftr x amount).
Proof.
  intros Hword Hx Ha; unfold interval_gamma, lsr_piece; cbn [interval_lower interval_upper].
  split; [now apply logical_shift_range|].
  rewrite !Z.shiftr_div_pow2 by lia.
  assert (Hp : 0 < 2^amount) by (apply Z.pow_pos_nonneg; lia).
  split; apply Z.div_le_mono; lia.
Qed.
Theorem interval_lsr_contains a amount result x : interval_well_formed a ->
  interval_lsr a amount = Some result -> interval_gamma a x ->
  interval_gamma result (concrete_lsr x amount).
Proof.
  intros Hwf; unfold interval_lsr, concrete_lsr.
  destruct (shift_admitted amount) eqn:Ha; [|discriminate].
  apply shift_admitted_spec in Ha.
  destruct (amount =? 0) eqn:Hz; [intros H Hx; inversion H; subst; exact Hx|].
  apply Z.eqb_neq in Hz.
  destruct (32 <=? amount) eqn:Hlarge.
  - intros H Hx; inversion H; subst; unfold interval_gamma;
      cbn [interval_lower interval_upper]; unfold word_minimum, word_maximum; lia.
  - intros H [Hword Hx]; unfold interval_well_formed in Hwf.
    assert (Hlo : word_minimum <= interval_lower a <= word_maximum) by lia.
    assert (Hhi : word_minimum <= interval_upper a <= word_maximum) by lia.
    pose proof (word_unsigned_range x) as Hrange.
    destruct (interval_lower a <? 0) eqn:Hln;
      destruct (0 <=? interval_upper a) eqn:Hhp; cbn [andb] in H;
      inversion H; subst result.
    + apply Z.ltb_lt in Hln; apply Z.leb_le in Hhp.
      destruct (x <? 0) eqn:Hxn.
      * apply interval_join_right; apply lsr_piece_contains; try assumption; [|lia].
        rewrite (word_unsigned_signed _ Hlo), (word_unsigned_signed _ Hword), Hxn.
        assert (interval_lower a <? 0 = true) as Hlb by (apply Z.ltb_lt; exact Hln).
        rewrite Hlb; split; [lia|].
        apply Z.ltb_lt in Hxn; unfold word_modulus; lia.
      * apply interval_join_left; apply lsr_piece_contains; try assumption; [|lia].
        rewrite (word_unsigned_signed _ Hhi), (word_unsigned_signed _ Hword), Hxn.
        assert (interval_upper a <? 0 = false) as Hub by (apply Z.ltb_ge; exact Hhp).
        rewrite Hub; apply Z.ltb_ge in Hxn; lia.
    + apply Z.ltb_lt in Hln; apply Z.leb_gt in Hhp.
      apply lsr_piece_contains; try assumption; [|lia].
      rewrite (word_unsigned_signed _ Hlo), (word_unsigned_signed _ Hhi), (word_unsigned_signed _ Hword).
      assert (interval_lower a <? 0 = true) as Hlb by (apply Z.ltb_lt; lia).
      assert (interval_upper a <? 0 = true) as Hub by (apply Z.ltb_lt; lia).
      assert (x <? 0 = true) as Hxb by (apply Z.ltb_lt; lia).
      rewrite Hlb, Hub, Hxb; lia.
    + apply Z.ltb_ge in Hln; apply Z.leb_le in Hhp.
      apply lsr_piece_contains; try assumption; [|lia].
      rewrite (word_unsigned_signed _ Hlo), (word_unsigned_signed _ Hhi), (word_unsigned_signed _ Hword).
      assert (interval_lower a <? 0 = false) as Hlb by (apply Z.ltb_ge; lia).
      assert (interval_upper a <? 0 = false) as Hub by (apply Z.ltb_ge; lia).
      assert (x <? 0 = false) as Hxb by (apply Z.ltb_ge; lia).
      rewrite Hlb, Hub, Hxb; lia.
    + apply Z.ltb_ge in Hln; apply Z.leb_gt in Hhp; lia.
Qed.

Inductive shift_operation := ShiftLSL | ShiftLSR | ShiftASR.
Definition interval_shift op a amount := match op with
  | ShiftLSL => interval_lsl a amount
  | ShiftLSR => interval_lsr a amount
  | ShiftASR => interval_asr a amount end.
Definition concrete_shift op x amount := match op with
  | ShiftLSL => concrete_lsl x amount
  | ShiftLSR => concrete_lsr x amount
  | ShiftASR => concrete_asr x amount end.
Theorem interval_shift_contains op a amount result x : interval_well_formed a ->
  interval_shift op a amount = Some result -> interval_gamma a x ->
  interval_gamma result (concrete_shift op x amount).
Proof.
  destruct op; [intros _; apply interval_lsl_contains|apply interval_lsr_contains|intros _; apply interval_asr_contains].
Qed.

(* The implementation's register counts use the low byte.  Its duplicate
   removal affects enumeration order only; hull membership is unchanged. *)
Definition register_amounts counts : list Z :=
  if 255 <=? interval_upper counts - interval_lower counts then map Z.of_nat (seq 0 256)
  else nodup Z.eq_dec (map (fun n => (interval_lower counts + Z.of_nat n) mod 256)
    (seq 0 (Z.to_nat (interval_upper counts - interval_lower counts + 1)))).
Lemma register_amounts_contains counts count : interval_gamma counts count ->
  In (count mod 256) (register_amounts counts).
Proof.
  intros [_ Hcount]; unfold register_amounts.
  pose proof (Z.mod_pos_bound count 256 ltac:(lia)) as Hmod.
  destruct (255 <=? interval_upper counts - interval_lower counts).
  - apply in_map_iff; exists (Z.to_nat (count mod 256)); split.
    + apply Z2Nat.id; lia.
    + apply in_seq; split; [lia|]. apply Nat2Z.inj_lt.
      rewrite Z2Nat.id by lia; cbn; lia.
  - apply nodup_In; apply in_map_iff; exists (Z.to_nat (count - interval_lower counts)); split.
    + rewrite Z2Nat.id by lia; replace (interval_lower counts + (count - interval_lower counts)) with count by lia; reflexivity.
    + apply in_seq; split; [lia|]. apply Nat2Z.inj_lt.
      rewrite !Z2Nat.id by lia; lia.
Qed.
Lemma register_amounts_supported counts amount : In amount (register_amounts counts) -> 0 <= amount <= 255.
Proof.
  unfold register_amounts; destruct (255 <=? interval_upper counts - interval_lower counts).
  - intro H; apply in_map_iff in H; destruct H as [n [<- Hn]].
    apply in_seq in Hn; lia.
  - intro H; apply nodup_In in H; apply in_map_iff in H; destruct H as [n [<- Hn]].
    pose proof (Z.mod_pos_bound (interval_lower counts + Z.of_nat n) 256 ltac:(lia)); lia.
Qed.

Fixpoint shift_collect op a amounts : option signed_interval :=
  match amounts with
  | [] => None
  | amount :: rest =>
    match interval_shift op a amount, rest with
    | Some current, [] => Some current
    | Some current, _ :: _ =>
      match shift_collect op a rest with
      | Some following => Some (interval_join current following)
      | None => None
      end
    | None, _ => None
    end
  end.
Lemma shift_collect_contains op a amounts result amount current x :
  shift_collect op a amounts = Some result -> In amount amounts ->
  interval_shift op a amount = Some current -> interval_gamma current x -> interval_gamma result x.
Proof.
  revert result; induction amounts as [|first rest IH]; intros result Hcollect Hin Hcurrent Hx;
    [contradiction|].
  cbn [shift_collect] in Hcollect.
  destruct (interval_shift op a first) as [initial|] eqn:Hfirst; [|discriminate].
  destruct rest as [|second tail].
  - inversion Hcollect; subst result; destruct Hin as [Heq|[]].
    subst first; rewrite Hcurrent in Hfirst; inversion Hfirst; subst; exact Hx.
  - destruct (shift_collect op a (second::tail)) as [following|] eqn:Hrest; [|discriminate].
    inversion Hcollect; subst result; destruct Hin as [Heq|Hin].
    + subst first; rewrite Hcurrent in Hfirst; inversion Hfirst; subst; now apply interval_join_left.
    + apply interval_join_right; eapply IH; eauto.
Qed.
Definition interval_register_shift op a counts := shift_collect op a (register_amounts counts).
Theorem interval_register_shift_contains op a counts result x count :
  interval_well_formed a -> interval_register_shift op a counts = Some result ->
  interval_gamma a x -> interval_gamma counts count ->
  interval_gamma result (concrete_shift op x (count mod 256)).
Proof.
  intros Hwf Hresult Hx Hcount.
  assert (Ha : 0 <= count mod 256 <= 255).
  { pose proof (Z.mod_pos_bound count 256 ltac:(lia)); lia. }
  assert (Hdefined : exists current, interval_shift op a (count mod 256) = Some current).
  { destruct op.
    - apply interval_lsl_defined; assumption.
    - unfold interval_shift, interval_lsr; rewrite (proj2 (shift_admitted_spec _) Ha).
      destruct (count mod 256 =? 0); [eauto|]. destruct (32 <=? count mod 256); [eauto|].
      destruct ((interval_lower a <? 0) && (0 <=? interval_upper a)); eauto.
    - unfold interval_shift, interval_asr; rewrite (proj2 (shift_admitted_spec _) Ha); eauto. }
  destruct Hdefined as [current Hcurrent].
  eapply (shift_collect_contains op a (register_amounts counts) result (count mod 256) current);
    [exact Hresult|now apply register_amounts_contains|exact Hcurrent|].
  eapply interval_shift_contains; eauto.
Qed.

(* executeImmediateShift has narrower instruction admission than shiftWord:
   LSL 0..31, LSR and ASR 1..32. *)
Definition immediate_shift_admitted op amount := match op with
  | ShiftLSL => (0 <=? amount) && (amount <=? 31)
  | ShiftLSR | ShiftASR => (1 <=? amount) && (amount <=? 32)
  end.
Definition interval_immediate_shift op a amount :=
  if immediate_shift_admitted op amount then interval_shift op a amount else None.
Theorem interval_immediate_shift_contains op a amount result x : interval_well_formed a ->
  interval_immediate_shift op a amount = Some result -> interval_gamma a x ->
  interval_gamma result (concrete_shift op x amount).
Proof.
  unfold interval_immediate_shift; intros Hwf.
  destruct (immediate_shift_admitted op amount); [now apply interval_shift_contains|discriminate].
Qed.
Theorem immediate_shift_is_supported op amount : immediate_shift_admitted op amount = true ->
  0 <= amount <= 255.
Proof.
  destruct op; unfold immediate_shift_admitted; rewrite Bool.andb_true_iff, !Z.leb_le; lia.
Qed.
