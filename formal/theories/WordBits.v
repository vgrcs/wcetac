(* BSD-3-Clause; see formal/LICENSE.
   Known-bit operations used in Analyzer.WordSemantics.  A mask pair records
   bits required to be set and bits permitted to be set; it does not identify
   this abstraction with the Value sum type or the whole machine semantics. *)
From Stdlib Require Import ZArith Bool Lia Psatz.
From WcetProof Require Import Word32.
Open Scope Z_scope.
Record bit_masks := BitMasks { must_bits : Z; may_bits : Z }.
Definition masks_gamma masks x := forall bit, 0 <= bit ->
  (Z.testbit (must_bits masks) bit = true -> Z.testbit x bit = true) /\
  (Z.testbit x bit = true -> Z.testbit (may_bits masks) bit = true).
Definition masks_join a b := BitMasks
  (Z.land (must_bits a) (must_bits b)) (Z.lor (may_bits a) (may_bits b)).
Definition masks_and a b := BitMasks
  (Z.land (must_bits a) (must_bits b)) (Z.land (may_bits a) (may_bits b)).
Definition masks_or a b := BitMasks
  (Z.lor (must_bits a) (must_bits b)) (Z.lor (may_bits a) (may_bits b)).
Definition masks_xor a b := BitMasks
  (Z.lor (Z.land (must_bits a) (Z.lnot (may_bits b)))
         (Z.land (Z.lnot (may_bits a)) (must_bits b)))
  (Z.lor (Z.land (may_bits a) (Z.lnot (must_bits b)))
         (Z.land (Z.lnot (must_bits a)) (may_bits b))).
Definition masks_complement a := BitMasks (Z.lnot (may_bits a)) (Z.lnot (must_bits a)).
Definition masks_bic a b := masks_and a (masks_complement b).

Lemma masks_join_contains a b x : masks_gamma a x \/ masks_gamma b x ->
  masks_gamma (masks_join a b) x.
Proof.
  intros H bit Hbit; unfold masks_join; cbn [must_bits may_bits].
  rewrite Z.land_spec, Z.lor_spec.
  destruct H as [H|H]; specialize (H bit Hbit);
    destruct (Z.testbit (must_bits a) bit), (Z.testbit (must_bits b) bit),
      (Z.testbit (may_bits a) bit), (Z.testbit (may_bits b) bit), (Z.testbit x bit);
      simpl in *; tauto.
Qed.

Theorem masks_and_contains a b x y : masks_gamma a x -> masks_gamma b y ->
  masks_gamma (masks_and a b) (Z.land x y).
Proof.
  intros Ha Hb bit Hbit; specialize (Ha bit Hbit); specialize (Hb bit Hbit).
  unfold masks_and; cbn [must_bits may_bits]; rewrite !Z.land_spec.
  destruct (Z.testbit (must_bits a) bit), (Z.testbit (must_bits b) bit),
    (Z.testbit (may_bits a) bit), (Z.testbit (may_bits b) bit),
    (Z.testbit x bit), (Z.testbit y bit); simpl in *; tauto.
Qed.
Theorem masks_or_contains a b x y : masks_gamma a x -> masks_gamma b y ->
  masks_gamma (masks_or a b) (Z.lor x y).
Proof.
  intros Ha Hb bit Hbit; specialize (Ha bit Hbit); specialize (Hb bit Hbit).
  unfold masks_or; cbn [must_bits may_bits]; rewrite !Z.lor_spec.
  destruct (Z.testbit (must_bits a) bit), (Z.testbit (must_bits b) bit),
    (Z.testbit (may_bits a) bit), (Z.testbit (may_bits b) bit),
    (Z.testbit x bit), (Z.testbit y bit); simpl in *; tauto.
Qed.
Theorem masks_xor_contains a b x y : masks_gamma a x -> masks_gamma b y ->
  masks_gamma (masks_xor a b) (Z.lxor x y).
Proof.
  intros Ha Hb bit Hbit; specialize (Ha bit Hbit); specialize (Hb bit Hbit).
  unfold masks_xor; cbn [must_bits may_bits];
    rewrite !Z.lor_spec, !Z.land_spec, !Z.lnot_spec, Z.lxor_spec by exact Hbit.
  destruct (Z.testbit (must_bits a) bit), (Z.testbit (must_bits b) bit),
    (Z.testbit (may_bits a) bit), (Z.testbit (may_bits b) bit),
    (Z.testbit x bit), (Z.testbit y bit); simpl in *; tauto.
Qed.
Theorem masks_complement_contains a x : masks_gamma a x ->
  masks_gamma (masks_complement a) (Z.lnot x).
Proof.
  intros Ha bit Hbit; specialize (Ha bit Hbit).
  unfold masks_complement; cbn [must_bits may_bits]; rewrite !Z.lnot_spec by exact Hbit.
  destruct (Z.testbit (must_bits a) bit), (Z.testbit (may_bits a) bit),
    (Z.testbit x bit); simpl in *; tauto.
Qed.
Theorem masks_bic_contains a b x y : masks_gamma a x -> masks_gamma b y ->
  masks_gamma (masks_bic a b) (Z.land x (Z.lnot y)).
Proof. intros Ha Hb; apply masks_and_contains; [exact Ha|now apply masks_complement_contains]. Qed.

(* Width of the differing low bits, equivalent to 32-countLeadingZeros for a
   nonzero 32-bit delta and zero for delta=0. *)
Definition differing_width lo hi :=
  let delta := Z.lxor lo hi in if delta =? 0 then 0 else Z.log2 delta + 1.
Definition piece_masks lo hi :=
  let varying := Z.ones (differing_width lo hi) in
  BitMasks (Z.land lo (Z.lnot varying)) (Z.lor hi varying).

Lemma differing_width_nonnegative lo hi : 0 <= differing_width lo hi.
Proof.
  unfold differing_width; destruct (Z.lxor lo hi =? 0); [lia|].
  pose proof (Z.log2_nonneg (Z.lxor lo hi)); lia.
Qed.
Lemma differing_width_bounds lo hi : 0 <= lo -> 0 <= hi ->
  0 <= Z.lxor lo hi < 2 ^ differing_width lo hi.
Proof.
  intros Hlo Hhi.
  assert (Hd : 0 <= Z.lxor lo hi) by (apply Z.lxor_nonneg; tauto).
  unfold differing_width; destruct (Z.lxor lo hi =? 0) eqn:Hz.
  - apply Z.eqb_eq in Hz; rewrite Hz; cbn; lia.
  - apply Z.eqb_neq in Hz.
    pose proof (Z.log2_spec (Z.lxor lo hi) ltac:(lia)); lia.
Qed.
Lemma piece_same_prefix lo hi : 0 <= lo -> 0 <= hi ->
  Z.shiftr lo (differing_width lo hi) = Z.shiftr hi (differing_width lo hi).
Proof.
  intros Hlo Hhi; apply Z.lxor_eq; rewrite <- Z.shiftr_lxor.
  rewrite Z.shiftr_div_pow2 by apply differing_width_nonnegative.
  apply Z.div_small; now apply differing_width_bounds.
Qed.
Lemma piece_middle_prefix lo hi x : 0 <= lo -> lo <= x <= hi ->
  Z.shiftr x (differing_width lo hi) = Z.shiftr lo (differing_width lo hi).
Proof.
  intros Hlo Hx; pose proof (piece_same_prefix lo hi Hlo ltac:(lia)) as Heq.
  rewrite !Z.shiftr_div_pow2 in * by apply differing_width_nonnegative.
  assert (Hp : 0 < 2 ^ differing_width lo hi)
    by (apply Z.pow_pos_nonneg; [lia|apply differing_width_nonnegative]).
  pose proof (Z.div_le_mono lo x _ Hp ltac:(lia)).
  pose proof (Z.div_le_mono x hi _ Hp ltac:(lia)); lia.
Qed.

Theorem piece_masks_contains lo hi x : 0 <= lo -> lo <= x <= hi ->
  masks_gamma (piece_masks lo hi) x.
Proof.
  intros Hlo Hx bit Hbit.
  pose proof (differing_width_nonnegative lo hi) as Hw.
  unfold piece_masks; cbn [must_bits may_bits].
  rewrite Z.land_spec, Z.lnot_spec, Z.lor_spec by exact Hbit.
  destruct (Z_lt_ge_dec bit (differing_width lo hi)) as [Hlow|Hhigh].
  - rewrite Z.ones_spec_low by lia; destruct (Z.testbit lo bit), (Z.testbit hi bit); simpl; intuition congruence.
  - rewrite Z.ones_spec_high by lia.
    assert (Hxl : Z.testbit x bit = Z.testbit lo bit).
    { pose proof (f_equal (fun v => Z.testbit v (bit - differing_width lo hi))
        (piece_middle_prefix lo hi x Hlo Hx)) as H.
      cbn beta in H; rewrite !Z.shiftr_spec in H by lia.
      replace (bit - differing_width lo hi + differing_width lo hi) with bit in H by lia.
      exact H. }
    assert (Hlh : Z.testbit lo bit = Z.testbit hi bit).
    { pose proof (f_equal (fun v => Z.testbit v (bit - differing_width lo hi))
        (piece_same_prefix lo hi Hlo ltac:(lia))) as H.
      cbn beta in H; rewrite !Z.shiftr_spec in H by lia.
      replace (bit - differing_width lo hi + differing_width lo hi) with bit in H by lia.
      exact H. }
    rewrite Hxl, Hlh; destruct (Z.testbit hi bit); simpl; tauto.
Qed.

Lemma word_unsigned_signed x : word_minimum <= x <= word_maximum ->
  word_unsigned x = if x <? 0 then x + word_modulus else x.
Proof.
  intro Hx; unfold word_unsigned; destruct (x <? 0) eqn:Hneg.
  - apply Z.ltb_lt in Hneg; symmetry; apply Z.mod_unique with (q := -1).
    + left; unfold word_minimum, word_maximum, word_modulus in *; lia.
    + ring.
  - apply Z.ltb_ge in Hneg; apply Z.mod_small.
    unfold word_minimum, word_maximum, word_modulus in *; lia.
Qed.
Lemma word_unsigned_range x : 0 <= word_unsigned x < word_modulus.
Proof. unfold word_unsigned; apply Z.mod_pos_bound; unfold word_modulus; lia. Qed.

Definition interval_known_bits a :=
  if (interval_lower a <? 0) && (0 <=? interval_upper a) then
    masks_join (piece_masks 0 (word_unsigned (interval_upper a)))
      (piece_masks (word_unsigned (interval_lower a)) (word_modulus - 1))
  else piece_masks (word_unsigned (interval_lower a)) (word_unsigned (interval_upper a)).

Theorem interval_known_bits_contains a x : interval_well_formed a -> interval_gamma a x ->
  masks_gamma (interval_known_bits a) (word_unsigned x).
Proof.
  unfold interval_well_formed, interval_gamma; intros Hwf [Hword Hx].
  assert (Hlo : word_minimum <= interval_lower a <= word_maximum) by lia.
  assert (Hhi : word_minimum <= interval_upper a <= word_maximum) by lia.
  pose proof (word_unsigned_range x) as Hrange.
  unfold interval_known_bits.
  destruct (interval_lower a <? 0) eqn:Hln;
    destruct (0 <=? interval_upper a) eqn:Hhp; cbn [andb].
  - apply Z.ltb_lt in Hln; apply Z.leb_le in Hhp.
    apply masks_join_contains.
    destruct (x <? 0) eqn:Hxn.
    + right; apply piece_masks_contains; [apply word_unsigned_range|].
      rewrite (word_unsigned_signed _ Hlo), (word_unsigned_signed _ Hword), Hxn.
      assert (interval_lower a <? 0 = true) as Hlb by (apply Z.ltb_lt; exact Hln).
      rewrite Hlb; split; [lia|].
      unfold word_minimum, word_maximum, word_modulus in *; lia.
    + left; apply piece_masks_contains; [lia|].
      rewrite (word_unsigned_signed _ Hhi), (word_unsigned_signed _ Hword), Hxn.
      assert (interval_upper a <? 0 = false) as Hub by (apply Z.ltb_ge; exact Hhp).
      rewrite Hub; apply Z.ltb_ge in Hxn; lia.
  - apply Z.ltb_lt in Hln; apply Z.leb_gt in Hhp.
    apply piece_masks_contains; [apply word_unsigned_range|].
    rewrite (word_unsigned_signed _ Hlo), (word_unsigned_signed _ Hhi), (word_unsigned_signed _ Hword).
    assert (interval_lower a <? 0 = true) as Hlb by (apply Z.ltb_lt; lia).
    assert (interval_upper a <? 0 = true) as Hub by (apply Z.ltb_lt; lia).
    assert (x <? 0 = true) as Hxb by (apply Z.ltb_lt; lia).
    rewrite Hlb, Hub, Hxb; lia.
  - apply Z.ltb_ge in Hln; apply Z.leb_le in Hhp.
    apply piece_masks_contains; [apply word_unsigned_range|].
    rewrite (word_unsigned_signed _ Hlo), (word_unsigned_signed _ Hhi), (word_unsigned_signed _ Hword).
    assert (interval_lower a <? 0 = false) as Hlb by (apply Z.ltb_ge; lia).
    assert (interval_upper a <? 0 = false) as Hub by (apply Z.ltb_ge; lia).
    assert (x <? 0 = false) as Hxb by (apply Z.ltb_ge; lia).
    rewrite Hlb, Hub, Hxb; lia.
  - apply Z.ltb_ge in Hln; apply Z.leb_gt in Hhp; lia.
Qed.

Inductive bit_operation := BitsAnd | BitsOr | BitsXor.
Definition apply_bit_masks op a b := match op with
  | BitsAnd => masks_and a b | BitsOr => masks_or a b | BitsXor => masks_xor a b end.
Definition concrete_bits op x y := match op with
  | BitsAnd => Z.land x y | BitsOr => Z.lor x y | BitsXor => Z.lxor x y end.
Definition interval_bit_masks op a b := apply_bit_masks op (interval_known_bits a) (interval_known_bits b).
Theorem interval_bit_masks_contains op a b x y :
  interval_well_formed a -> interval_well_formed b -> interval_gamma a x -> interval_gamma b y ->
  masks_gamma (interval_bit_masks op a b)
    (concrete_bits op (word_unsigned x) (word_unsigned y)).
Proof.
  intros Hwa Hwb Hx Hy.
  pose proof (interval_known_bits_contains a x Hwa Hx).
  pose proof (interval_known_bits_contains b y Hwb Hy).
  destruct op; [now apply masks_and_contains|now apply masks_or_contains|now apply masks_xor_contains].
Qed.

Definition zero_above width x := forall bit, width <= bit -> Z.testbit x bit = false.
Lemma bounded_zero_above x width : 0 <= x < 2^width -> 0 <= width -> zero_above width x.
Proof.
  intros Hx Hw bit Hbit.
  replace x with (x mod 2^width) by (apply Z.mod_small; exact Hx).
  apply Z.mod_pow2_bits_high; lia.
Qed.
Lemma zero_above_bounded x width : 0 <= width -> zero_above width x -> 0 <= x < 2^width.
Proof.
  intros Hw Hz.
  assert (Hdiff : Z.ldiff x (Z.ones width) = 0).
  { apply Z.bits_inj'; intros bit Hbit; rewrite Z.ldiff_spec, Z.bits_0.
    destruct (Z_lt_ge_dec bit width).
    - rewrite Z.ones_spec_low by lia; destruct (Z.testbit x bit); reflexivity.
    - rewrite Hz by lia; reflexivity. }
  assert (Hones : 0 <= Z.ones width).
  { rewrite Z.ones_equiv; pose proof (Z.pow_pos_nonneg 2 width ltac:(lia) Hw); lia. }
  pose proof (Z.ldiff_le x (Z.ones width) Hones Hdiff).
  rewrite Z.ones_equiv in H; lia.
Qed.
Lemma bit_subset_order x y : 0 <= y ->
  (forall bit, 0 <= bit -> Z.testbit x bit = true -> Z.testbit y bit = true) ->
  0 <= x <= y.
Proof.
  intros Hy Hbits; apply Z.ldiff_le; [exact Hy|].
  apply Z.bits_inj'; intros bit Hbit; rewrite Z.ldiff_spec, Z.bits_0.
  specialize (Hbits bit Hbit).
  destruct (Z.testbit x bit), (Z.testbit y bit); simpl in *; intuition congruence.
Qed.

Lemma differing_width_word lo hi : 0 <= lo < word_modulus -> 0 <= hi < word_modulus ->
  differing_width lo hi <= 32.
Proof.
  intros Hlo Hhi.
  assert (Hdelta : 0 <= Z.lxor lo hi < 2^32).
  { apply zero_above_bounded; [lia|].
    intros bit Hbit; rewrite Z.lxor_spec.
    rewrite (bounded_zero_above lo 32), (bounded_zero_above hi 32); try lia;
      unfold word_modulus in *; cbn; lia. }
  unfold differing_width; destruct (Z.lxor lo hi =? 0) eqn:Hz; [lia|].
  apply Z.eqb_neq in Hz.
  pose proof (proj1 (Z.log2_lt_pow2 (Z.lxor lo hi) 32 ltac:(lia)) ltac:(lia)); lia.
Qed.
Lemma piece_masks_zero_above lo hi : 0 <= lo < word_modulus -> 0 <= hi < word_modulus ->
  zero_above 32 (must_bits (piece_masks lo hi)) /\
  zero_above 32 (may_bits (piece_masks lo hi)).
Proof.
  intros Hlo Hhi; pose proof (differing_width_word lo hi Hlo Hhi) as Hw.
  pose proof (differing_width_nonnegative lo hi) as Hw0.
  assert (Hzlo : zero_above 32 lo) by (apply bounded_zero_above; [unfold word_modulus in *; cbn; lia|lia]).
  assert (Hzhi : zero_above 32 hi) by (apply bounded_zero_above; [unfold word_modulus in *; cbn; lia|lia]).
  unfold piece_masks; cbn [must_bits may_bits]; split; intros bit Hbit.
  - rewrite Z.land_spec, Hzlo by lia; reflexivity.
  - rewrite Z.lor_spec, Hzhi, Z.ones_spec_high by lia; reflexivity.
Qed.
Lemma interval_masks_zero_above a : interval_well_formed a ->
  zero_above 32 (must_bits (interval_known_bits a)) /\
  zero_above 32 (may_bits (interval_known_bits a)).
Proof.
  intro Hwf; unfold interval_known_bits.
  pose proof (word_unsigned_range (interval_lower a)) as Hlo.
  pose proof (word_unsigned_range (interval_upper a)) as Hhi.
  destruct ((interval_lower a <? 0) && (0 <=? interval_upper a)).
  - pose proof (piece_masks_zero_above 0 (word_unsigned (interval_upper a))
      ltac:(unfold word_modulus; lia) Hhi) as [Hl Hh].
    pose proof (piece_masks_zero_above (word_unsigned (interval_lower a)) (word_modulus-1)
      Hlo ltac:(unfold word_modulus; lia)) as [Hl' Hh'].
    unfold masks_join; cbn [must_bits may_bits]; split; intros bit Hbit;
      [rewrite Z.land_spec, Hl, Hl'|rewrite Z.lor_spec, Hh, Hh']; auto.
  - now apply piece_masks_zero_above.
Qed.
Lemma operation_masks_zero_above op a b :
  zero_above 32 (must_bits a) -> zero_above 32 (may_bits a) ->
  zero_above 32 (must_bits b) -> zero_above 32 (may_bits b) ->
  zero_above 32 (must_bits (apply_bit_masks op a b)) /\
  zero_above 32 (may_bits (apply_bit_masks op a b)).
Proof.
  intros Hma Hpa Hmb Hpb; destruct op; unfold apply_bit_masks, masks_and, masks_or, masks_xor;
    cbn [must_bits may_bits]; split; intros bit Hbit;
    rewrite ?Z.lor_spec, ?Z.land_spec, ?Z.lnot_spec,
      ?Hma, ?Hpa, ?Hmb, ?Hpb by lia; reflexivity.
Qed.
Lemma word_sign_bit x : 0 <= x < word_modulus ->
  Z.testbit x 31 = (word_maximum <? x).
Proof.
  intros Hx; rewrite Z.testbit_eqb by lia.
  destruct (word_maximum <? x) eqn:Hsign.
  - apply Z.ltb_lt in Hsign.
    assert (Hdiv : x / 2^31 = 1).
    { symmetry; apply Z.div_unique with (r := x - 2^31); [left|];
        unfold word_modulus, word_maximum in *; change (2^31) with 2147483648; lia. }
    rewrite Hdiv; reflexivity.
  - apply Z.ltb_ge in Hsign.
    rewrite Z.div_small by (unfold word_maximum in *; change (2^31) with 2147483648; lia); reflexivity.
Qed.
Lemma word_signed_range x : 0 <= x < word_modulus ->
  word_minimum <= word_to_signed x <= word_maximum.
Proof.
  intros Hx; unfold word_to_signed; destruct (word_maximum <? x) eqn:Hsign;
    [apply Z.ltb_lt in Hsign|apply Z.ltb_ge in Hsign];
    unfold word_minimum, word_maximum, word_modulus in *; lia.
Qed.
Definition masks_signed_hull a := SignedInterval
  (word_to_signed (if Z.testbit (may_bits a) 31 then Z.setbit (must_bits a) 31 else must_bits a))
  (word_to_signed (if Z.testbit (must_bits a) 31 then may_bits a else Z.clearbit (may_bits a) 31)).

Lemma set_sign_zero_above x : zero_above 32 x -> zero_above 32 (Z.setbit x 31).
Proof. intros H bit Hbit; rewrite Z.setbit_neq by lia; apply H; lia. Qed.
Lemma clear_sign_zero_above x : zero_above 32 x -> zero_above 32 (Z.clearbit x 31).
Proof. intros H bit Hbit; rewrite Z.clearbit_neq by lia; apply H; lia. Qed.
Lemma unsigned_from_zero_above x : zero_above 32 x -> 0 <= x < word_modulus.
Proof.
  intros H; pose proof (zero_above_bounded x 32 ltac:(lia) H); unfold word_modulus; exact H0.
Qed.

Lemma word_signed_order_same_sign x y : 0 <= x < word_modulus -> 0 <= y < word_modulus ->
  Z.testbit x 31 = Z.testbit y 31 -> x <= y -> word_to_signed x <= word_to_signed y.
Proof.
  intros Hx Hy Hsign Hxy; unfold word_to_signed.
  rewrite <- (word_sign_bit x Hx), <- (word_sign_bit y Hy), Hsign.
  destruct (Z.testbit y 31); lia.
Qed.
Lemma word_signed_sign x : 0 <= x < word_modulus ->
  if Z.testbit x 31 then word_to_signed x < 0 else 0 <= word_to_signed x.
Proof.
  intros Hx; unfold word_to_signed; rewrite <- (word_sign_bit x Hx).
  destruct (Z.testbit x 31); unfold word_modulus in *; lia.
Qed.
Lemma masks_subset a x : masks_gamma a x ->
  (forall bit, 0 <= bit -> Z.testbit (must_bits a) bit = true -> Z.testbit x bit = true) /\
  (forall bit, 0 <= bit -> Z.testbit x bit = true -> Z.testbit (may_bits a) bit = true).
Proof. intros H; split; intros bit Hb; specialize (H bit Hb); tauto. Qed.
Lemma set_sign_subset x y :
  (forall bit, 0 <= bit -> Z.testbit x bit = true -> Z.testbit y bit = true) ->
  Z.testbit y 31 = true ->
  forall bit, 0 <= bit -> Z.testbit (Z.setbit x 31) bit = true -> Z.testbit y bit = true.
Proof.
  intros Hxy Hsign bit Hbit Hx; destruct (Z.eq_dec bit 31) as [->|Hneq]; [exact Hsign|].
  rewrite Z.setbit_neq in Hx by lia; now apply Hxy.
Qed.
Lemma subset_clear_sign x y :
  (forall bit, 0 <= bit -> Z.testbit x bit = true -> Z.testbit y bit = true) ->
  Z.testbit x 31 = false ->
  forall bit, 0 <= bit -> Z.testbit x bit = true -> Z.testbit (Z.clearbit y 31) bit = true.
Proof.
  intros Hxy Hsign bit Hbit Hx; destruct (Z.eq_dec bit 31) as [->|Hneq]; [congruence|].
  rewrite Z.clearbit_neq by lia; now apply Hxy.
Qed.

Theorem masks_signed_hull_contains a x :
  zero_above 32 (must_bits a) -> zero_above 32 (may_bits a) ->
  0 <= x < word_modulus -> masks_gamma a x -> interval_gamma (masks_signed_hull a) (word_to_signed x).
Proof.
  intros Hmz Hpz Hx Hgamma.
  pose proof (unsigned_from_zero_above _ Hmz) as Hm.
  pose proof (unsigned_from_zero_above _ Hpz) as Hp.
  pose proof (unsigned_from_zero_above _ (set_sign_zero_above _ Hmz)) as Hset.
  pose proof (unsigned_from_zero_above _ (clear_sign_zero_above _ Hpz)) as Hclear.
  pose proof (masks_subset a x Hgamma) as [Hmx Hxp].
  pose proof (Hgamma 31 ltac:(lia)) as Hsigns.
  pose proof (bit_subset_order (must_bits a) x ltac:(lia) Hmx) as Hmxle.
  pose proof (bit_subset_order x (may_bits a) ltac:(lia) Hxp) as Hxple.
  unfold interval_gamma, masks_signed_hull; cbn [interval_lower interval_upper].
  split; [now apply word_signed_range|]; split.
  - destruct (Z.testbit (may_bits a) 31) eqn:Hps.
    + destruct (Z.testbit x 31) eqn:Hxs.
      * apply word_signed_order_same_sign; try assumption.
        -- rewrite Z.setbit_eq by lia; symmetry; exact Hxs.
        -- apply (proj2 (bit_subset_order (Z.setbit (must_bits a) 31) x ltac:(lia) (set_sign_subset _ _ Hmx Hxs))).
      * pose proof (word_signed_sign _ Hset) as Hnegative.
        pose proof (word_signed_sign _ Hx) as Hpositive.
        rewrite Z.setbit_eq in Hnegative by lia; rewrite Hxs in Hpositive; lia.
    + assert (Hxs : Z.testbit x 31 = false) by (destruct (Z.testbit x 31); intuition congruence).
      assert (Hms : Z.testbit (must_bits a) 31 = false) by
        (destruct (Z.testbit (must_bits a) 31); intuition congruence).
      apply word_signed_order_same_sign; try assumption; [now rewrite Hms, Hxs|lia].
  - destruct (Z.testbit (must_bits a) 31) eqn:Hms.
    + assert (Hxs : Z.testbit x 31 = true) by tauto.
      assert (Hps : Z.testbit (may_bits a) 31 = true) by tauto.
      apply word_signed_order_same_sign; try assumption; [now rewrite Hps, Hxs|lia].
    + destruct (Z.testbit x 31) eqn:Hxs.
      * pose proof (word_signed_sign _ Hx) as Hnegative.
        pose proof (word_signed_sign _ Hclear) as Hpositive.
        rewrite Hxs in Hnegative; rewrite Z.clearbit_eq in Hpositive; lia.
      * apply word_signed_order_same_sign; try assumption.
        -- rewrite Z.clearbit_eq; exact Hxs.
        -- apply (proj2 (bit_subset_order x (Z.clearbit (may_bits a) 31) ltac:(lia) (subset_clear_sign _ _ Hxp Hxs))).
Qed.

Definition interval_bitwise op a b := masks_signed_hull (interval_bit_masks op a b).
Theorem interval_bitwise_contains op a b x y :
  interval_well_formed a -> interval_well_formed b -> interval_gamma a x -> interval_gamma b y ->
  interval_gamma (interval_bitwise op a b)
    (word_to_signed (concrete_bits op (word_unsigned x) (word_unsigned y))).
Proof.
  intros Hwa Hwb Hx Hy.
  pose proof (interval_masks_zero_above a Hwa) as [Hma Hpa].
  pose proof (interval_masks_zero_above b Hwb) as [Hmb Hpb].
  pose proof (operation_masks_zero_above op _ _ Hma Hpa Hmb Hpb) as [Hm Hp].
  pose proof (interval_bit_masks_contains op a b x y Hwa Hwb Hx Hy) as Hgamma.
  apply masks_signed_hull_contains; try assumption.
  apply unsigned_from_zero_above; intros bit Hbit.
  assert (Hhigh : Z.testbit (may_bits (interval_bit_masks op a b)) bit = false) by (apply Hp; lia).
  pose proof (Hgamma bit ltac:(lia)) as H.
  destruct (Z.testbit (concrete_bits op (word_unsigned x) (word_unsigned y)) bit); intuition congruence.
Qed.

Lemma interval_complement_well_formed a : interval_well_formed a ->
  interval_well_formed (interval_complement a).
Proof.
  unfold interval_well_formed, interval_complement; cbn [interval_lower interval_upper].
  unfold word_minimum, word_maximum; lia.
Qed.
Definition interval_bic a b := interval_bitwise BitsAnd a (interval_complement b).
Definition concrete_bic x y := word_to_signed
  (Z.land (word_unsigned x) (word_unsigned (Z.lnot y))).
Theorem interval_bic_contains a b x y :
  interval_well_formed a -> interval_well_formed b -> interval_gamma a x -> interval_gamma b y ->
  interval_gamma (interval_bic a b) (concrete_bic x y).
Proof.
  intros Hwa Hwb Hx Hy; unfold interval_bic, concrete_bic.
  apply (interval_bitwise_contains BitsAnd); try assumption.
  - now apply interval_complement_well_formed.
  - now apply interval_complement_bitwise_contains.
Qed.

(* Machine-width complement agrees in all observed word positions.  Masking
   off its high bits therefore changes no 32-bit value represented above. *)
Lemma unsigned_word_bits x bit : bit < 32 ->
  Z.testbit (word_unsigned x) bit = Z.testbit x bit.
Proof.
  intro Hbit; unfold word_unsigned; change word_modulus with (2^32).
  now apply Z.mod_pow2_bits_low.
Qed.
Lemma word_complement_bits x bit : 0 <= bit < 32 ->
  Z.testbit (word_unsigned (Z.lnot x)) bit = negb (Z.testbit (word_unsigned x) bit).
Proof.
  intros Hbit; rewrite !unsigned_word_bits by lia; apply Z.lnot_spec; lia.
Qed.
