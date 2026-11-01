(* BSD-3-Clause; see formal/LICENSE.
   Signed interval concretizations and the modular arithmetic transformer
   implemented by Analyzer.ValueAbstraction.machineRange and Num Interval.
   Known-bit and shift extensions are in WordBits.v and WordShifts.v.
   All Value tags and the ARM decoder / pipeline instantiation remain separate. *)
From Stdlib Require Import ZArith Bool Lia Psatz.
Open Scope Z_scope.

Definition word_modulus : Z := 4294967296.
Definition word_minimum : Z := -2147483648.
Definition word_maximum : Z := 2147483647.
Definition word_unsigned (x : Z) : Z := x mod word_modulus.
Definition word_to_signed (bits : Z) : Z :=
  if Z.ltb word_maximum bits then bits - word_modulus else bits.
Definition word_wrap (x : Z) : Z := (x - word_minimum) mod word_modulus + word_minimum.

Lemma word_wrap_range x : word_minimum <= word_wrap x <= word_maximum.
Proof.
  pose proof (Z.mod_pos_bound (x - word_minimum) word_modulus ltac:(unfold word_modulus; lia)).
  unfold word_wrap, word_modulus, word_minimum, word_maximum in *; lia.
Qed.

Lemma word_wrap_signed_identity x : word_minimum <= x <= word_maximum -> word_wrap x = x.
Proof.
  intro H; unfold word_wrap.
  rewrite Z.mod_small by (unfold word_modulus, word_minimum, word_maximum in *; lia).
  lia.
Qed.

Theorem word_wrap_matches_word32_conversion x :
  word_wrap x = word_to_signed (word_unsigned x).
Proof.
  unfold word_wrap, word_to_signed, word_unsigned.
  replace (x - word_minimum) with (x + 2147483648) by (unfold word_minimum; lia).
  rewrite <- Z.add_mod_idemp_l by (unfold word_modulus; lia).
  pose proof (Z.mod_pos_bound x word_modulus ltac:(unfold word_modulus; lia)) as Hmod.
  destruct (Z.ltb word_maximum (x mod word_modulus)) eqn:Hsign.
  - apply Z.ltb_lt in Hsign.
    assert (Hshift : (x mod word_modulus + 2147483648) mod word_modulus =
      x mod word_modulus - 2147483648).
    { symmetry; apply Z.mod_unique with (q := 1).
      - left; unfold word_modulus, word_maximum in *; lia.
      - unfold word_modulus; lia. }
    rewrite Hshift; unfold word_modulus, word_minimum; lia.
  - apply Z.ltb_ge in Hsign.
    rewrite Z.mod_small by (unfold word_modulus, word_maximum in *; lia).
    unfold word_minimum; lia.
Qed.

Definition word_bucket x := (x - word_minimum) / word_modulus.
Lemma word_wrap_bucket x : word_wrap x = x - word_modulus * word_bucket x.
Proof.
  pose proof (Z.div_mod (x - word_minimum) word_modulus ltac:(unfold word_modulus; lia)).
  unfold word_wrap, word_bucket; lia.
Qed.
Lemma word_bucket_monotone x y : x <= y -> word_bucket x <= word_bucket y.
Proof. intro H; unfold word_bucket; apply Z.div_le_mono; [unfold word_modulus|]; lia. Qed.

Record signed_interval := SignedInterval { interval_lower : Z; interval_upper : Z }.
Definition interval_well_formed (a : signed_interval) : Prop :=
  word_minimum <= interval_lower a <= interval_upper a /\ interval_upper a <= word_maximum.
Definition interval_gamma (a : signed_interval) (word : Z) : Prop :=
  word_minimum <= word <= word_maximum /\ interval_lower a <= word <= interval_upper a.
Definition interval_included (a b : signed_interval) : Prop :=
  interval_lower b <= interval_lower a /\ interval_upper a <= interval_upper b.
Definition interval_join (a b : signed_interval) : signed_interval :=
  SignedInterval (Z.min (interval_lower a) (interval_lower b))
    (Z.max (interval_upper a) (interval_upper b)).

Definition machine_range (lower upper : Z) : option signed_interval :=
  if Z.leb lower upper then
    if Z.eqb (word_bucket lower) (word_bucket upper)
    then Some (SignedInterval (word_wrap lower) (word_wrap upper))
    else Some (SignedInterval word_minimum word_maximum)
  else None.

Theorem machine_range_defined lower upper : lower <= upper ->
  exists result, machine_range lower upper = Some result.
Proof.
  intro H; unfold machine_range.
  assert (Z.leb lower upper = true) as Hvalid by (apply Z.leb_le; exact H).
  rewrite Hvalid; destruct (Z.eqb (word_bucket lower) (word_bucket upper)); eauto.
Qed.

Theorem machine_range_contains lower upper result x :
  machine_range lower upper = Some result -> lower <= x <= upper ->
  interval_gamma result (word_wrap x).
Proof.
  unfold machine_range; destruct (Z.leb lower upper) eqn:Hvalid; [|discriminate].
  destruct (Z.eqb (word_bucket lower) (word_bucket upper)) eqn:Hbucket;
    intros Hresult Hx; inversion Hresult; subst result; unfold interval_gamma; simpl;
    split; [apply word_wrap_range| |apply word_wrap_range|apply word_wrap_range].
  apply Z.eqb_eq in Hbucket.
  pose proof (word_bucket_monotone lower x ltac:(lia)).
  pose proof (word_bucket_monotone x upper ltac:(lia)).
  assert (Heq : word_bucket x = word_bucket lower) by lia.
  rewrite !word_wrap_bucket, Heq, <- Hbucket; lia.
Qed.

Theorem machine_range_well_formed lower upper result :
  machine_range lower upper = Some result -> interval_well_formed result.
Proof.
  intro Hrange.
  assert (Hvalid : lower <= upper).
  { unfold machine_range in Hrange; destruct (Z.leb lower upper) eqn:H; [now apply Z.leb_le in H|discriminate]. }
  pose proof (machine_range_contains _ _ _ lower Hrange ltac:(lia)) as [_ Hlo].
  pose proof (machine_range_contains _ _ _ upper Hrange ltac:(lia)) as [_ Hhi].
  unfold machine_range in Hrange.
  destruct (Z.leb lower upper); [|discriminate].
  destruct (Z.eqb (word_bucket lower) (word_bucket upper)); inversion Hrange; subst;
    unfold interval_well_formed; simpl in *.
  - pose proof (word_wrap_range lower); pose proof (word_wrap_range upper); lia.
  - unfold word_minimum, word_maximum; lia.
Qed.

Theorem interval_inclusion_sound a b : interval_included a b ->
  forall x, interval_gamma a x -> interval_gamma b x.
Proof. unfold interval_included, interval_gamma; intros Hab x Hx; lia. Qed.
Theorem interval_join_left a b x : interval_gamma a x -> interval_gamma (interval_join a b) x.
Proof.
  unfold interval_gamma, interval_join; simpl; intros [Hword Hx]; split; [exact Hword|].
  pose proof (Z.le_min_l (interval_lower a) (interval_lower b)).
  pose proof (Z.le_max_l (interval_upper a) (interval_upper b)); lia.
Qed.
Theorem interval_join_right a b x : interval_gamma b x -> interval_gamma (interval_join a b) x.
Proof.
  unfold interval_gamma, interval_join; simpl; intros [Hword Hx]; split; [exact Hword|].
  pose proof (Z.le_min_r (interval_lower a) (interval_lower b)).
  pose proof (Z.le_max_r (interval_upper a) (interval_upper b)); lia.
Qed.
Theorem interval_join_least a b upper : interval_included a upper -> interval_included b upper ->
  interval_included (interval_join a b) upper.
Proof.
  unfold interval_included, interval_join; simpl; intros [Ha Hb] [Hc Hd].
  split; [apply Z.min_glb|apply Z.max_lub]; assumption.
Qed.

Definition interval_add a b := machine_range
  (interval_lower a + interval_lower b) (interval_upper a + interval_upper b).
Definition interval_sub a b := machine_range
  (interval_lower a - interval_upper b) (interval_upper a - interval_lower b).

Theorem interval_add_contains a b result x y : interval_add a b = Some result ->
  interval_gamma a x -> interval_gamma b y -> interval_gamma result (word_wrap (x + y)).
Proof.
  unfold interval_add; intros H [_ Hx] [_ Hy]; eapply machine_range_contains; eauto; lia.
Qed.
Theorem interval_sub_contains a b result x y : interval_sub a b = Some result ->
  interval_gamma a x -> interval_gamma b y -> interval_gamma result (word_wrap (x - y)).
Proof.
  unfold interval_sub; intros H [_ Hx] [_ Hy]; eapply machine_range_contains; eauto; lia.
Qed.

Lemma multiplication_interval x a b y : a <= x <= b ->
  Z.min (a*y) (b*y) <= x*y <= Z.max (a*y) (b*y).
Proof.
  intros Hx; destruct (Z_le_gt_dec 0 y).
  - rewrite Z.min_l, Z.max_r by nia; nia.
  - rewrite Z.min_r, Z.max_l by nia; nia.
Qed.

Definition interval_product_lower a b :=
  Z.min (interval_lower a * interval_lower b)
    (Z.min (interval_lower a * interval_upper b)
      (Z.min (interval_upper a * interval_lower b) (interval_upper a * interval_upper b))).
Definition interval_product_upper a b :=
  Z.max (interval_lower a * interval_lower b)
    (Z.max (interval_lower a * interval_upper b)
      (Z.max (interval_upper a * interval_lower b) (interval_upper a * interval_upper b))).
Definition interval_mul a b := machine_range (interval_product_lower a b) (interval_product_upper a b).

Lemma multiplication_preserves_enclosure x a b y lower upper :
  a <= x <= b -> lower <= a*y <= upper -> lower <= b*y <= upper ->
  lower <= x*y <= upper.
Proof. intros Hx Ha Hb; destruct (Z_le_gt_dec 0 y); nia. Qed.

Lemma interval_product_contains a b x y :
  interval_lower a <= x <= interval_upper a -> interval_lower b <= y <= interval_upper b ->
  interval_product_lower a b <= x*y <= interval_product_upper a b.
Proof.
  intros Hx Hy.
  assert (Hll : interval_product_lower a b <= interval_lower a * interval_lower b <= interval_product_upper a b)
    by (unfold interval_product_lower, interval_product_upper; lia).
  assert (Hlu : interval_product_lower a b <= interval_lower a * interval_upper b <= interval_product_upper a b)
    by (unfold interval_product_lower, interval_product_upper; lia).
  assert (Hul : interval_product_lower a b <= interval_upper a * interval_lower b <= interval_product_upper a b)
    by (unfold interval_product_lower, interval_product_upper; lia).
  assert (Huu : interval_product_lower a b <= interval_upper a * interval_upper b <= interval_product_upper a b)
    by (unfold interval_product_lower, interval_product_upper; lia).
  pose proof (multiplication_preserves_enclosure x (interval_lower a) (interval_upper a)
    (interval_lower b) _ _ Hx Hll Hul) as Hleft.
  pose proof (multiplication_preserves_enclosure x (interval_lower a) (interval_upper a)
    (interval_upper b) _ _ Hx Hlu Huu) as Hright.
  replace (x*y) with (y*x) by ring.
  eapply multiplication_preserves_enclosure; [exact Hy| |]; nia.
Qed.

Theorem interval_mul_contains a b result x y : interval_mul a b = Some result ->
  interval_gamma a x -> interval_gamma b y -> interval_gamma result (word_wrap (x*y)).
Proof.
  unfold interval_mul; intros H [_ Hx] [_ Hy].
  eapply machine_range_contains; [exact H|apply interval_product_contains; assumption].
Qed.

Definition interval_complement a := SignedInterval (-1 - interval_upper a) (-1 - interval_lower a).
Theorem interval_complement_contains a x : interval_gamma a x ->
  interval_gamma (interval_complement a) (-1 - x).
Proof.
  unfold interval_gamma, interval_complement; cbn [interval_lower interval_upper].
  unfold word_minimum, word_maximum; intros H; lia.
Qed.

Theorem interval_complement_bitwise_contains a x : interval_gamma a x ->
  interval_gamma (interval_complement a) (Z.lnot x).
Proof.
  intro H; rewrite Z.lnot_eq_pred_opp.
  replace (-x - 1) with (-1 - x) by lia; apply interval_complement_contains; exact H.
Qed.

Theorem complement_flips_word_bits x bit : (0 <= bit < 32)%Z ->
  Z.testbit (-1 - x) bit = negb (Z.testbit x bit).
Proof.
  intro H; replace (-1 - x) with (Z.lnot x) by (rewrite Z.lnot_eq_pred_opp; lia).
  apply Z.lnot_spec; lia.
Qed.
