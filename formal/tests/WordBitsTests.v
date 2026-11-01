From Stdlib Require Import ZArith.
From WcetProof Require Import Word32 WordBits.
Open Scope Z_scope.
Example piece_exact_width : differing_width 8 11 = 2.
Proof. vm_compute; reflexivity. Qed.
Example piece_constant_width : differing_width 4294967295 4294967295 = 0.
Proof. vm_compute; reflexivity. Qed.
Example piece_common_prefix : piece_masks 8 11 = BitMasks 8 11.
Proof. vm_compute; reflexivity. Qed.
Example crossing_zero_known_bits : interval_known_bits (SignedInterval (-2) 3) = BitMasks 0 4294967295.
Proof. vm_compute; reflexivity. Qed.
Example and_sign_uncertainty : interval_bitwise BitsAnd (SignedInterval (-2) 3) (SignedInterval 15 15) =
  SignedInterval 0 15.
Proof. vm_compute; reflexivity. Qed.
Example or_negative_hull : interval_bitwise BitsOr (SignedInterval (-2) (-1)) (SignedInterval 0 1) =
  SignedInterval (-2) (-1).
Proof. vm_compute; reflexivity. Qed.
Example xor_negative_hull : interval_bitwise BitsXor (SignedInterval (-2) (-1)) (SignedInterval 1 1) =
  SignedInterval (-2) (-1).
Proof. vm_compute; reflexivity. Qed.
Example xor_sign_boundary : interval_bitwise BitsXor (SignedInterval (-2147483648) (-2147483648))
  (SignedInterval 2147483647 2147483647) = SignedInterval (-1) (-1).
Proof. vm_compute; reflexivity. Qed.
Example bic_low_mask : interval_bic (SignedInterval 0 31) (SignedInterval 15 15) = SignedInterval 0 16.
Proof. vm_compute; reflexivity. Qed.
Example bic_all_ones : interval_bic (SignedInterval (-2147483648) 2147483647)
  (SignedInterval (-1) (-1)) = SignedInterval 0 0.
Proof. vm_compute; reflexivity. Qed.
Print Assumptions interval_known_bits_contains.
Print Assumptions masks_signed_hull_contains.
Print Assumptions interval_bitwise_contains.
Print Assumptions interval_bic_contains.
