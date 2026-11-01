From Stdlib Require Import ZArith.
From WcetProof Require Import Word32.
Open Scope Z_scope.

Example word_unsigned_minus_one : word_unsigned (-1) = 4294967295.
Proof. vm_compute; reflexivity. Qed.
Example word_signed_minus_one : word_to_signed 4294967295 = -1.
Proof. vm_compute; reflexivity. Qed.
Example word_wrap_multiple : word_wrap (3*4294967296 + 7) = 7.
Proof. vm_compute; reflexivity. Qed.
Example machine_range_same_bucket :
  machine_range 2147483648 2147483650 = Some (SignedInterval (-2147483648) (-2147483646)).
Proof. vm_compute; reflexivity. Qed.
Example machine_range_crosses_signed_boundary :
  machine_range 2147483647 2147483648 = Some (SignedInterval (-2147483648) 2147483647).
Proof. vm_compute; reflexivity. Qed.
Example machine_range_negative_wrap :
  machine_range (-2147483649) (-2147483649) = Some (SignedInterval 2147483647 2147483647).
Proof. vm_compute; reflexivity. Qed.
Example invalid_machine_range : machine_range 1 0 = None.
Proof. vm_compute; reflexivity. Qed.
Example addition_wrap : interval_add (SignedInterval 2147483647 2147483647) (SignedInterval 1 1) =
  Some (SignedInterval (-2147483648) (-2147483648)).
Proof. vm_compute; reflexivity. Qed.
Example subtraction_wrap : interval_sub (SignedInterval (-2147483648) (-2147483648)) (SignedInterval 1 1) =
  Some (SignedInterval 2147483647 2147483647).
Proof. vm_compute; reflexivity. Qed.
Example multiplication_mixed_signs : interval_mul (SignedInterval (-2) 3) (SignedInterval (-4) 5) =
  Some (SignedInterval (-12) 15).
Proof. vm_compute; reflexivity. Qed.
Example complement_interval : interval_complement (SignedInterval (-2) 3) = SignedInterval (-4) 1.
Proof. vm_compute; reflexivity. Qed.
Print Assumptions word_wrap_matches_word32_conversion.
Print Assumptions machine_range_contains.
Print Assumptions interval_add_contains.
Print Assumptions interval_sub_contains.
Print Assumptions interval_mul_contains.
Print Assumptions interval_complement_contains.
