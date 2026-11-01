From Stdlib Require Import ZArith.
From WcetProof Require Import Word32 WordBits WordShifts.
Open Scope Z_scope.
Example lsl_signed_interval : interval_lsl (SignedInterval (-2) 3) 1 = Some (SignedInterval (-4) 6).
Proof. vm_compute; reflexivity. Qed.
Example lsl_wrap : interval_lsl (SignedInterval 2147483647 2147483647) 1 = Some (SignedInterval (-2) (-2)).
Proof. vm_compute; reflexivity. Qed.
Example lsl_large : interval_lsl (SignedInterval (-2) 3) 32 = Some (SignedInterval 0 0).
Proof. vm_compute; reflexivity. Qed.
Example unsupported_negative_shift : interval_lsl (SignedInterval 1 1) (-1) = None.
Proof. vm_compute; reflexivity. Qed.
Example unsupported_large_shift : interval_asr (SignedInterval 1 1) 256 = None.
Proof. vm_compute; reflexivity. Qed.
Example asr_rounds_down : interval_asr (SignedInterval (-3) 4) 1 = Some (SignedInterval (-2) 2).
Proof. vm_compute; reflexivity. Qed.
Example asr_clamps_count : interval_asr (SignedInterval (-3) 4) 255 = Some (SignedInterval (-1) 0).
Proof. vm_compute; reflexivity. Qed.
Example lsr_signed_split : interval_lsr (SignedInterval (-2) 3) 1 = Some (SignedInterval 0 2147483647).
Proof. vm_compute; reflexivity. Qed.
Example lsr_negative_words : interval_lsr (SignedInterval (-2) (-1)) 1 = Some (SignedInterval 2147483647 2147483647).
Proof. vm_compute; reflexivity. Qed.
Example lsr_zero_identity : interval_lsr (SignedInterval (-2) 3) 0 = Some (SignedInterval (-2) 3).
Proof. vm_compute; reflexivity. Qed.
Example lsr_large_zero : interval_lsr (SignedInterval (-2) 3) 32 = Some (SignedInterval 0 0).
Proof. vm_compute; reflexivity. Qed.
Example register_low_byte : interval_register_shift ShiftLSL (SignedInterval 1 1) (SignedInterval 256 256) =
  Some (SignedInterval 1 1).
Proof. vm_compute; reflexivity. Qed.
Example register_negative_low_byte : interval_register_shift ShiftLSL (SignedInterval 1 1) (SignedInterval (-1) (-1)) =
  Some (SignedInterval 0 0).
Proof. vm_compute; reflexivity. Qed.
Example register_multiple_counts : interval_register_shift ShiftASR (SignedInterval (-3) 4) (SignedInterval 0 1) =
  Some (SignedInterval (-3) 4).
Proof. vm_compute; reflexivity. Qed.
Example register_wraps_low_byte : interval_register_shift ShiftLSL (SignedInterval 1 1) (SignedInterval 255 257) =
  Some (SignedInterval 0 2).
Proof. vm_compute; reflexivity. Qed.
Example register_wide_counts : interval_register_shift ShiftLSL (SignedInterval 1 1) (SignedInterval (-2147483648) 2147483647) =
  Some (SignedInterval (-2147483648) 1073741824).
Proof. vm_compute; reflexivity. Qed.
Print Assumptions interval_lsl_contains.
Print Assumptions interval_asr_contains.
Print Assumptions interval_lsr_contains.
Print Assumptions register_amounts_contains.
Print Assumptions interval_register_shift_contains.
Example immediate_lsl_32_unknown : interval_immediate_shift ShiftLSL (SignedInterval 1 1) 32 = None.
Proof. vm_compute; reflexivity. Qed.
Example immediate_lsr_zero_unknown : interval_immediate_shift ShiftLSR (SignedInterval 1 1) 0 = None.
Proof. vm_compute; reflexivity. Qed.
Example immediate_asr_32_allowed : interval_immediate_shift ShiftASR (SignedInterval (-1) (-1)) 32 =
  Some (SignedInterval (-1) (-1)).
Proof. vm_compute; reflexivity. Qed.
Print Assumptions interval_immediate_shift_contains.
