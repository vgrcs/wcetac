(* BSD-3-Clause; see formal/LICENSE. *)
From Stdlib Require Import ZArith QArith Uint63.
From WcetProof Require Import NumericalBridge.
Local Open Scope Z_scope.

Example numerical_negative_nat_conversion : Z.to_nat (-37) = 0%nat.
Proof. reflexivity. Qed.

Example numerical_nat_conversion_truncates : Z.of_nat (Z.to_nat (-37)) = Z.max 0 (-37).
Proof. apply numerical_Z_to_nat_representation. Qed.

Example numerical_largest_native_index :
  match numerical_index_of_Z 9223372036854775807 with
  | Some i => Uint63.to_Z i = 9223372036854775807
  | None => False
  end.
Proof. vm_compute; reflexivity. Qed.

Example numerical_rejects_native_overflow : numerical_index_of_Z 9223372036854775808 = None.
Proof. vm_compute; reflexivity. Qed.

Example numerical_rejects_negative_index : numerical_index_of_Z (-1) = None.
Proof. vm_compute; reflexivity. Qed.

Example numerical_rejects_zero_denominator : numerical_rational_of_pair 7 0 = None.
Proof. vm_compute; reflexivity. Qed.

Example numerical_rejects_negative_denominator : numerical_rational_of_pair 7 (-3) = None.
Proof. vm_compute; reflexivity. Qed.

Example numerical_large_exact_fraction :
  numerical_rational_of_pair 9007199254740993 7 = Some (9007199254740993#7)%Q.
Proof. vm_compute; reflexivity. Qed.

Print Assumptions numerical_Z_to_nat_representation.
Print Assumptions numerical_nat_ltb.
Print Assumptions numerical_nat_subtract.
Print Assumptions numerical_index_of_Z_exact.
Print Assumptions numerical_index_roundtrip.
Print Assumptions numerical_rational_of_pair_exact.
