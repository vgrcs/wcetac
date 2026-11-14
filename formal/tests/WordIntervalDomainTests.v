(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List ZArith.
From WcetProof Require Import Word32 WordIntervalDomain AssemblyValues AssemblyIntervalDomain.
Import ListNotations.
Open Scope Z_scope.
Example interval_hull_empty_input : word_interval_finite_hull []=None.
Proof. reflexivity. Qed.
Example interval_hull_nonconvex_input : word_interval_finite_hull [2;5;9]=Some (SignedInterval 2 9).
Proof. reflexivity. Qed.
Example interval_hull_duplicates_and_order : word_interval_finite_hull [9;2;5;2]=Some (SignedInterval 2 9).
Proof. reflexivity. Qed.
Example interval_normalize_empty : assembly_interval_normalize (SignedInterval 5 2)=None.
Proof. reflexivity. Qed.
Example interval_normalize_outside_words : assembly_interval_normalize (SignedInterval 2147483648 2147483649)=None.
Proof. reflexivity. Qed.
Example interval_normalize_clips_words : assembly_interval_normalize (SignedInterval (-2147483649) 2147483648)=
 Some (SignedInterval word_minimum word_maximum).
Proof. reflexivity. Qed.
Example interval_clip_empty : value_clip (SignedInterval 3 7) 8 9=None.
Proof. reflexivity. Qed.
Example interval_shift_modular_boundary : value_shift (SignedInterval word_maximum word_maximum) 1=
 SignedInterval word_minimum word_minimum.
Proof. vm_compute. reflexivity. Qed.
Example interval_shift_crossing_boundary : value_shift (SignedInterval (word_maximum-1) word_maximum) 1=value_top.
Proof. vm_compute. reflexivity. Qed.
