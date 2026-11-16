(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import QArith.
From WcetProof Require Import CfgLRFinite CfgFiniteCertificate MemoryPipelineFinite
 MemoryPipelineFiniteTests.
Example cfg_lr_ignores_legacy_local_delay input theta rho certificate :
 cfg_lr_check_finite (cfg_lr_shape_input input) theta rho certificate=
 cfg_lr_check_finite input theta rho certificate.
Proof. destruct input as [code [capacity delay] exit region]; reflexivity. Qed.
Example memory_lr_ignores_legacy_local_delay input theta rho certificate :
 memory_lr_check_finite (memory_lr_shape_input input) theta rho certificate=
 memory_lr_check_finite input theta rho certificate.
Proof. destruct input as [code [capacity delay] exit region budget]; reflexivity. Qed.
Example memory_lr_empty_evidence_rejected :
 memory_lr_check_finite memory_finite_cold_input (1#2) (1#2) memory_finite_empty_certificate=None.
Proof. reflexivity. Qed.
