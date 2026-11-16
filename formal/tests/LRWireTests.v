(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List String ZArith.
From WcetProof Require Import NumericInputWire LRInputWire LRBoundWire.
Import ListNotations.
Local Open Scope Z_scope.
Example cfg_local_profile_rejected body :
 cfg_lr_decode_packet_tokens (57434343::3::2::(-2)::body)=NumericInputUnsupported.
Proof. apply cfg_lr_packet_profile_incompatible; right; discriminate. Qed.
Example memory_local_profile_rejected body :
 memory_lr_decode_packet_tokens (57434343::3::3::(-2)::body)=NumericInputUnsupported.
Proof. apply memory_lr_packet_profile_incompatible; right; discriminate. Qed.
Example lr_profiles_not_interchangeable body :
 cfg_lr_decode_packet_tokens (57434343::3::5::(-2)::body)=NumericInputUnsupported /\
 memory_lr_decode_packet_tokens (57434343::3::4::(-2)::body)=NumericInputUnsupported.
Proof. split; [apply cfg_lr_packet_profile_incompatible|apply memory_lr_packet_profile_incompatible]; right; discriminate. Qed.
Example cfg_zero_denominator_rejected :
 cfg_lr_read_model [3;1;0]=None.
Proof. reflexivity. Qed.
Example memory_zero_denominator_rejected :
 memory_lr_read_model [3;1;0]=None.
Proof. reflexivity. Qed.
Example old_cfg_model_not_accepted :
 cfg_lr_decode_model "57435061 1 3 1 1"%string=NumericInputInvalid.
Proof. reflexivity. Qed.
Example old_memory_model_not_accepted :
 memory_lr_decode_model "57435071 1 3 1 1"%string=NumericInputInvalid.
Proof. reflexivity. Qed.
