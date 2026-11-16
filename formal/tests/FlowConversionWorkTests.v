(* SPDX-License-Identifier: BSD-3-Clause *)
From Stdlib Require Import List QArith.
From WcetProof Require Import Flow FlowArray FlowConversionWork ArrayConstructionWork.
Import ListNotations.
Open Scope Q_scope.
Definition conversion_graph := FlowGraph 3 0 2
 [FlowEdge 0 1 1 1;FlowEdge 1 2 1 2;FlowEdge 0 2 1 3].
Definition conversion_fractional := FlowWitness [0%nat;1%nat;2%nat]
 [1#2;1#2;1#2] [3;2;0] [0;0;0] [0;0;0] 3.
Example conversion_fractional_accepted :
 check_flow_indexed conversion_graph conversion_fractional=true.
Proof. vm_compute;reflexivity. Qed.
Example conversion_all_initialization_counted :
 snd(flow_array_witness_of_list_work conversion_graph conversion_fractional)=
 FlowConversionWork 28 4 (ArrayConstructionWork 40 15 15).
Proof. vm_compute;reflexivity. Qed.
Example conversion_units_counted :
 flow_conversion_units(snd(flow_array_witness_of_list_work conversion_graph conversion_fractional))=102%nat.
Proof. vm_compute;reflexivity. Qed.
Definition conversion_missing_potential := FlowWitness [0%nat;1%nat;2%nat]
 [1#2;1#2;1#2] [3;2] [0;0;0] [0;0;0] 3.
Example conversion_bad_shape_no_allocation :
 flow_array_witness_of_list_work conversion_graph conversion_missing_potential=
 (None,FlowConversionWork 27 0 construction_zero).
Proof. vm_compute;reflexivity. Qed.
Example conversion_duplicate_columns_still_rejected :
 check_flow_indexed conversion_graph
 (FlowWitness [0%nat;0%nat;2%nat] [1#2;1#2;1#2] [3;2;0] [0;0;0] [0;0;0] 3)=false.
Proof. vm_compute;reflexivity. Qed.
Example conversion_empty_array_work :
 snd(count_array_of_list_work 0 ([]:list Q))=ArrayConstructionWork 2 0 0.
Proof. vm_compute;reflexivity. Qed.
