(* SPDX-License-Identifier: BSD-3-Clause *)
open Assembly_capacity
let z = Big_int_Z.big_int_of_int
let checks = ref 0
let require name test = if not test then failwith name else incr checks
let input = timing_test_input
let counts = timing_test_counts
let timing = capacity_test_discarded_fields
let check c t = assembly_capacity_check input c t
let () =
  (match check counts timing with
   | CollectingAccepted b -> require "derived capacities yield six" (Big_int_Z.eq_big_int b.qnum (z 6) && Big_int_Z.eq_big_int b.qden (z 1))
   | _ -> failwith "valid capacity certificate");
  require "old counter rows absent" (timing.collecting_finite_count_witness.count_rows=[]);
  require "old supplied capacities unusable" (List.for_all (fun e -> Big_int_Z.sign_big_int e.flow_capacity < 0) timing.collecting_finite_flow_graph.flow_edges);
  require "understated count" (check {counts with timing_count_upper=z 0} timing = CollectingInvalidEvidence);
  require "incomplete site coverage" (check {counts with timing_count_sites=[]} timing = CollectingInvalidEvidence);
  require "missing value row" (check {counts with timing_count_rows=[List.hd counts.timing_count_rows]} timing = CollectingInvalidEvidence);
  require "missing timing coverage" (check counts {timing with collecting_finite_coverage=[]} = CollectingInvalidEvidence);
  require "understated timing objective" (check counts {timing with collecting_finite_flow_witness=
    {timing.collecting_finite_flow_witness with flow_claimed={qnum=z 0;qden=z 1}}} = CollectingInvalidEvidence);
  require "wrong graph endpoint" (check counts {timing with collecting_finite_flow_graph=
    {timing.collecting_finite_flow_graph with flow_exit=z 0}} = CollectingInvalidEvidence);
  Printf.printf "PASS %d assembly capacity checks\n" !checks
