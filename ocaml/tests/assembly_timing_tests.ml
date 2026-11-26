(* SPDX-License-Identifier: BSD-3-Clause *)
open Assembly_timing
let z = Big_int_Z.big_int_of_int
let checks = ref 0
let require name test = if not test then failwith name else incr checks
let input = timing_test_input
let counts = timing_test_counts
let timing = timing_test_certificate
let check c t = assembly_timing_check input c t
let () =
  (match check counts timing with
   | CollectingAccepted b -> require "joint time six" (Big_int_Z.eq_big_int b.qnum (z 6) && Big_int_Z.eq_big_int b.qden (z 1))
   | _ -> failwith "valid joint certificate");
  require "count one" (Big_int_Z.eq_big_int counts.timing_count_upper (z 1));
  require "count checked independently" (timing_count_check input counts);
  require "understated count" (check {counts with timing_count_upper=z 0} timing = CollectingInvalidEvidence);
  require "missing value row" (check {counts with timing_count_rows=[List.hd counts.timing_count_rows]} timing = CollectingInvalidEvidence);
  require "wrong selected site charge" (check {counts with timing_count_forms=[]} timing = CollectingInvalidEvidence);
  require "missing timing coverage" (check counts {timing with collecting_finite_coverage=[]} = CollectingInvalidEvidence);
  require "understated timing objective" (check counts {timing with collecting_finite_flow_witness=
    {timing.collecting_finite_flow_witness with flow_claimed={qnum=z 0;qden=z 1}}} = CollectingInvalidEvidence);
  Printf.printf "PASS %d assembly timing checks\n" !checks
