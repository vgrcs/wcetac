(* SPDX-License-Identifier: BSD-3-Clause *)
(* I/O only: decimal/rational/schema parsing and all component checks are
   extracted from Rocq.  A component success is never printed as certified WCET. *)
let read_all channel =
  let buffer = Buffer.create 4096 in
  let chunk = Bytes.create 4096 in
  let rec loop () =
    let n = input channel chunk 0 (Bytes.length chunk) in
    if n = 0 then Buffer.contents buffer
    else (Buffer.add_subbytes buffer chunk 0 n; loop ())
  in loop ()

let chars text =
  let result = ref [] in
  for i = String.length text - 1 downto 0 do
    result := text.[i] :: !result
  done;
  !result

let () =
  try
    if Array.length Sys.argv <> 1 then (
      prerr_endline "usage: wcetac-proof-components < component-evidence.txt";
      exit 2);
    match Kernel.check_component_bytes (chars (read_all stdin)) with
    | None ->
        print_endline "INVALID COMPONENT ENCODING";
        exit 1
    | Some result ->
        let report name valid =
          Printf.printf "%s=%s\n" name (if valid then "OK" else "INVALID")
        in
        report "LR_PARAMETERS" result.Kernel.lr_valid;
        report "COUNT" result.Kernel.counts_valid;
        report "CONTROL_PROGRESS" result.Kernel.progress_valid;
        report "COUNT_FLOW" result.Kernel.count_flow_valid;
        report "FLOW" result.Kernel.flow_valid;
        Printf.printf "COUNT_VISITS=%s\nCONTROL_VISITS=%s\nCOUNT_FLOW_VISITS=%s\nFLOW_EDGE_VISITS=%s\n"
          (Big_int_Z.string_of_big_int result.Kernel.count_visits)
          (Big_int_Z.string_of_big_int result.Kernel.control_visits)
          (Big_int_Z.string_of_big_int result.Kernel.count_flow_visits)
          (Big_int_Z.string_of_big_int result.Kernel.flow_edge_visits);
        if not (Kernel.components_valid result) then exit 1
  with
  | Sys_error message | Invalid_argument message | Failure message ->
      Printf.eprintf "UNKNOWN: %s\n" message; exit 2
  | Stack_overflow -> prerr_endline "UNKNOWN: runtime stack exhausted"; exit 2
  | Out_of_memory -> prerr_endline "UNKNOWN: runtime memory exhausted"; exit 2
