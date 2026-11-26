(* SPDX-License-Identifier: BSD-3-Clause; see formal/LICENSE.
   UNTRUSTED assembly-profile front end. Source parsing/loading happens in
   extracted code. Canonical typed tokens bind the resulting program; model
   tokens preserve the independent source-layout and local-memory contract.
   The separate consumer independently repeats decoding and evidence checks. *)
open Assembly_consumer
open Collecting_producer_core

let () =
  try
    if Array.length Sys.argv <> 5 then
      unknown "usage: wcetac-assembly-producer SOURCE MODEL CERTIFICATE MAX_ANNOTATIONS";
    let maximum = try int_of_string Sys.argv.(4)
      with Failure _ -> unknown "MAX_ANNOTATIONS must fit a positive native integer" in
    if maximum <= 0 || maximum >= Sys.max_array_length then
      unknown "MAX_ANNOTATIONS exceeds the producer array range";
    let program = chars (read_file Sys.argv.(1)) in
    let model = chars (read_file Sys.argv.(2)) in
    let independent = match collecting_assembly_decode_inputs program model with
      | NumericInputDecoded input -> input
      | NumericInputInvalid -> invalid "malformed independent program/model input"
      | NumericInputUnsupported -> unknown "unsupported independent program/model profile"
    in
    let certificate = produce independent maximum in
    let bound = self_check independent certificate in
    let packet = { collecting_packet_program_tokens = collecting_program_tokens independent.collecting_input_program;
                   collecting_packet_model_tokens = tokens model;
                   collecting_packet_certificate = certificate } in
    let encoded = collecting_assembly_certificate_tokens packet in
    write_tokens_atomic Sys.argv.(3) encoded;
    Printf.printf "GENERATED untrusted assembly collecting evidence: bound=%s/%s annotations=%d edges=%d\n"
      (B.string_of_big_int bound.qnum) (B.string_of_big_int bound.qden)
      (List.length certificate.collecting_finite_annotations)
      (List.length certificate.collecting_finite_count_graph.count_edges)
  with
  | Producer_invalid message -> Printf.eprintf "INVALID INPUT: %s\n" message; exit 1
  | Producer_unknown message -> Printf.eprintf "UNKNOWN: %s\n" message; exit 2
  | Sys_error message | Invalid_argument message | Failure message ->
      Printf.eprintf "UNKNOWN: %s\n" message; exit 2
  | Stack_overflow -> prerr_endline "UNKNOWN: producer stack exhausted"; exit 2
  | Out_of_memory -> prerr_endline "UNKNOWN: producer memory exhausted"; exit 2
