#!/usr/bin/env python3
"""Check memory certificate transport accounting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-memory-certificate-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireMemoryCertificateWork WireMemoryPacketWork MemoryPipelineCertificateWire MemoryPipelineBoundWire MemoryPipelineFiniteTests LRBoundWire.
Extraction Language OCaml.
Definition fixture := MemoryBoundPacket nil nil memory_finite_empty_certificate.
Extraction "count_list.ml" memory_read_cell_work memory_read_cell memory_read_certificate_work memory_read_certificate memory_certificate_body_tokens memory_finite_empty_certificate memory_decode_packet_tokens_work memory_decode_packet_tokens memory_lr_decode_packet_tokens_work memory_lr_decode_packet_tokens memory_packet_tokens memory_lr_packet_tokens fixture.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let fixture = Count_list.memory_certificate_body_tokens Count_list.memory_finite_empty_certificate in
 let check tokens =
   let result,work = Count_list.memory_read_certificate_work tokens in
   assert (result = Count_list.memory_read_certificate tokens);
   assert (le_big_int work (z (298 * List.length tokens + 443))) in
 check fixture; check (fixture @ [z 42]);
 let rec prefixes acc = function
 | [] -> check (List.rev acc)
 | x::xs -> check (List.rev acc); prefixes (x::acc) xs in
 prefixes [] fixture;
 let rec corrupt prefix = function
 | [] -> ()
 | x::xs -> check (List.rev_append prefix (z (-999)::xs)); corrupt (x::prefix) xs in
 corrupt [] fixture;
 List.iter (fun tokens ->
   let tokens = List.map z tokens in
   assert (fst (Count_list.memory_read_cell_work tokens) = Count_list.memory_read_cell tokens))
   [[0]; [1; -10; 10]; [2]; [1; 0]; []];
 let packet = Count_list.memory_packet_tokens Count_list.fixture in
 let lr_packet = Count_list.memory_lr_packet_tokens Count_list.fixture in
 List.iter (fun tokens ->
   let result,work = Count_list.memory_decode_packet_tokens_work tokens in
   assert (result = Count_list.memory_decode_packet_tokens tokens);
   assert (le_big_int work (z (298 * List.length tokens + 460)));
   let result,work = Count_list.memory_lr_decode_packet_tokens_work tokens in
   assert (result = Count_list.memory_lr_decode_packet_tokens tokens);
   assert (le_big_int work (z (298 * List.length tokens + 460))))
   [packet; lr_packet; packet @ [z 42]; lr_packet @ [z 42]; []];
 print_endline "Memory certificate parser: every truncation, corrupted fields, cells and local/LR envelopes checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
