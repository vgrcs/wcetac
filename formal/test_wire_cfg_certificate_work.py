#!/usr/bin/env python3
"""Check complete CFG certificate transport accounting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-cfg-certificate-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireCfgCertificateWork CfgCertificateWire CfgCertificateWireTests WireCfgPacketWork CfgBoundWire CfgBoundWireTests LRBoundWire.
Extraction Language OCaml.
Extraction "count_list.ml" cfg_decode_certificate_tokens_work cfg_decode_certificate_tokens cfg_certificate_tokens cfg_wire_fixture cfg_decode_packet_tokens_work cfg_decode_packet_tokens cfg_lr_decode_packet_tokens_work cfg_lr_decode_packet_tokens cfg_packet_tokens cfg_lr_packet_tokens cfg_bound_fixture.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let packet = Count_list.cfg_packet_tokens Count_list.cfg_bound_fixture in
 let lr_packet = Count_list.cfg_lr_packet_tokens Count_list.cfg_bound_fixture in
 List.iter (fun tokens ->
   let result,work = Count_list.cfg_decode_packet_tokens_work tokens in
   assert (result = Count_list.cfg_decode_packet_tokens tokens);
   assert (le_big_int work (z (285 * List.length tokens + 453)));
   let result,work = Count_list.cfg_lr_decode_packet_tokens_work tokens in
   assert (result = Count_list.cfg_lr_decode_packet_tokens tokens);
   assert (le_big_int work (z (285 * List.length tokens + 453))))
   [packet; lr_packet; packet @ [z 42]; lr_packet @ [z 42]; []];
 let fixture = Count_list.cfg_certificate_tokens Count_list.cfg_wire_fixture in
 let check tokens =
   let result,work = Count_list.cfg_decode_certificate_tokens_work tokens in
   assert (result = Count_list.cfg_decode_certificate_tokens tokens);
   assert (le_big_int work (z (285 * List.length tokens + 440))) in
 check fixture;
 check (fixture @ [z 42]);
 List.iter (fun xs -> check (List.map z xs))
   [[]; [42;3;2]; [57434343;2;2]; [57434343;3;1];
    [57434343;3;2;0;1000000000]];
 let rec prefixes acc = function
 | [] -> check (List.rev acc)
 | x::xs -> check (List.rev acc); prefixes (x::acc) xs in
 prefixes [] fixture;
 let rec corrupt prefix = function
 | [] -> ()
 | x::xs -> check (List.rev_append prefix (z (-999)::xs)); corrupt (x::prefix) xs in
 corrupt [] fixture;
 print_endline "Complete CFG parser: roundtrip, every truncation, field corruption, version, trailing input and length bounds checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
