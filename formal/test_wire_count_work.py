#!/usr/bin/env python3
"""Check count witness record parsing and structural work."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-count-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireCountWork CollectingCertificateWire.
Extraction Language OCaml.
Extraction "count_list.ml" read_count_witness_work collecting_read_count_witness.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun (tokens,expected_work,accepted) ->
   let input = List.map z tokens in
   let (result,work) = Count_list.read_count_witness_work input in
   assert (result = Count_list.collecting_read_count_witness input);
   assert ((result <> None) = accepted && eq_big_int work (z expected_work)))
   [([2;1;3;1;0;1;3;9],28,true);([0;0],9,true);
    ([1;-1],7,false);([2;0;0;0],19,true)];
 print_endline "Count witness record: nested rows and malformed lengths checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
