#!/usr/bin/env python3
"""Check composed tokenization and integer conversion traversal."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-decode-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireDecodeWork.
Extraction Language OCaml.
Extraction "count_list.ml" wire_decode_work wire_decode_calls.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let (result,work) = Count_list.wire_decode_calls ['1';'2';' ';'-';'3'] in
 assert (result = Some [z 12;z (-3)] && eq_big_int work (z 23));
 let (result,work) = Count_list.wire_decode_calls ['x';' ';'2'] in
 assert (result = None && eq_big_int work (z 15));
 let calls = ref 0 in
 let convert word = incr calls; ((if word = ['x'] then None else Some (z 1)),z 4) in
 let (result,work) = Count_list.wire_decode_work convert ['x';' ';'2'] in
 assert (result = None && !calls = 2 && eq_big_int work (z 21));
 print_endline "Composed decoding: valid and malformed input costs preserved."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
