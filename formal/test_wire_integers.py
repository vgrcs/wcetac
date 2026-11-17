#!/usr/bin/env python3
"""Check integer-list extraction and conversion invocation accounting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-integers-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireIntegerWork.
Extraction Language OCaml.
Extraction "count_list.ml" wire_integers_work wire_integers_calls.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let (result,work) = Count_list.wire_integers_calls [['1';'2'];['-';'3'];['0']] in
 assert (result = Some [z 12;z (-3);z 0] && eq_big_int work (z 7));
 let (result,work) = Count_list.wire_integers_calls [['x'];['1'];['2']] in
 assert (result = None && eq_big_int work (z 7));
 let calls = ref 0 in
 let convert word = incr calls; ((if word = ['x'] then None else Some (z 1)),z 4) in
 let (result,work) = Count_list.wire_integers_work convert [['x'];['1'];['2']] in
 assert (result = None && !calls = 3 && eq_big_int work (z 16));
 print_endline "Integer traversal: invalid prefix still counts all conversion calls."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
