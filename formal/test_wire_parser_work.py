#!/usr/bin/env python3
"""Check guarded token parser work and malformed-size rejection."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-parser-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireParserWork.
Extraction Language OCaml.
Extraction "count_list.ml" read_list_work read_z_work.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let (result,work) = Count_list.read_list_work Count_list.read_z_work [z 2;z 5;z 6;z 7] in
 assert (result = Some ([z 5;z 6],[z 7]) && eq_big_int work (z 9));
 let calls = ref 0 in
 let parser input = incr calls;
   match input with [] -> (None,z 4) | x::xs -> (Some (x,xs),z 4) in
 let (result,work) = Count_list.read_list_work parser [z 1000000000;z 5] in
 assert (result = None && !calls = 0 && eq_big_int work (z 3));
 let (result,work) = Count_list.read_list_work parser [z 2;z 5;z 6] in
 assert (result = Some ([z 5;z 6],[]) && !calls = 2 && eq_big_int work (z 15));
 print_endline "Guarded parser: huge lengths rejected without invoking element parser."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
