#!/usr/bin/env python3
"""Check sequential parser composition and failure short-circuiting."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-composition-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireParserComposition WireParserWork.
Extraction Language OCaml.
Extraction "count_list.ml" pbind_work read_z_work read_many_work read_list_work.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 let calls = ref 0 in
 let next _ input = incr calls; Count_list.read_z_work input in
 let (result,work) = Count_list.pbind_work Count_list.read_z_work next [z 4;z 5;z 6] in
 assert (result = Some (z 5,[z 6]) && !calls = 1 && eq_big_int work (z 3));
 calls := 0;
 let (result,work) = Count_list.pbind_work Count_list.read_z_work next [] in
 assert (result = None && !calls = 0 && eq_big_int work (z 2));
 calls := 0;
 let element input = incr calls; Count_list.read_z_work input in
 let (result,work) = Count_list.read_many_work (z 1000000000) element [z 4] in
 assert (result = None && !calls = 2 && eq_big_int work (z 4));
 let nested = Count_list.read_list_work (Count_list.read_list_work Count_list.read_z_work) in
 let (result,work) = nested [z 2;z 0;z 1;z 7] in
 assert (result = Some ([[];[z 7]],[]) && eq_big_int work (z 16));
 let (result,_) = nested [z 2;z 0] in
 assert (result = None);
 print_endline "Sequential, repeated and nested parser composition preserves suffix and skips failed continuation."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
