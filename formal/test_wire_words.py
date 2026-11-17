#!/usr/bin/env python3
"""Check linear tokenizer extraction on long tokens."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-words-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlString.
From WcetProof Require Import WireWordWorkTests.
Extraction Language OCaml.
Extraction "count_list.ml" words_scaling.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun n ->
   let ((words,chars),work) = Count_list.words_scaling (z n) in
   assert (eq_big_int words (z (if n = 0 then 0 else 1)));
   assert (eq_big_int chars (z n));
   assert (eq_big_int work (z (4*n+1)))) [0;1;32;1024;8192];
 print_endline "Tokenizer extraction: long-token work is 4*n+1."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
