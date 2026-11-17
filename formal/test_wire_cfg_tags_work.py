#!/usr/bin/env python3
"""Check current CFG tag and coverage-table parser work."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-wire-cfg-tags-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt ExtrOcamlZBigInt ExtrOcamlString.
From WcetProof Require Import WireCfgTagsWork CfgCertificateWire CollectingCertificateWire.
Extraction Language OCaml.
Extraction "count_list.ml" cfg_read_bool_work cfg_read_flag_work cfg_read_reference_work cfg_read_coverage_work cfg_read_bool cfg_read_flag collecting_read_option_nat.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun tag ->
   let input = [z tag;z 9] in
   assert (fst (Count_list.cfg_read_bool_work input) = Count_list.cfg_read_bool input);
   assert (fst (Count_list.cfg_read_flag_work input) = Count_list.cfg_read_flag input);
   assert (fst (Count_list.cfg_read_reference_work input) = Count_list.collecting_read_option_nat input))
   [-100;-2;-1;0;1;2;100];
 let (result,work) = Count_list.cfg_read_coverage_work (List.map z [2;2;-1;0;0;9]) in
 assert (result = Some([[None;Some(z 0)];[]],[z 9]) && eq_big_int work (z 21));
 let (result,work) = Count_list.cfg_read_coverage_work (List.map z [1;1;-2]) in
 assert (result = None && eq_big_int work (z 10));
 print_endline "CFG tags and nested coverage tables preserve accepted and malformed results."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
