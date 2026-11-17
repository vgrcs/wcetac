#!/usr/bin/env python3
"""Check detailed invariant accounting against actual extracted callback visits."""
import argparse
from pathlib import Path
import subprocess
import tempfile


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("proofs", type=Path)
    args = parser.parse_args()
    with tempfile.TemporaryDirectory(prefix="wcetac-invariant-detailed-") as directory:
        out = Path(directory)
        (out / "Extract.v").write_text('''
From Stdlib Require Import Extraction ExtrOcamlBasic ExtrOcamlNatBigInt.
From WcetProof Require Import InvariantDetailedWork InvariantResult InvariantResultWork.
Extraction Language OCaml.
Extraction "count_list.ml" invariant_detailed check_invariant_result check_invariant_result_work local_work_units.
''')
        (out / "test.ml").write_text('''
open Big_int_Z
let z = big_int_of_int
let () =
 List.iter (fun count ->
   let init = ref 0 and admit = ref 0 and step = ref 0 and incl = ref 0 in
   let ops = { Count_list.initial_annotation = (fun _ -> incr init; z 0);
     annotation_admitted = (fun _ -> incr admit; true);
     annotation_included = (fun x y -> incr incl; eq_big_int x y);
     derived_successors = (fun _ _ -> incr step; Some [Some (z 0)]) } in
   let evidence = { Count_list.annotation_count = z count; entry_reference = z 0;
     annotation_at = (fun _ -> Some (z 0));
     coverage_at = (fun _ -> Some [Some (z 0)]) } in
   let result,work = Count_list.invariant_detailed ops () evidence in
   assert (result = Count_list.InvariantValid);
   assert (!init = 1 && !admit = count && !step = count && !incl = count + 1);
   assert (eq_big_int work.Count_list.local_rows (z count));
   assert (eq_big_int work.Count_list.local_references (z count));
   assert (eq_big_int work.Count_list.local_lookups (z (1 + 3*count)));
   assert (eq_big_int (Count_list.local_work_units work) (z (3+8*count)));
   assert (result = Count_list.check_invariant_result ops () evidence);
   assert (eq_big_int work.Count_list.local_rows (snd (Count_list.check_invariant_result_work ops () evidence)));
   step := 0;
   let unsupported = { ops with Count_list.derived_successors = (fun _ _ -> incr step; None) } in
   let result,work = Count_list.invariant_detailed unsupported () evidence in
   assert (result = Count_list.InvariantUnsupported && !step = 1);
   assert (eq_big_int work.Count_list.local_rows (z 1))) [1;2;32;1000];
 print_endline "Invariant accounting: callback visits, one pass, row compatibility and unsupported-transfer stop checked."
''')
        subprocess.run(["rocq", "c", "-Q", str(args.proofs.resolve()),
                        "WcetProof", "Extract.v"], cwd=out, check=True)
        subprocess.run(["ocamlfind", "ocamlopt", "-package", "zarith", "-linkpkg",
                        "count_list.mli", "count_list.ml", "test.ml", "-o", "check"],
                       cwd=out, check=True)
        subprocess.run([str(out / "check")], check=True)


if __name__ == "__main__":
    main()
