# Reproduce the manuscript and example

Run commands below from the repository root.

## Build the paper and check the explanatory data

```sh
python3 scripts/build_journal.py
python3 paper/journal/evidence/verify_example.py
```

The first command builds the LaTeX manuscript. The second checks exact rational
arithmetic and consistency of the supplied tables; it is not the semantic
certificate checker and does not establish a Rocq theorem.

To check manuscript file integrity, run `sha256sum -c ARTIFACT-MANIFEST.sha256`
from `paper/journal/`.

## Build the proofs and executable consumer

Follow [the proof build guide](../../formal/README.md), then activate that opam
switch and extract the standalone tools:

```sh
python3 formal/build_cfg_producer.py /tmp/wcetac-formal-build build/ocaml/cfg
```

Check the supplied source-bound LR certificate without an optimizer on PATH:

```sh
PATH=/nonexistent build/ocaml/cfg/wcetac-cfg-source-verify --lr \
  paper/journal/evidence/countdown.s \
  paper/journal/evidence/lr.model \
  paper/journal/evidence/lr.cert
```

Expected result: `PROFILE=cfg-assembly-lr-v3`, `CHECK_RESULT=Accepted`,
`ACCEPTED_BOUND=34/1`. This is the current evidence directory's example;
it must not be confused with the older 37/1 example in historical archives.

Generate and check new evidence using the [producer guide](../../formal/CFG_PRODUCER.md)
and [OCaml interfaces](../../ocaml/README.md). GLPK is required for production,
not independent validation.

The source build performs kernel, assumption and dependency checks according
to the build script. The extracted consumer additionally relies on its compiler,
runtime and I/O bindings. The original paper's historical measurements and
separately named proof archives are not reproduced by a document build.
