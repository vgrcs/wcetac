# Journal countdown example

The [paper](../../paper/journal/article.pdf) describes this source-bound LR
certificate. Publication PDFs are retained under `paper/`; LaTeX sources and
document build scripts are not distributed.

From the repository root, check the explanatory numerical data:

```sh
python3 examples/journal/verify_example.py
```

This checks arithmetic/table consistency, not machine semantics. After the
[proof build](../../formal/README.md) and [OCaml extraction](../../ocaml/README.md),
run the independent consumer:

```sh
PATH=/nonexistent build/ocaml/cfg/wcetac-cfg-source-verify --lr \
  examples/journal/countdown.s examples/journal/lr.model examples/journal/lr.cert
```

Expected result: `PROFILE=cfg-assembly-lr-v3`, `CHECK_RESULT=Accepted`,
`ACCEPTED_BOUND=34/1`. GLPK is not required for this check.

The recorded tables and negative-results file describe the supplied example;
they are not a fresh kernel replay. The consumer's guarantee retains its stated
machine/service assumptions and extraction/runtime trust boundary.
