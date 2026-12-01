# Mathematical companion notes

These notes supplement the [journal](../journal/article.pdf). For the concrete
producer/checker example, use the journal's [evidence and replay instructions](../journal/ARTIFACT-REPRODUCTION.md).

- [Fixpoint calculation and validation](fixpoint/fixpoint-calculation-validation.pdf):
  domains, invariant calculation and immutable checking. Read its
  [scope](fixpoint/CURRENT-SCOPE.txt) alongside the journal's precise model.
- [Capacitated flows](flows/capacitated-flows.pdf): LP, strong duality,
  total unimodularity and exact certificate checking. See its
  [scope](flows/CURRENT-SCOPE.txt).

Build both notes with `python3 scripts/build_companions.py` from the repository
root. Generated output goes to `build/paper/companions/`. The retained PDFs are
supplied reference documents; mathematical assumptions remain explicit in the
journal and Rocq definitions.
