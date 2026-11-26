# Selected journal companions

Read the [journal](../journal/article.pdf), then the
[worked example](../../audit/2026-11-26/presentation-example/WALKTHROUGH.pdf).
The example's dated directory owns its source, figures, certificates and replay
provenance; it is not duplicated here.

- [Fixpoint calculation and validation](fixpoint/fixpoint-calculation-validation.pdf):
  semantic domains, invariant calculation and immutable checking. See its
  [scope](fixpoint/CURRENT-SCOPE.txt) before interpreting historical status claims.
- [Capacitated flows](flows/capacitated-flows.pdf): mathematical LP, strong-duality,
  TU and exact-certificate foundations. See its [scope](flows/CURRENT-SCOPE.txt).

The [selection evaluation](../auxiliary/READING-GUIDE.txt) explains why other
reports remain historical and why TR2/TR6 are candidates for focused updates.
Essential theorem assumptions remain in the journal, not only in companions.

Build: `python3 scripts/build_companions.py` from the repository root.
Generated files go to `build/paper/companions/`. The PDFs beside these sources
are retained reviewed artifacts, not automatically replaced by a local build.
