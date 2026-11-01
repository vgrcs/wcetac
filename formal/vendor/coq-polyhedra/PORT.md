# Coq-Polyhedra dependency subset

Upstream: https://github.com/Coq-Polyhedra/Coq-Polyhedra
Revision: `f8b8ce8ebf2516ea1ee4aa6385435204c04d0b5a`
License: CeCILL-B-V1; see the unmodified `LICENSE`, `COPYRIGHT.yaml`, and source headers. These files retain their upstream license, separately from the BSD project proofs.

This port targets Rocq 9.1.1 and MathComp 2.6.0. Its logical namespace is `WcetPolyhedra`. Compile in this order: `extra_misc`, `extra_matrix`, `inner_product`, `vector_order`, `row_submx`, `simplex`.

The reused results are `Simplex.boundedP_lower_bound` (feasible LP with an objective lower bound is bounded) and `Simplex.bounded_pointedP` (a bounded pointed LP has an optimal feasible basis). The inequalities are `A * x >= b`, with minimization of the inner product. Feasibility and pointedness are hypotheses; this library does not validate project certificates or supply machine semantics.

Port changes:

- Replace the old MathComp umbrella import with its 2.6 `boot`/`order` modules and make Stdlib imports explicit.
- Update renamed MathComp lemmas and adjust proofs to the current rewrite side-condition order.
- Replace obsolete additive/linear and finite subtype canonical packages with HB instances. Preserve the explicit prebasis, basis, and feasible-basis enumerations.
- Retain only three required helper lemmas in `extra_misc`; omit its unused finite-map dependency. Omit the unused orthogonal-complement section from `inner_product` and an old commented-out draft in `row_submx`.
- Use the current `bigD1_ord` column decomposition and explicit enumeration-index cancellation where old rewrites depended on default arguments.
- Add assumption reports for the two reused theorems. Both report `Closed under the global context`.

No theorem statement is weakened and no admitted proof or project axiom is added. The simplex development establishes mathematical existence; it is not imported into the executable consumer extraction.
