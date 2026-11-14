# Standalone ordering evidence, transport version 1

This is an experimental assembly traversal/termination certificate. It is not
WCET certificate format 3 and does not include timing, counts-to-flow or LP.

The producer accepts `--export FILE`. The checker-only executable accepts:

```
wcetac-assembly-order-verify SOURCE EVIDENCE COUNT_PCS [--initial REG LO HI] [--zero-flag 0|1] [--termination]
```

Source, counted sites, initial restrictions and requested termination status
are independent consumer inputs. Defaults cover all register values and both
zero flags. Both alternatives must occur exactly once in the expected order.
The checker validates each alternative and takes the maximum of checked bounds.
Evidence cannot substitute a narrower initial assumption. Exact source bytes
are embedded and compared, so even comment changes require regeneration.
The semantic profile identifier is `word32-ordering-v1`.

The line-oriented format starts with `WCETAC-ORDER-EVIDENCE-1` and the profile.
It contains hex-encoded original source, termination mode, counted sites,
explicit initial intervals and one evidence block per initial zero flag.
Each block contains value rows (PC, zero flag, optional signed/unsigned outcomes,
15 interval pairs), affine integer coefficients, PC offsets and upper bound,
then progress ranks and cap. All lists have explicit lengths. Saved flag tags
are -1 (unknown), 0 (false), 1 (true). No executable objects or OCaml Marshal
payloads are accepted. Arbitrary-precision integers retain exact arithmetic.
The codec enforces byte, list and numeral-size budgets and complete consumption.

The independently linked verifier contains only the extracted checker, the
transport codec and input/output wrapper. It contains no invariant iteration,
coefficient search or constraint solver. Successful decoding alone never
constitutes acceptance: the source checker recomputes semantic obligations.
The existing Rocq theorems apply to the decoded mathematical inputs. The text
codec, conversion and CLI assumption binding have not been mechanized; they
remain explicitly in the runtime trust boundary. This is not a new theorem
about arbitrary certificate bytes or a fully extracted verified frontend.
Decoder failures, mismatches and false evidence report `InvalidEvidence`.
The current byte wrapper also reports budget errors as `InvalidEvidence` with
an explicit reason; its error taxonomy is not the planned full WCET interface.
No linear-time bound is claimed for these list-based structures.

## Representation review

The numerical domain is the product of 15 signed Word32 interval abstractions.
A row additionally names a program point and describes saved comparison state:
a concrete zero outcome and optional signed/unsigned outcomes. Concretization
is `order_gamma`: interval containment and agreement with each known outcome.
A list denotes the union of its rows (`orders_gamma`); an empty list denotes no
represented states. Contradictory backward restrictions produce no alternative,
not unknown register contents. Unknown initial registers use top intervals.

CMP uses the existing calculated backward operand restrictions, splitting
interval environments into comparison segments (with a sign partition for
unsigned interpretation). Branches select those saved alternatives. Arithmetic
between CMP and a branch changes current register intervals while preserving
the saved comparison result. Reapplying the old comparison to a newly written
register would describe different semantics.

Consequently, intervals are the numerical abstraction, but the whole checker
state is not just one interval environment: it includes finite comparison
information and a collecting representation. Those components are explicit
in the certificate, not concealed in producer callbacks. Merging alternatives
can lose precision; removing saved labels cannot be justified as a mere storage
change. This reuses the existing backward/calculational proofs and does not
claim equivalence to the entire thesis Control datatype or a new full-domain
Galois-connection theorem. No domain representation was changed in this step.

## Regression coverage and precision

`test_assembly_order_evidence.py` generates evidence and invokes an isolated copy
of the checker executable. It accepts valid nonleast value annotations, larger
valid bounds and nonminimal ranks. It rejects changed source and assumptions,
missing initial alternatives, missing invariants, insufficient bounds, false
ranks, bad coefficients, invalid encodings, truncated and trailing input.

The producer now tries a constant potential (empty coefficient vector) before
register candidates. This gives bound 2 to the unconstrained two-instruction
example. It remains first-success search, not bound minimization; soundness does
not assert optimality. The constant candidate counts against the candidate
budget. None of these changes alter the extracted acceptance definitions.


## Nested constant-reset milestone

The current affine representation already handles the demonstrated nested loop:
three outer iterations and an inner counter reset to five. A witness uses
`5*r0 + r1 + offset(PC)`, with offset zero at the outer entry and -5 throughout
the inner body and outer decrement. Reset increases r1 by five, balanced by the
change of offset; the outer decrement pays for the next reset. Counting the
inner decrement gives bound 15. Checked progress ranks cover other transitions.

The producer adds coefficient proposals derived from positive magnitudes of
supported ADD/SUB immediates. It tries distinct referenced register pairs with
coefficients `(k,1)` or `(k,-1)`, after single-register proposals and before the
older small pairs. These are untrusted hints, not inferred loop capacities or
assumptions about execution counts. Every candidate still passes the existing
local Word32 effect inequalities. The overall candidate budget remains 256 by
default; coefficients and loop shape are not guaranteed complete.

`AssemblyOrderNestedTests.v` supplies evidence directly, proves acceptance for
both initial zero flags, and instantiates `order_source_total_sound`. It checks
rejection of bound 14, outer coefficient 4, omitted initial/reset coverage, and
missing progress ranks. Executable tests include outer intervals up to one
million and independent export/replay with mutated nested evidence.

No new location-dependent coefficient field is necessary for this milestone,
so neither semantic admission nor transport version changes. The checker has
always admitted arbitrary integer affine coefficients. Location-dependent
coefficients, general nested resets, input-dependent products, and polynomial
potentials remain later work. This result does not claim general nested-loop
inference. The value invariant, count argument and progress argument stay
separate, and no loop traversal bound controls fixed-point iteration.


## Version 2: coefficients selected by program location

`--location-potential` selects a new, independently proved checker instance.
Its potential is `eval(forms[PC], registers) + offset(PC)`. The exported header
is `WCETAC-ORDER-EVIDENCE-2`; each alternative adds a list of `(PC, coefficient
vector)` entries after its value rows and before the legacy global terms field.
That legacy field must be empty in version 2. Missing locations denote the zero
form; duplicate locations use the first match, consistently with the extracted
lookup. All listed forms are checked for supported register identities.
Version 1 remains readable and continues to use its original checker. Relabelling
a version-2 payload as version 1 is rejected. The semantic machine profile and
independent-input binding remain unchanged; only potential evidence changes.

`AssemblyLocationEffects` reuses the old Word32 instruction-effect bound for
the source-location form. It then bounds the normalized difference between
target and source forms in each independently computed successor interval
state. Thus identical coefficients cancel, and a newly included register can
use its post-reset value. All matching effects/successors are checked. The
kernel computes these effects; evidence supplies no trusted transformer results.
`AssemblyLocationPotential` proves nonnegativity and the local amortization
inequality, then applies the existing generic prefix-count theorem.
`AssemblyLocationTermination` composes with the existing uncounted progress
ranks. Separate source-count and source-total theorems use the existing parsed
source correspondence and quantify over arbitrary supplied evidence.

For `nested-reset.s`, the entry at PC zero uses `5*r0`; after resetting r1 to
five the inner region uses `5*r0+r1`, with offset -5. The incoming value of r1
can therefore be top. The checked upper bound remains 15 for r0=3 and r2=0.
`AssemblyLocationTests` checks this certificate for both initial zero flags and
instantiates the source termination theorem. It rejects an entry form that
incorrectly includes unknown r1, an understated bound and missing value coverage.

The untrusted producer proposes removing the overwritten register from a
candidate form immediately before cross-register ADD/SUB assignments, then solves
offset constraints as before. This restricted heuristic does not establish
completeness for arbitrary resets or nested loops. The checker accepts arbitrary
valid location-dependent integer coefficient vectors. General input-dependent
products and polynomial potentials remain outside this step. No value domain,
backward filtering rule or invariant convergence procedure is changed.

The new runtime regression with a reset that wraps Word32 expects bound 3:
its inner body executes once per outer iteration after the reset becomes
negative. This explicitly tests modular behavior rather than treating the
reset as mathematical-integer addition.

## Specialized symbolic product checker

From the checkout root:

```sh
./wcetac-assembly-product-bound examples/assembly-counts/nested-input.s 1 3 1 5
python3 examples/assembly-counts/check-product.py
```

This proves termination and bound 15 on visits to address 4 for the recognized
reset-loop source. The exact count for each execution is initial(r0)*initial(r2).
Arguments specify positive signed Word32 ranges for r0 and r2; other registers
and flags are unconstrained. An optional final argument supplies a bound to check.
This specialized theorem-based route does not consume v1/v2 affine certificates
and is not a general polynomial inference procedure. See `formal/PRODUCT_BOUNDS.md`
(from the checkout root) for the proof boundary.
