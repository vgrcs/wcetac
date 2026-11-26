# Actual value, register and flag domains

Read-only source audit, 19 November 2026. Sources are relative to
`revision-2026-11-19/wcetac-review/`. No formal source or manuscript was changed.

## 1. Main correction needed in the mathematical note

The current note's unbounded integer-interval example is not the project's
actual value domain. The actual architectural layer uses **signed Word32
intervals, exact control location and stored zero flag, optional stored signed
and unsigned comparison flags, and collecting alternatives of whole register
environments**. These facts are state invariants, not traversal-count evidence.

The mathematical note should display at least the word interval domain, the
register-environment construction, the flag meanings, one actual architectural
row, and its link to the integrated core annotation. It must distinguish the
semantic domain from raw endpoint records and finite lists of rows.

## 2. Signed-word interval domain: a genuine semantic insertion

Let

\[
 W=\{-2^{31},\ldots,2^{31}-1\},\qquad m=-2^{31},\quad M=2^{31}-1.
\]

For a raw endpoint record \([l,u]\), its meaning is always clipped to the
word universe:

\[
 \gamma_{\mathrm{ep}}([l,u])=\{x\in W\mid l\le x\le u\}.
\]

Thus an arbitrary record can be empty or have out-of-range endpoints.
Distinct records can denote the same set. The raw records with endpoint
comparison are **not** automatically the semantic complete lattice.

The clean mathematical carrier is

\[
 D_W=\{\varnothing\}\cup
 \{\{x\in W\mid l\le x\le u\}:m\le l\le u\le M\},
\]

ordered by set inclusion. Equivalently, it consists of the fixed points of
the word-interval closure operator

\[
 h(X)=\bigcap\{\gamma_{\mathrm{ep}}(a)\mid X\subseteq\gamma_{\mathrm{ep}}(a)\},
 \qquad X\subseteq W.
\]

Set \(\alpha_W=h\), \(\gamma_W(d)=d\), bottom empty and top \(W\).
Arbitrary joins are \(h(\bigcup_i d_i)\); arbitrary meets are
\(W\cap\bigcap_i d_i\), where the explicit \(W\) handles the empty
family. Then

\[
 \alpha_W(X)\subseteq d\iff X\subseteq\gamma_W(d),\qquad
 \alpha_W\gamma_W(d)=d.
\]

For nonempty finite-word sets, the closure is the usual minimum/maximum hull.
The proof-level closure does not enumerate the Word32 universe. The formal
presentation uses predicates and proves equality extensionally rather than
assuming a function-extensionality axiom.

**Exact formal locators:**

- `formal/theories/Word32.v`: `word_modulus`, `word_minimum`, `word_maximum`;
  `signed_interval`, `interval_well_formed`, `interval_gamma`, `interval_included`,
  `interval_join`; `interval_inclusion_sound`, `interval_join_left/right/least`.
- `formal/theories/WordIntervalDomain.v:11`: `interval_hull`.
- Same file:23: `word_interval_domain` (bounded, hull-closed predicate).
- Same file:28–50: `word_interval_le`, `word_interval_equiv`,
  `word_interval_alpha`, `word_interval_gamma`, `word_interval_adjunction`,
  `word_interval_alpha_sound`, `word_interval_alpha_best`, `word_interval_insertion`.
- Same file:55–75: `word_interval_bottom`, `word_interval_embed`,
  `word_interval_lift`, `word_interval_empty`, `word_interval_embed_order`.
- Same file:85–113: `word_interval_sup`/`word_interval_inf` and their universal
  property lemmas.
- Same file:116: `word_interval_join_adapter` requires both endpoint intervals
  to be well formed.
- Same file:141: `word_interval_transform_best` additionally requires that the
  concrete transformed set lies in \(W\).
- Same file:174: `word_interval_finite_adjunction` relates a finite supplied list
  of admitted words to an executable hull.
- Same file:203: `word_interval_endpoint_unique` requires normalized/well-formed
  optional endpoints; semantic equality alone is not raw-record equality.

### Endpoint order and normalization qualifications

The executable sufficient inclusion is
\(l_b\le l_a\land u_a\le u_b\). It is sound for arbitrary endpoint records.
Its equivalence with semantic inclusion is proved in
`word_interval_embed_order` only when the lower/source interval is well formed.
Do not silently use that equivalence for arbitrary empty records.

`AssemblyIntervalDomain.v:11`, `assembly_interval_normalize_exact`, proves that
clipping a raw record to \([m,M]\), with `None` for an empty result, preserves
its word meaning. `assembly_interval_normalized_wf` proves well-formedness of
a successful normalized result. These adapters do not assert that every
existing row has already been normalized at every call site.

## 3. Register environments and exact control keys

Let \(G=\{0,\ldots,14\}\). These are the regular general-purpose register
keys in this profile. Register aliases share their canonical key: e.g.
`SP` and `R13` denote one semantic location. Program counter key 15 and CPSR
key 16 are not ordinary coordinates of this value invariant.

The semantic register-box construction is

\[
 D_{\mathrm{reg}}=D_W^G,\qquad
 \gamma_{\mathrm{reg}}(\rho)=
 \{r\in W^G\mid\forall k\in G:r(k)\in\rho(k)\}.
\]

Its precision order, joins and meets are componentwise. The natural abstraction
of a concrete set \(X\subseteq W^G\) is

\[
 \alpha_{\mathrm{reg}}(X)(k)
 =\alpha_W(\{r(k)\mid r\in X\}).
\]

The componentwise adjunction proves
\(\alpha_{\mathrm{reg}}(X)\sqsubseteq\rho\iff
 X\subseteq\gamma_{\mathrm{reg}}(\rho)\).
This is a short mathematical lifting that can be proved directly in the note;
there is not a separately named full register-product adjunction declaration
in the files inspected here. It is **not automatically an insertion** on the
unreduced product: a vector with one empty component and other nonempty
components denotes the empty set, so reabstraction gives all-bottom. A quotient
or reduction identifying all such empty vectors is needed for an insertion.

The executable base row is a triple \(a=(p,\rho,z)\), where \(p\in\mathbb Z\)
is exact, \(z\in\{\mathsf f,\mathsf t\}\) is an exact saved zero flag, and
\(\rho\) maps keys to raw signed intervals. Its concrete meaning is

\[
 \gamma_V(p,\rho,z)=
 \{(p',r,z')\mid p'=p,\ z'=z,
      \ \forall k<15:r(k)\in\gamma_{\mathrm{ep}}(\rho(k))\}.
\]

The formal register file is a total function from natural numbers, but the
concretization constrains only keys below 15. Restricting to \(W^G\) in the
mathematical explanation is therefore an observational projection; do not
claim equality of all uninterpreted register-file coordinates.

**Locators:** `RegisterIdentity.v`, `canonical_register`, `register_key`,
`register_file`, `register_read`, `register_write` and alias lemmas;
`AssemblyValueSemantics.v`, `loop_regular`, `loop_state`;
`AssemblyValues.v:9–16`, `value_state`, `value_gamma`.

### Row inclusion and joining

`AssemblyValueAnalysis.v:9–20` defines `value_same`, `value_included` and proves
`value_included_sound`. Inclusion checks equality of the PC and saved zero
flag, then endpoint inclusion at all 15 regular keys. This is a sufficient
semantic inclusion test, not an automatic complete decision procedure for
arbitrary empty or redundant rows.

`value_merge` joins or widens coordinates **while retaining the first row's
PC and flag**. Its right-input containment theorem `value_merge_right` at
line 136 needs `value_same a b=true`; merging arbitrary control keys would
not be sound. A finite list denotes union (`values_gamma`), not one merged
box. `value_insert` merges only matching PC/zero keys.

## 4. Stored signed and unsigned flags

The additional executable flag carrier is

\[
 B^\sharp=\{\mathsf f,\mathsf t,\top_B\},\qquad
 \gamma_B(\mathsf f)=\{\mathsf f\},\quad
 \gamma_B(\mathsf t)=\{\mathsf t\},\quad
 \gamma_B(\top_B)=\{\mathsf f,\mathsf t\}.
\]

Here `Some false`, `Some true`, `None` represent these three elements.
**`None` means unknown/top, not bottom.** Both exact booleans are below top;
they are incomparable. Equal booleans join to themselves and unequal ones
join to top. This three-element carrier has no bottom and is not a complete
lattice. A semantic completion \(\mathcal P(\{\mathsf f,\mathsf t\})\)
has the additional empty element; if used for explanatory lifting, say
explicitly that the executable optional flag represents only its nonempty
elements. An empty collection of rows can express unreachable states.

The actual ordered architectural row is

\[
 v=(p,\rho,z,b_s,b_u),\qquad
 \gamma_O(v)=\{(p',r,z',s,u)\mid
 (p',r,z')\in\gamma_V(p,\rho,z),\
 s\in\gamma_B(b_s),\ u\in\gamma_B(b_u)\}.
\]

Exact zero and possibly unknown signed/unsigned flags are different choices
in this implementation, not one uniform three-flag domain. `order_included`
checks `value_included` and sufficient inclusion of both optional flags.
The declarations establish sound inclusion, not a full row-lattice structure
or a best abstraction of arbitrary architectural state sets.

**Locators:** `AssemblyOrderValues.v:8–16` (`order_flag_gamma`,
`order_flag_choices`, `order_classify`); :44–49 (`order_value`, `order_gamma`);
`AssemblyOrderInvariant.v:8–20` (`order_flag_included`, `order_included` and
soundness); :27 (`orders_gamma`), the union interpretation of a row list.

## 5. The transformers are more than a count-inference device

### Modular arithmetic

`Word32.v` defines
\(\operatorname{wrap}(x)=((x-m)\bmod 2^{32})+m\).
For ADD/SUB immediate, `AssemblyValues.v:19` computes a sound `value_shift` of
the source interval and writes it to the destination register. It uses
`machine_range` on shifted endpoints; a range spanning multiple wrap buckets
is covered by \(W\). The stored zero flag is preserved by these operations.
`value_shift_sound` proves containment; `AssemblyIntervalDomain.v:31`,
`assembly_interval_shift_sound`, compares the result against the semantic
best transformer by an inequality. Do not replace this result by equality
without the extra proof and conditions.

### Backward guard restriction and collecting alternatives

`value_clip` intersects an endpoint interval with a target range. Its exact
meaning is proved in `AssemblyBackward.v:11`, `backward_interval_exact`:

\[
 \gamma(\operatorname{clip}(a,l,u))
 =\gamma_{\mathrm{ep}}(a)\cap[l,u].
\]

`backward_register_exact` (:43) lifts that operation to a supported register
operand. `backward_condition_exact` (:108) handles the less/equal/greater
comparison segments. The image/preimage adjunction is explicitly proved in
`backward_operand_adjunction` (:166). These exact guard operations should be
distinguished from the merely sound general forward arithmetic result.

CMP splits whole environments into comparison alternatives. The ordering
extension additionally partitions the compared value into negative and
nonnegative word bands (`order_compare_segments_exact`,
`AssemblyOrderValues.v:95`). It classifies saved signed/unsigned results for
each segment. Later non-flag-setting writes transform the retained
environment and preserve the saved flags. Branches inspect those saved flags,
not a stale expression reevaluated on newly written register values.

`value_successors_sound` (`AssemblyValues.v:110`) and
`order_successors_sound` (`AssemblyOrderValues.v:121`) cover every successful
concrete step when the corresponding abstract generator succeeds.
The local progress theorems at :167 and :150 are separate declarations.

### A small faithful non-count example

Start with \(r_0\in[-1,1]\) and execute CMP \(r_0,0\). Among the
collected alternatives are:

| Compared value | Saved zero | Saved signed-less | Saved unsigned-less |
|---|---|---|---|
| \(r_0=0\) | true | false | false |
| \(r_0=-1\) | false | true | false |
| \(r_0=1\) | false | false | false |

Execute the non-flag-setting ADD \(r_0,r_0,1\). The second alternative now
has \(r_0=0\) but retains zero=false and signed-less=true. A later branch
uses these saved flags. Recomputing zero or signed-less from the current
register value would change the semantics. This example demonstrates why
the domain must include control/flag information and collecting alternatives;
it contains no traversal-count reasoning.

## 6. Integrated CFG rows are a coherent combination

`CfgLocalClosure.v:10` defines
`cfg_annotation = order_value * collecting_finite_core`.
For an architectural row \(v\), collecting-core annotation \(c^\sharp\),
concrete architectural state \(s\) and concrete machine core \(c\), its
meaning is

\[
 \gamma_{\mathrm{CFG}}(v,c^\sharp)(s,c)
 \iff\gamma_O(v)(s)\land\gamma_{\mathrm{core}}(c^\sharp)(c)
      \land\forall k<15:\operatorname{reg}_s(k)=\operatorname{reg}_c(k).
\]

The final conjunct is necessary coherence between two descriptions of the
same registers. This is not a Cartesian product of arbitrary independent
architectural and core states.

`cfg_annotation_included` (:18) checks inclusion of both components;
`cfg_annotation_included_contains` (:53) preserves the coherence-constrained
meaning. `cfg_local_interface` (:35) uses the collecting core's capacity
admission test. Do not add an unlocated hypothesis that all architectural raw
endpoint records are globally canonical merely because normalization adapters
exist.

The actual invariant concretization in `CfgCheckedInvariant.v:12` is

\[
 \Gamma(a)(s,c)\iff
 \gamma_{\mathrm{CFG}}(a)(s,N(c))\land\operatorname{fresh}(c).
\]

Thus occurrence normalization and freshness are part of the represented-state
relation. `cfg_checked_successors_contains` (:38), `cfg_checked_prefixed`
(:71) and `cfg_checked_reachability` (:81) apply this relation to successful
prefixes. They do not prove a general Galois connection for the finite CFG
table or all machine progress/timing premises.

## 7. Minimal addition to the note, without overclaiming

1. Put a clearly labelled **Abstract domains used by the analysis** subsection
   before calculation. Give a domain inventory and distinguish semantic
   carriers from finite representations.
2. Define \(W,D_W,\alpha_W,\gamma_W,\sqsubseteq,\bot,\top,\sqcup,\sqcap\)
   explicitly, with the short hull/adjunction proof and endpoint qualifications.
3. Define register environments and actual architectural rows, with exact PC
   and zero flag and optional signed/unsigned flags. Prove positive inclusion
   soundness; preserve the distinction between same-key merging and a union
   of alternative rows.
4. Give modular-shift containment and exact guard-intersection lemmas, then
   the CMP/ADD example above. This anchors the domain in actual abstract
   state propagation rather than making it look like a loop-count device.
5. Display the integrated coherent concretization and its normalized form.
   Let the cache/pipeline section supply \(\gamma_{\mathrm{core}}\).
6. State which constructions have a proved adjunction/insertion and which
   are executable carriers with sound concretization/inclusion/transfer only.
   Do not assign a complete lattice or a global Galois connection to every
   row/table representation by terminology alone.

The calculations may support later count or ranking proofs through their
semantic facts. Their stabilization index remains unrelated to concrete loop
iterations. The current successful-return producer theorem remains conditional
on the mandatory final check, rather than universal convergence or leastness.
