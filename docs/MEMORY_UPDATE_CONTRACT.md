# Contract for current data memory and word stores

This contract covers the memory repair following commit `7c59b9c`. It separates
the semantics of one store, alternative targets, successive instructions and
pipeline retirement. It reuses the existing word-array abstraction and
instruction simulator; it is not a proof of the complete ARM or timing model.
The earlier [frontier validation archive](../audit/2026-10-25/frontier-repair)
is immutable evidence for the preceding model, including its memory-dependent
unknown results. New acceptance results require their own model identifier and
validation record.

This repair introduced the certificate model identifier
`wcetac-reference-v3:frontier1:word-memory1:arm5:lru1024:l2=0:tdm2:slot1:lr=1,0.5`.
The subsequent [whole-analyzer iteration](ANALYZER_SOUNDNESS.md) retains these
word-memory rules and advances the [current identifier](../src/Analyzer/Serializer.hs)
to model v4. The reader rejects preceding model identifiers. An identifier
records a semantic change; it is not a cryptographic proof of the implementation.

## Word-memory abstraction

For this argument, a concrete memory maps aligned byte addresses to 32-bit
words. The implemented array is indexed by words, so a checked byte address
`a` selects cell `a / 4`. An abstract cell contains every concrete value of
that cell in the represented memories. Abstract numeric intervals use the
declared signed interpretation of 32-bit bit patterns; the whole signed range
therefore contains every possible word.

For initialized numeric cells, write this product concretization as

```
gammaMemory(M) = { m | for every cell q, m[q] is in gammaValue(M[q]) }.
```

Structural tags and load provenance must not change the represented word
values. A `MemVal` stored into memory supplies its numeric value, not a link
that a later load can follow to recover an earlier value. The concrete
address, access width and initialization assumptions must be established
before applying the argument. No unmodeled concurrent writer may alter these
cells between the modeled transitions.

`Bottom` needs separate treatment: the existing memory array uses it as an
uninitialized marker, not as proof that no concrete state is possible. A
definite write of that marker must not preserve an old initialized value and
pretend it was written. A possible write to an uninitialized cell must not
narrow all represented executions to the newly written value. Regular loads
directly encountering this marker fail explicitly. A join of a marker with a
numeric cell instead yields the full word range: this covers unknown word
values, but does not prove that every execution initializes the cell. The
entry-register and return convention used by procedure prologues/epilogues is
a separate, narrow obligation; it is not permission to treat arbitrary
uninitialized program loads as zero.

## One store: singleton versus alternative addresses

Let `A` contain every possible effective address of one store, and let `V`
contain every value that it may write. Every represented execution of this
transfer performs exactly one word write. Correlations between address and
value may be discarded conservatively, but neither set may omit a concrete
possibility.

After validating and deduplicating `A`, use these updates:

```
singleton A = {a}:       M'[a] = V
                        M'[q] = M[q]                    for q != a

multiple targets:       M'[q] = joinValue(M[q], V)       for q in A
                        M'[q] = M[q]                    for q outside A
```

The singleton update is strong because every concrete successor overwrites
that same complete word. For multiple candidates, each candidate cell can
remain unchanged when another candidate is selected. Its old value must
therefore be retained. The candidate list denotes alternatives for **one**
write, not a sequence of writes. Repeated copies of the same address do not
make a definite target uncertain.

The soundness argument is a case split on a concrete selected address `a`.
For any `m` in `gammaMemory(M)` and `v` in `gammaValue(V)`, the concrete
successor is `m[a := v]`. At cell `a`, the abstract successor contains `v`.
At every other cell, it contains the old value; for another candidate this
follows from the weak join. Thus the abstract result contains every concrete
successor. This argument requires a genuine value union: the existing generic
`Value.join` has special structural-tag cases and cannot be assumed to provide
the numeric hull needed here.

An optional store needs another premise. If an execution may skip the write,
even a singleton address does not justify unconditional overwrite. Split
the predicate outcomes and retain both, or join the written result with the
unchanged memory. This repair does not infer a definite write merely from an
address being singleton.

The API correspondence in [Arm.Memory](../src/Arm/Memory.hs) is:

| Operation | Required meaning |
| --- | --- |
| `writeMemWord` | One definite aligned word write; replace the selected cell. |
| `writeMemWords` | One write through a finite set of possible targets; validate all, deduplicate, then choose strong or weak update. |
| `checkedWordAddress` | Check alignment and actual array bounds before converting byte address to word index. |
| `storedValue` | Validate supported word representations and remove load provenance. |
| `weakStoredValue` | Preserve old and new numeric possibilities, including unknown/uninitialized cases, without relying on structural-tag shortcuts in `Value.join`. |
| `DataMem.join` / `memoryJoinEither` | Form a cellwise union of alternative memories using the same checked numeric hull; reject inconsistent bounds or unsupported cell representations. |
| `readMemWord` | Read the checked current cell; no implicit narrowing to an initialized constant. |

For example, start with `M[0] = 0`, `M[4] = 0` and execute `*p = 1` with
`p` in `{0,4}`. Concrete successors are `(1,0)` and `(0,1)`. Assigning `1` to
both candidates yields `(1,1)` and excludes both real successors. Weakly
updating both to `[0,1]` contains them. Conversely, the definite sequence
`M[0] = 5; M[0] = 4; M[0] = 3` ends with `3`, not a historical `[3,5]`.

The same union-coverage obligation applies when invariant history joins
alternative memories. `DataMem.join` therefore uses `memoryJoinEither` rather
than the generic `Value.join`. Joining an uninitialized cell with a numeric
cell yields the full word range; joining two uninitialized markers keeps the
marker. In particular, `DataMem.bottom` constructs uninitialized storage and
is **not** an identity for this join. The surrounding `Lattice` class name
does not establish the usual empty-set bottom law or a complete lattice proof.
The claim here is concrete-value containment, with initialization gates stated
separately.

## Address coverage and access width

All candidates must be checked before a result is exposed. An empty candidate
set on a live path, an unsupported representation, an unaligned possibility
or an out-of-bounds possibility produces an explicit unknown/failure. Clipping
an interval to the modeled memory, rounding an address down to a word, or
discarding candidates silently changes the represented executions.

Aligned interval endpoints do not imply aligned contents. An ordinary integer
interval `[0,4]` includes `1`, `2` and `3`; enumerating it as `{0,4}` is not a
sound address abstraction without an additional alignment fact. A known
aligned base plus an index shifted left by two can establish a four-byte
stride, provided the index range, arithmetic and resulting addresses are
covered. Address calculations that the implementation cannot represent safely
must fail rather than substitute a convenient interval. Unsupported overflow
or wrap must also be rejected rather than clipped.

The supported repair is for aligned bounded word accesses. Byte and halfword
loads/stores need byte-lane, endianness, extension and possible cross-word
semantics. They cannot reuse whole-word overwrite or endpoint masking. For
example, in little-endian memory, storing byte `0xAA` at offset one of word
`0x11223344` produces `0x1122AA44`, not `0xAA`. Also, masking the endpoints of
interval `[0,256]` with `255` gives `(0,0)`, although its possible masked values
include every integer from `0` to `255`. Until justified lane semantics exist,
these accesses must be rejected explicitly.

## Committed memory versus pipeline snapshots

For each live frontier, `PState.shared` must represent the architectural data
memory after the instructions already committed on that path. A task's copied
memory may be older. Such a snapshot is neither another execution alternative
nor an additional write and must not be joined back into current memory merely
because the task reaches writeback.

The intended pipeline rule, implemented in
[PipelineModel](../src/Analyzer/PipelineModel.hs), has four obligations:

1. A memory-stage operation starts from the current committed memory, including
   all earlier committed stores on that path. Its post-state is computed using
   the strong/weak store rules above, or the corresponding read/stack operation.
2. A supported memory-writing instruction commits its post-state once, in the
   modeled program order. Read-only or non-memory instructions preserve the
   current committed memory regardless of an older `taskShared` field.
3. `isDone` returns that committed memory to the instruction interpreter.
   Invariant collection may join states from alternative histories, but that
   joined history is not fed back into the live frontier.
4. Ambiguous simultaneous writeback, unsupported ordering or missing ownership
   information must fail rather than select an arbitrary post-state. A unique
   writeback candidate still requires the instruction lifecycle to prevent
   replaying an old completed store after a later one.

`regular` refreshes `taskShared` at decode and immediately before the memory
operation. `fileToContext` commits the selected writer's `taskShared` and
preserves the current `shared` for other instructions. `completedWriteback`
requires zero writebacks or one `WB` task in the `Done` state; multiple or
unfinished writebacks return `MEMORY UNKNOWN`. In normal stage progression,
`regular` moves a `Done` writeback task into the next fetch state before the
next commit step. `isDone` itself commits nothing and exports the current
committed `shared`.

`writesSharedMemory` classifies store and multiple-register constructors,
including load-multiple stack bookkeeping. Classification does not grant
instruction support: the instruction layer still rejects unsupported widths
or forms. In particular, a constructor appearing in that classifier does not
override the subword rejection policy.

These rules are conditional on the modeled in-order stage progression and
correct identification of memory-writing instructions. They do not establish
that every hardware pipeline implements the same order, nor do they replace
the separate instruction-cache abstraction.

Two small cases distinguish the required operations. After `store x=1`, an
older non-store task carrying `x=0` must not restore `0` at retirement. After
`store x=1; store x=2`, joining the first store's snapshot back yields `[1,2]`
and loses the precision of the last write. Assigning an arbitrary task's
snapshot can be worse: it can exclude the actual `2`. In contrast, joining
the memories of two genuine alternative paths storing `1` and `2` must retain
both. Replacing every memory join with assignment is therefore not a repair.

## Multiple-register operations and load provenance

An instruction that definitely writes several registers to distinct memory
cells performs several stores, in its specified address/register order. That
is different from one uncertain-address store. Its memory effect must be the
composition of those definite writes, including overlap/writeback rules if
supported. A stack bookkeeping map must not be replayed as if every entry
were a newly executed store.

For example, after saving a register at address `a`, an ordinary store may
change `M[a]`. A subsequent push to a different slot must not restore the old
saved value at `a` from a cached stack map. A later pop/load must consult the
authoritative current cell or establish that its cached entry is synchronized.
Likewise, a register previously loaded from `a` retains its own old value, but
a fresh load from `a` must read the newly stored value. Equal address provenance
does not authorize reuse of an earlier load's numeric interval.

The corresponding operations in
[ARM5StagePipeline](../src/Analyzer/ARM5StagePipeline.hs) include
`memoryInstr_`, `readAddrsFrom`, `readValueFrom`, `readMemAddrArray`,
`writeMemAddrArray` and `addToBack`. Exact supported multiple-register forms
and the final rejection gates must be recorded with the implementation; this
contract does not infer full ARM instruction support from constructor names.

The supported multiple-register implementation is `Stmfd`, `Stmia` and
`Ldmfd`, through `storeMultiple` and `loadMultiple`. It canonicalizes register
aliases, sorts by register number, requires a singleton base, and rejects empty
or duplicate lists, `CPSR`, and a writeback base also present in the list.
`Stmia` begins at the base, `Stmfd` begins below it by the complete transfer
size, and `Ldmfd` loads upward from the base. Only those addressed cells are
written or read; the old stack mirror is cleared rather than replayed.
`Ldmia` and the conditional load `Ldrls` fail explicitly; the latter needs a
separate conditional memory-transfer rule. `Strsh` is covered by the partial-width
store rejection, along with the other unsupported byte/halfword accesses.

`invalidateMemoryLink` drops overlapping address provenance from registers
and saved comparison projections while preserving their numeric values.
`addToBack` builds a new load result from the current cell values. This is
necessary because a store changes memory, not the value already copied into
another register. A later load is a new observation.

For a multiple-register data restore, an uninitialized marker is converted
to the full signed 32-bit range. It cannot remain `Bottom` in a register where
a later operation might interpret it as zero. An uninitialized `PC` restore
is rejected. The [loader](../src/Arm/Loader.hs) instead initializes an otherwise
unset entry `LR` explicitly to the distinguished return sentinel `StdVal 0`,
while preserving an `LR` supplied by `regInit`. A normal save/restore can then
carry that explicit sentinel through memory. This is a declared initial-state
convention, not an inference that an unknown return address equals zero or a
proof of arbitrary calling-convention correctness.

## Validation and limits of the argument

Required tests enumerate small concrete memories, candidate targets and stored
values, then require every concrete successor to be represented. Include
singleton targets, duplicate candidates, multiple alternatives, signed-boundary
values, uninitialized cells, sequential overwrites and invalid addresses.
Pipeline tests must distinguish a committing store from stale read-only tasks,
check successive stores and loads, and reject ambiguous retirement. End-to-end
fixtures should cover the existing memory countdown, repeated stores and loads,
and procedure stack reuse, with an independent concrete count oracle where
the supported instruction subset permits it.

The [memory-repair archive](../audit/2026-10-25/memory-repair) records the
integrated model-v3 validation. Its
[manifest](../audit/2026-10-25/memory-repair/manifest.json) identifies the source
and executable; the
[passing full regression log](../audit/2026-10-25/memory-repair/regression.log) includes
[MemoryTests](../tests/MemoryTests.hs),
[PipelineMemoryTests](../tests/PipelineMemoryTests.hs), count tests and separate
CLI tests. The component checks cover concrete successor containment, sequential
stores, stale snapshots, address rejection, stack-cell reuse, unknown data
restoration, unknown control-target rejection and preservation of an explicit
initial `LR`.

The [CLI results](../audit/2026-10-25/memory-repair/cli-results.json) record
successful generation and independent replay for six inputs under both LR and
TDM arbitration and both graph modes: 24 configurations. `constantloop` returns
explicit unknown at budget `30` in both graph modes, with no certificate; a
real packet carrying the preceding model identifier is rejected. The positive
runs use budget `2000`. Separate process timeouts are recorded as failures,
not counted as expected unknown results.

All six original-graph positive edge maps
[match their expected maps exactly](../audit/2026-10-25/memory-repair/count-comparisons.json).
The [expected-count provenance](../audit/2026-10-25/memory-repair/oracle-results.json)
distinguishes five standalone fixtures evaluated by `concrete_counts.py` from
the separately hand-derived one-call trace of `mainwhile`; the Python oracle
does not implement calls. `memory5` has five body traversals and six condition
checks; `mainwhile` has three body traversals, four condition checks and one
return from `loop` to `main`. The count regression also covers both graph modes.
These results preserve the prior archive as evidence for its earlier memory
model, rather than rewriting its unknown outcomes.

Previously rejected finite programs becoming analyzable is useful precision
evidence. It does not replace the semantic containment obligations above, nor
prove timing-cost extraction, arbitrary address expressions, concurrent data
interference, subword operations or the complete frontend. The
[loop-count contract](LOOP_COUNT_CONTRACT.md) remains conditional on these memory
transfers preserving every represented concrete execution.
