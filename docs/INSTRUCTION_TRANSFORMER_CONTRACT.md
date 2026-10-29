# Accepted instruction transformers and their concretizations

This contract connects the admitted scalar values to the implemented instruction
calculation and retirement effects. Its foundation is the thesis's abstract
semantics: the concrete register/data transformer in §6.6.2 (p.97, (6.7)), the
interval concretization, abstraction and order constructions (pp.100–101,
(6.10)–(6.15)), and the calculated transformer
`alpha . F . gamma` and containing approximation in §6.6.4 (p.102,
(6.17)–(6.18)). The ADD calculation on pp.103–105 illustrates the construction.
The implementation uses modular 32-bit words, so the calculation must also
account for conversion across the signed boundary.

The claims below quantify over valid represented operands. Regression witnesses
check implementation correspondence; they are not the mathematical foundation.
This is a local transformer contract, not a proof of complete pipeline timing,
source/CFG preservation, physical hardware correspondence, or every ARM opcode.

## Scalar and register meanings

Let `U = 2^32`, `H = 2^31`, and `s(w)` be the signed interpretation of a 32-bit
word. A valid interval `I=(l,u)` has `s(l) <= s(u)` and denotes

```text
gammaWord(I) = { w | s(l) <= s(w) <= s(u) }.
```

`RegVal`, `ConVal`, `BackVal`, `PtrVal`, `PcVal`, `LrVal` and `SpVal` carry that
numeric meaning. `StdVal` and `CharVal` carry a single word. `MemVal (I,A)` has
the same numeric projection and additionally retains load-origin metadata `A`.
Its origins are byte addresses and must be word-aligned. Numeric equality of
tags does not establish equality of their metadata or their subsequent behavior;
the invariant inclusion checker deliberately preserves tags and origins.

There are two uses of `Bottom`. In an architectural register or memory cell it
records uninitialized information and cannot be read numerically by
`fromValue`. In a guard projection it denotes an empty numeric restriction.
These uses must not be interchanged. A copy may preserve an uninitialized
marker; combining initialized and uninitialized register alternatives uses the
full word interval so it cannot silently select only the initialized value.
The loader's initial-state convention is a separate premise.

A register environment is a product indexed by canonical architectural
registers. Aliases such as `SL/R10` denote one component. CPSR holds comparison
metadata or an uninitialized marker; data registers hold numeric values or an
uninitialized marker. `canonicalRegisters` and `canonicalStubs` enforce this
typing, and `canonicalControl` checks its projection representation.

For an instruction `i`, let `W(i)` be its actual architectural write set. Its
operand buffer may include both `W(i)` and source registers. These sets have
different roles: having read a register does not authorize overwriting its
current architectural state during retirement.

## Containment calculations

For initialized numeric arguments, each implemented scalar operation satisfies

```text
{ f(w1,...,wn) | wk in gammaWord(Ik) }
  subset gammaWord(fSharp(I1,...,In)).
```

The following calculations justify that inclusion.

1. **Addition, subtraction and multiplication.** Calculate integer result
   bounds: `[a+c,b+d]`, `[a-d,b-c]`, or the extrema of the four corner products.
   These contain every result before conversion to a word. Signed conversion
   is the translation `z -> z-kU` on each band `[-H+kU,H-1+kU]`.
   `machineRange` converts endpoints when both lie in one band and returns the
   complete signed range otherwise. Both cases contain every modular result.
   Reverse subtraction applies the subtraction calculation in reversed order.

2. **Signed long multiplication.** The four corner products contain every
   signed 64-bit product of signed 32-bit operands. The low word is modular
   conversion; the high word is `floor(product/U)`, a monotone function of the
   product. Independent low/high intervals contain every concrete output pair,
   possibly adding pairs by forgetting correlation.

3. **AND, OR and XOR.** `knownBits` overapproximates each operand with forced-one
   and possible-one bit masks. Splitting a signed interval at zero produces
   monotone unsigned pieces. The operation's one-bit truth table gives forced
   and possible result bits. The signed minimum sets a possible sign bit and
   no optional low bits; the signed maximum clears an optional sign bit and
   sets possible low bits. `bitwiseWord` computes this containing signed hull.

4. **Complement and BIC.** Signed complement is the order-reversing bijection
   `x -> -1-x`, so `complementWord` is exact on intervals. BIC composes it with
   the containing AND calculation. Losing equality between aliased operands can
   enlarge the result but cannot remove the concrete result.

5. **Shifts.** Left shift below 32 is modular multiplication by a power of two.
   Logical right shift is monotone on the unsigned pieces; arithmetic right
   shift is signed floor division. Large shifts use zero or sign replication
   as appropriate. Register shifts enumerate possible counts modulo 256; at
   most 256 residues suffice for every contiguous word interval. Immediate
   dispatch restricts LSL to `0..31` and LSR/ASR to `1..32`. This argument covers
   result values, not carry-out or flag-setting instruction variants.

6. **Conditional copies.** Assuming the comparison may-bits cover the concrete
   predicate, a definitely true predicate chooses the source, a definitely
   false predicate retains the old destination, and uncertainty uses
   `joinRegisterValue`. Its numeric hull contains either result. Missing
   comparison information admits both outcomes. The old destination is an
   explicit dependency; source and destination aliases are read from the
   immutable input buffer before its result is replaced.

All these arguments permit the independent interval product to contain extra
operand combinations. They do not require independent concrete registers;
forgetting a correlation is an overapproximation.

## Dispatch correspondence

The operand contract is `aluOperands` in
[`Arm.Instruction`](../src/Arm/Instruction.hs). `names`, `operators` and
`writtenRegisters` use it for operand import, dependencies and actual writes.
The execution cases are in
[`ARM5StagePipeline`](../src/Analyzer/ARM5StagePipeline.hs).

| Admitted family | Calculation and implementation | Architectural data effects |
| --- | --- | --- |
| ADD, SUB, RSB with register/immediate right operand | `executeInstr_`; `Num Value` in `Arm.Register`; `Num Interval` and `machineRange` in `ValueAbstraction` | One destination; RSB reverses operand order. |
| MUL with two register operands | `executeInstr_`, interval corner products | One destination holding the low modular word. |
| SMULL with distinct canonical destinations | `executeInstr_`, `WordSemantics.multiplyLong` | Low and high destinations, both computed from original sources. |
| AND, OR, EOR, BIC with register/immediate right operand | `executeBinaryWord`, `bitwiseWord`, `clearBitsWord` | One destination; computed values carry no old load-origin link. |
| MOV register/immediate and MVN register/immediate | `executeInstr_`, `dataOperand`, `complementWord` | Copy or complement into one destination; copied load metadata is forgotten. |
| MOV with admitted immediate or register-controlled shifts | `executeImmediateShift`, `executeRegisterShift`, `shiftWord`, `registerShiftWord` | One destination, preserving every possible shifted word. |
| MOVEQ, MOVNE, MOVLT, MOVGE, MOVLS, MOVHI | `executeConditionalMove`, `conditionalMove`, `joinRegisterValue` | One possible destination; EQ/NE use equality, LT/GE signed order, LS/HI unsigned order. |
| CMP | `compareRegs2`, `backwardAnalysis2`, `backwards''` | CPSR comparison possibilities and saved backward projections. See the [guard contract](GUARD_PROJECTION_CONTRACT.md). |
| Conditional/direct branches and BL | Existing branch `executeInstr_` cases and `prepareBranch` | Selected PC and routing/projection metadata; BL also writes LR. This table does not establish CFG target correspondence. |
| Supported word loads/stores and multiple transfers | `readValueFrom`, `writeMemAddrArray`, `storeMultiple`, `loadMultiple` | Current-memory reads, checked address sets, strong/weak updates and explicit data/base writes. See the [memory contract](MEMORY_UPDATE_CONTRACT.md). |

PC has separate roles. A source operand uses the immutable occurrence address
plus four, established by `decodeOperands`. The sequential successor and an
explicitly computed control destination are handled separately in
`memoryInstr_`. This document's data-register frame excludes PC. It does not
turn a numeric PC destination into a justified CFG edge or admit PC comparisons.
Unsupported operand forms produce `Unknown`, so they cannot discharge a local
certificate obligation through missing execution.

SWI is outside the admitted instruction subset: the current model supplies no
exception-handler or system-call state/timing transformer. `prepareAnalysis`
checks every parsed SWI before loading; direct execute and memory entry points
also produce explicit Unknown before stable/infeasible shortcuts. Its former
unchanged-register, ordinary-cycle result was not justified by any calculation.
Internal library-duration pseudo-instructions are diagnostic forms and are not
generated by the source route.

## Retirement frame and buffered metadata

The MEM stage imports the current architectural register file and data memory
before applying the instruction's effects. `commitBufferedWrites` commits only
`writtenRegisters instruction`; it does not overlay every decoded source.
Scalar LDR commits its fresh loaded destination directly, STR retains the
current register file after invalidation, and multiple transfers commit only
loaded destinations and optional base writeback.

The frame condition is therefore:

```text
for r outside W(i), the instruction retains the current architectural r,
except for deliberate weakening of obsolete comparison/load metadata.
```

A write to a data register forgets its entry in every saved comparison
projection. These maps denote conjunctions of restrictions, so deleting a
constraint enlarges their concretization. Comparison may-bits remain unchanged
for non-flag-setting instructions. Forgetting on a skipped conditional write
can lose precision but cannot remove a concrete state.

Buffered results need a further rule. An earlier store may have retired after
a later instruction read its operands. A skipped conditional move can still
carry the old destination's `MemVal`, and a CMP can carry that tag inside its
new projection maps. Committing only actual writes does not by itself prevent
these links from being restored. `forgetBufferedProvenance` changes each such
`MemVal (I,A)` to `RegVal I`, recursively in newly written control projections.
It preserves the numeric set, comparison bits and map keys while removing the
historical link. This is a local forgetting operation and requires no claim
that equal origin lists prove equal load epochs. Fresh scalar LDR results are
established against current memory at MEM and retain their new provenance.

The repaired distinction matters for a real overlapping stage sequence:

```text
LDR r0,[r2]       -- r0 retains a link to the loaded word
STR r1,[r2]       -- commits and invalidates that link
ADD r3,r0,#1     -- may already hold an older operand buffer
```

The ADD result uses the value previously held in `r0`. Its retirement does not
write `r0` or restore the discarded link. Analogous buffered CMP and skipped
conditional-copy cases forget their own newly committed links. This identifies
a metadata correspondence defect; it is not an exhibited accepted unsafe WCET
bound, especially while selected `back` projections are not applied to the live
architectural register file.

Conditional branches have an additional protocol requirement because they write
saved numeric projections, not just origin tags. A bare branch buffer could
otherwise restore a restriction deleted by an intervening register assignment.
On the active local route, `selectOccurrence` requires the selected occurrence
to be the oldest waiting instruction, and `squashUsing` calls `prepareBranch`
before stepping it. That operation imports current comparison metadata and
recomputes an already executed guard buffer. During the selected transfer,
`step` refuses retirement of another occurrence, and branch flushing removes
other active slots before architectural export. Consequently no earlier
register writer can commit between guard preparation and retirement. This
supports use of the refreshed projection on that route; it is not a claim about
arbitrary direct calls to the branch memory-stage handler with stale buffers.

## Composition premises and evidence

Combining scalar containment, actual-write dispatch and metadata forgetting
establishes the local register-effect argument when imported operands cover the
instruction's concrete inputs. Extending that argument through pipeline
execution still requires correct dependency handling, stage scheduling,
resource transport and instruction occurrence selection. Cache timing, source
and CFG correspondence, and declared initial states remain separate premises.
The result can then serve as a transformer premise of the existing inductive
invariant/fixed-point argument and its one-pass consumer; it does not replace
that argument with testing.

[`InstructionEffectTests`](../tests/InstructionEffectTests.hs) exercises real
operand import, decode, execute and retirement against concrete word operations.
It covers numeric constructor tags, signed-boundary intervals, register/immediate
forms, aliased destinations, conditional outcomes, untouched-register frames,
comparison-projection forgetting, and buffered metadata across overlapping or
unrelated stores. Existing `WordSemanticsTests`, `SemanticsTests`,
`GuardProjectionTests` and `PipelineMemoryTests` retain helper, control and
whole-pipeline witnesses. Their role is regression and implementation evidence;
the containment calculations above quantify beyond the sampled inputs.
