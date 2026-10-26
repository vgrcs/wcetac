# Timing composition repair evidence

This archive records the transition from model v5 to v6. It is an implementation
audit relative to the analyzer's represented executions, not hardware timing
validation or a performance benchmark. Earlier archives are unchanged.

## Before the repair

`before/flow-provenance.json` identifies the frozen v5 executable, source hashes
and artifacts. Its executable SHA256 matches the previously validated v5
snapshot in `../pipeline-alternatives/manifest.json`. The two preserved CLI logs
show generation and reference-replay acceptance of bound 135. The separate
`FlowProbe.hs` output records the same source's completed simulator clocks and
the missing dynamic-return flow:

| LR graph mode | Old accepted bound | Terminal clock |
| --- | ---: | ---: |
| Original | 135 | 408 |
| Reduced | 135 | 414 |

The old compressed certificates, fixture source, probe, inspected source
snapshot and provenance are retained under `before/`. Paths in those original
provenance files refer to the original `/tmp` capture locations; the v6 manifest
hashes their archived copies. `v5-working-tree.patch` captures the tracked v5
changes over its recorded base commit. It is provenance, not a patch to apply
to the current tree.

`before/charge-probe.log` separately records the ordinary cold-entry witness:
the first `mov` completes at clock 11 with task cost 7. It also records why
library-summary task charges cannot simply be replaced by clock deltas.

## After the repair

`regression.log` records the full suite, including independent instruction
charges, dynamic-return counts, LP trace feasibility, exact witness checking,
transport mutation tests and incomplete-exploration behavior.

| Fixture | Arbiter | Graph mode | Terminal clock | New bound |
| --- | --- | --- | ---: | ---: |
| Shared return and tail | LR | Original | 408 | 848 |
| Shared return and tail | LR | Reduced | 414 | 850 |
| Shared return and tail | TDM | Original | 325 | 762 |
| Shared return and tail | TDM | Reduced | 325 | 760 |
| Helper before main | LR | Original | 216 | 452 |
| Helper before main | LR | Reduced | 251 | 471 |
| Helper before main | TDM | Original | 183 | 408 |
| Helper before main | TDM | Reduced | 197 | 418 |

Clock values are observations from the complete frontier; the general bound
comes from the [composition argument](../../../docs/TIMING_COMPOSITION_CONTRACT.md),
not from fitting these examples. Reduction may change cache information and
the represented clock; equivalence of timings between graph modes is not
assumed. The new objective deliberately retains overlapping task charges, so
these bounds are not claimed to be tight.

`check_cli.py` independently generates and verifies both fixtures under all
eight configurations, checks incompatible v5 evidence, and checks insufficient
generation/replay budgets. Its raw logs and `cli-results.json` preserve commands,
exit statuses, source/executable hashes and the outcomes. To repeat with a built
v6 executable, from the repository root:

```sh
python3 audit/2026-10-26/timing-composition/check_cli.py \
  --binary /path/to/wcetac --output-dir /tmp/new-timing-audit
```

The [manifest](manifest.json) identifies the tested source and executable.
Concrete ISA/CFG coverage, pipeline/cache simulation, library-duration clock
semantics and the hardware completion convention remain separate obligations.
