# Calculational pipeline audit validation

Date: 2026-10-30. Assessment and derivations:
[CALCULATIONAL_PIPELINE_AUDIT.md](../../../docs/CALCULATIONAL_PIPELINE_AUDIT.md).

The executable source and tests are unchanged from commit
`f9d213046d2c6bbf0f5b95d2eb896773f4da96aa`, tree
`1974fdcecf25453d7c3232e5aac334698c07fd3a`. The tree matches the user's reviewed
v21 prepared snapshot exactly. There were no pre-existing working-tree changes.
Audit changes comprise the new argument, consistent contract cross-references,
this validation record and `extra-source-files` entries for those documents.
Certificate model v21 and the default reference consumer are unchanged.

The pinned environment is GHC 9.8.4, Cabal 3.10.3.0, the repository's frozen
package dependencies, and the existing local GLPK 5.0 installation. The
regression command was:

```sh
env CABAL_DIR=/tmp/wcetac-cabal cabal test regression --offline --builddir=/tmp/wcetac-build --extra-include-dirs=/tmp/wcetac-native/include --extra-lib-dirs=/tmp/wcetac-native/lib --test-show-details=direct
```

Result: exit 0; all regressions passed. Combined stdout/stderr is preserved in
[regression.log](regression.log). This reuses the existing tests; no new tests
or executable repairs were indicated by the audit. Relevant executed suites
include:

- `CacheTimingTests`, `PipelineStateTests`, `PipelineMemoryTests`,
  `InstructionEffectTests` and `PipelineCorrespondenceTests`: must-cache
  classification/update, pending resources and actual instruction effects.
- `TimingRecurrenceTests`, `LRServiceTests`, `LRCompositionTests` and
  `TransferTimingTests`: actual stage recurrences, fixed issued prefixes,
  control boundaries, absolute envelopes, retained service history, resource
  composition and chronological charges.
- `InvariantDomainTests`, `InvariantStateTests` and `OnePassTests`: admitted
  domain/order laws, nonleast numeric annotations, retained frame fields,
  normalization/materialization and local closure obligations.
- `CLIIntegrationTests`: fresh default-LR certificates and independent
  reference replay, including tampering and incomplete-exploration cases.
- `LocalCLIIntegrationTests`: fresh default/fractional-LR local certificates
  and independent validation with producer budget one, service identity and
  malformed/insufficient-evidence cases. Existing optional TDM regression
  fixtures also execute; their success supplies no additional timing theorem.
- `CertificateTests`: incompatible prior model evidence, including v20, fails
  before interpreting the changed payload. Count and LP suites check their
  separate algebraic, flow and exact-duality interfaces.

Additional checks:

```sh
cabal check
git diff --check
git diff --exit-code HEAD -- src app tests cabal.project cabal.project.freeze
```

All pass. `cabal check` reports no errors or warnings. A local link-target check
also verifies the edited documents and this record. The source package listing
includes the new argument and validation files so its cross-references remain
available in a source distribution. These are document metadata changes; the
regression run uses unchanged compiled source.

[validation.json](validation.json) records commands, exit statuses and SHA-256
hashes for executable source, tests, edited documents and retained validation
outputs. The regression output mentions an older audit log as Cabal's rebuild
trigger; this is incremental build dependency bookkeeping, not a change to the
assessed executable source.

The tests check correspondence and preserve witnesses. The quantified result
comes from resource containment, the scheduler/LR inductions, invariant witness
preservation and the separate count/progress/LP arguments. Passing the suite
is not a mathematical proof of the theorem or machine-checked verification of
the Haskell implementation.
