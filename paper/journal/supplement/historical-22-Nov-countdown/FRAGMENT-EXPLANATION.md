# Archived LR countdown certificate fragment

This is a direct Python decoding of the source-bound numeric packet
`lr.cert`, using the wire layouts in `LRBoundWire.v`, `CfgBoundWire.v`,
`CfgCertificateWire.v` and `CollectingCertificateWire.v`. The Python
decoder is an **inspection aid**, not a soundness proof or certificate checker.

The input is the original archived packet with SHA-256
`ab2a509a1c2c775b736f26b065dfe7bd625a3d6e3a23bba1bcdc621a02f370ae`.

- Entry row 0 has architectural `r0=[3,3]` and all remaining registers
  `[0,0]`, fetch pc 0, an empty cache, three reusable ready slots, and
  next-issue / next-request counters both 0.
- `coverage[0] = [1,2]` and `dimensions[0] = [0,1]`.
- Flow edges 0 and 1 are `(source,target,capacity,cost) = (0,1,59,1)`
  and `(0,2,59,3)`.
- Accepted progress evidence records `upper=3`, `rank_cap=2`, so
  the round capacity is `5*((2+1)*3+2)+4 = 59`.
- For 125 rows and 128 coverage-reference slots the structural checker
  theorem gives `3+5*125+3*128 = 1012`, matching the archived
  `WORK_PIPELINE=1012` count.
- The source-bound consumer log reports `CHECK_RESULT=Accepted`,
  `ACCEPTED_BOUND=37/1` for theta=1 and rho=1/2.

The two edges are abstract alternative obligations. Their labelled timing
meaning is established by the extracted/checker correspondence, whereas
this inspection decoder records the integer fields and source identity.

To re-decode:
```sh
python3 decode_cfg_lr_certificate.py lr.cert complete-decoding.json
```
