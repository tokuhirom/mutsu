# An EVAL's parse no longer builds what nothing will read

Two parts of every string `EVAL`'s parse built things that were thrown away:

- The "Useless use of ... in sink context" check rendered each operator statement into text
  before deciding to name it by its source span anyway, including the unit's last statement,
  whose warning is always dropped because it is the `EVAL`'s value.
- The parse retained a copy of the unit's source syntax for `$*CU`, which only compile-time
  code (a `BEGIN` or `CHECK` phaser, a `use`, a `constant`, a trait, an indirect `::` name)
  reads. A source that spells none of them now skips it. A later `$*CU` read rebuilds it from
  the source, and that rebuild no longer repeats the unit's parse warnings.

The arithmetic `EVAL` of #22586 went from 487k to 437k instructions per call (ADR-22586 D5).
