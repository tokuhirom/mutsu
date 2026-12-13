# `.Setty`/`.Baggy`/`.Mixy` pass a family, not a method name

The `QuantHash.Setty`/`Baggy`/`Mixy` rows handed their shared helper the method
name as a string, which the helper then matched on. They now pass a
`QuantFamily` (`Set`, `Bag`, `Mix`), so no arm in the runtime tests a built-in
method name for them. The arms report (ADR-21132 D6 condition 1) is down to
the five pseudo-methods. No behaviour changes.

Part of #11276 and #21132.
