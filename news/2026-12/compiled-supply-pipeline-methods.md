# Supply pipeline shims run their handlers directly

The runtime's own Supply pipeline classes (`__SupplyDerive`,
`__SupplyCollector` and their siblings) call their methods by name from small
shims on every emitted value. A compiled call to one of those methods now runs
the class's native handler directly instead of going through the generic
by-name method dispatcher. On the `t/` sample, these were about 12,000 of the
calls left at the compiled resolver's generic tails (#20195).
