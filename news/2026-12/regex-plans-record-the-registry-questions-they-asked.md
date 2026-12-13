# A static regex plan records the registry questions its parse asked

Step 2 of ADR-17640 (Amendment 1's order). A static regex parse now records
every token-registry question it asks, with its answer: whether the grammar
defines a token of a name, whether it overrides a built-in class, and a digest
of the candidate bodies a `<+name>` class fold read. Any other runtime read
(a variable's value, an interpolation that substituted something, a host method
outside the recorded ones) marks the parse uncacheable. Nested parses merge
their logs into the enclosing one, and a sub-pattern served from the parse memo
merges the log stored with it, so an outer plan depends on everything its
sub-patterns asked.

Nothing reuses a plan by its log yet; that is the plan precompile pass
(ADR-17640 §2.2-2.3), which re-asks the recorded questions in another package or
process before trusting a stored plan. The log is checked now, though: with
`MUTSU_PRECOMP_VERIFY=1`, every plan the parse memo serves must still get its
recorded answers, or the run exits 70. `MUTSU_VM_STATS=1` reports how many
plans were cacheable. On CSS::Module's CSS3 grammar all 375 rule bodies parsed
on a first parse are, and a subclass that overrides a folded token records a
different class-fold digest from its parent, as the inheritance check needs.
