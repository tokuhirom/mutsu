# A role body runs once when the unit queued check code

When an imported module's `sub EXPORT` queues check code
(`$*CU.add-check-code`), mutsu registers a forward shell for each later type,
so the check code can name it. That shell also ran the bodies of the roles a
class composes, ahead of the class's attribute traits, and the real
declaration then ran them again: `body for C`, `trait 1`, `body for C`, where
rakudo prints `trait 1`, `body for C`. A forward shell now runs no role body;
the real declaration runs each once, after the attribute traits (#21526).
