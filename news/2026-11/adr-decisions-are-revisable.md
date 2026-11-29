# AGENTS.md rules bind; ADR decisions can be overturned

AGENTS.md now draws the line between the two explicitly. Its rules are constraints that agents
follow, and they ask the maintainer when a task seems to need breaking one. An ADR only records why
a decision was right on its premises at the time. Those premises change daily, so an ADR is never by
itself a reason to reject a better design. When the evidence moves, the ADR is overturned by a
superseding ADR that names what changed. The first example is ADR-19315's "no deopt" clause: it was
an early-development call, not a standing constraint.
