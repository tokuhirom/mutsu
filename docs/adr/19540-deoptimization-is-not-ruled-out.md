# ADR-19540: Deoptimization is not ruled out; it is a design option justified per use

- **Status**: Accepted (maintainer decision 2026-11-29, relayed through the campaign orchestrator)
- **Issue**: [#19540](https://github.com/tokuhirom/mutsu/issues/19540)
- **Partially supersedes**:
  - [ADR-19315](19315-speculative-optimization-with-deopt.md): its no-deopt clause only;
  - [ADR-0004](0004-jit-strategy.md) §2.3: "no guards, no deopt", the clause ADR-19315 kept.
- **Related**: [ADR-19537](19537-jit-specialized-method-calls-and-construction.md), the first
  design affected.

## 1. Context

ADR-0004 §2.3 built the JIT with no guards, no deoptimization and no OSR exit. That kept the
first JIT small. ADR-19315 re-examined the rule for campaign A's object-oriented rows and kept it.
Its §3 recorded what a general speculative tier with deoptimization would cost, and how it could
go wrong.

On 2026-11-29 the maintainer stated that "no deopt" is no longer a constraint. It was an
early-development call and does not need to bind future design.

## 2. Decision

**Deoptimization is a permitted design option.** Here, deoptimization means falling back from
specialized code in the middle of a frame to the general interpreter's state, rebuilding that
state as needed. A design may use it. It is weighed like any other mechanism against the
alternatives, such as guarded fallback at a call boundary, a rerun from the region's start
(ADR-19288 D4) or a memoized check:

- A design that uses deopt states why it needs it.
- It states how it keeps the frame state it rebuilds exact.
- It states how it is tested.

ADR-19315 §3 is the starting checklist: frame-state maps, invalidation sources, threads, a
deopt-stress mode and differential runs.

What stays:

- **ADR-19315's other decisions**: the lean call frame and call plan (ADR-18393), method kernels,
  and memoized nominal parameter checks.
- **ADR-0004's other decisions**: Cranelift, the method JIT, subroutine threading and Tier B.
- **ADR-19288's bail-and-rerun contract** for native kernels. A kernel is not required to switch
  to deopt.

What changes: "it would need deopt" is no longer a reason to reject a design on its own.

## 3. Consequences

- The existing JIT and kernels keep working as they do. Nothing is re-implemented because of
  this ADR.
- New performance designs may choose deopt where it is simpler or sounder than the
  no-deopt alternatives. ADR-19537 weighs the two per stage.
- The bodies of ADR-0004 and ADR-19315 are not rewritten. Their status lines point here.

## 4. Alternatives considered

- **Keep the rule.** This is the maintainer's decision, so that is not an option.
- **Mandate deopt for future speculative work.** Rejected. It is an option, not a default. The
  no-deopt mechanisms that exist (bail-and-rerun, call-boundary guards) are cheaper wherever they
  suffice.
