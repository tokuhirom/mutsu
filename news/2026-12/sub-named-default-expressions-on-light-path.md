# Named parameters with a rename or an expression default stay on the light call path

A sub call with a named parameter spelled as a rename (`:tol(:$t) = 1e-15`) or defaulted by an expression (`:$t = 2 * $EPS`) used to leave the light named-call path for the general binder, costing about three times as much per call. Math::NIntegrate's `is-zero` and `numerical` have this shape and run several times per integrand evaluation in Anton's 1D-integrals benchmark.

The light named plan now binds a plain rename's constant default into its leaf variable. Any other default that may run once every parameter is bound is evaluated in the callee frame right before the body, as the method fast binder already does (ADR-15737 D1). Both binders share one safety analysis, now in `mutsu_core::opcode::default_prologue_scan`. A default that reads a later parameter, or reads names through `EVAL`, still goes to the general binder. (#22802)
