# Compiled method bodies read named parameters and pass `:$var`

Two more shapes of the specializing tier (ADR-22739), plus a wrong result:

- A compiled body can read a plain named parameter, as `Bool :$f = True`
  or `Int :$k = 3`. It takes the last argument Pair with that key, checked
  as the fast binders check it, or the constant default when the argument
  is left out. Before, such a method always ran on a frame.
- A call that passes `:$var` no longer leaves the body to the frame when
  the callee binds that argument as a plain readonly named parameter: the
  value is passed as is. A callee with `is rw`, `is raw`, a capture or a
  `*%h` parameter still takes the frame's call, which hands over the
  variable itself.
- Fix: a named argument written before a positional one, as
  `$o.put(:f, 1)`, made a compiled body read the Pair as its first
  positional parameter. The body now leaves such a call to the frame.

Test: `t/oo/method/method-spec-tier-named-calls.t`.
