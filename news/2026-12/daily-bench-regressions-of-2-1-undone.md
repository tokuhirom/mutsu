# Eleven benchmark regressions of the last week are undone

The daily deterministic series had found eleven rows that got slower or allocated more since the
middle of December. Each came from a correct fix whose bookkeeping ran on the ordinary path too.
All those fixes keep their behaviour; only the ordinary path is short again.

- **The TRIR op loop (#24457).** The profile-guided build inlined the by-name call path into
  `run_trir_ops`. The loop then ran out of registers, and every op, even an integer addition, paid
  for it: about 21 instructions of dispatch became about 47. The released 2.1.0 has this too. Arms
  that call into the interpreter are now `#[inline(never)]`, so the loop no longer depends on what
  a build's inlining thresholds allow.
- **`my @b = @a.reverse` / `.sort` (#24442)** promoted every element of `@a` to a container that
  the copy threw away. A list stored into an `@` variable gets containers of its own, so the
  source keeps plain values.
- **`$0[0].Str` (#24443)** built the capture's attribute map to ask whether it was a hash entry.
- **The first built-in method call (#24444)** interned all method names to look up a short list.
- **A role declaration (#24445)** copied the role table of every class.
- **A routine ending in `return f(...)` (#24881)** got no native integer kernel, because the
  kernel did not know the two ops that read a returned value out of its container.
- **`.substr(*-2)` (#24882)** built the signature table of all built-in methods.
- **`div` and `mod` on two `Int`s (#24883)** ran every check for unusual operands. One tag test now
  comes first.
- **A loop's plain `my` declarations (#23884)** each noted a read-only mark that did not exist.
- **`.map` over `.grep` results (#23465)** missed the native kernel, because the elements arrive in
  containers.
- **A slurpy hash bound to `:%!attr` (#23466)** was cloned three times instead of once.

Two rows had also drifted by a few hundred allocations since their issues were filed. The built-in
roles, the encoding table and the method-owner index are now built with fewer blocks in every
process, and entering a `for` loop over an integer range with a named parameter allocates nothing
for the parameter's name.
