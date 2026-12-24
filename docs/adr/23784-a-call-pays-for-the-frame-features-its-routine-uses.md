# ADR-23784: A call pays for the frame features its routine uses, one by one

- **Status**: Accepted (2026-12-25, tokuhirom)
- **Issue**: [#23784](https://github.com/tokuhirom/mutsu/issues/23784)
- **Related**: [ADR-18393](18393-slot-frame-without-env-overlay.md) (its D2 proposed the
  `frame_needs` bits; its Amendment A1 left lifting them to a new ADR),
  [ADR-20479](20479-light-frame-for-closure-bearing-routines.md) (promotion on demand),
  [ADR-0113](0113-frame-lexical-inner-subs.md), [ADR-23021](23021-plain-call-site-front.md),
  [#17497](https://github.com/tokuhirom/mutsu/issues/17497),
  [#22802](https://github.com/tokuhirom/mutsu/issues/22802)
- **Timing**: implementation starts when performance work resumes.

## Context

A sub call has a light path and a general one. `light_signature_static_ok` and its neighbours in
`vm_call_eligibility.rs` list what the light path cannot do: `state`, `once`, `samewith`,
`callframe`, an inner routine, an enum, `is rw`, most parameter traits, a default that is not a
constant. One of them sends every call of the routine to `call_compiled_function_named`, which
builds everything any routine could need.

v2.0.0 release build and rakudo 2026.11, ns per call, best of three. The subs are called through a
variable, 20,000 times:

| the routine has | mutsu | rakudo |
| --- | ---: | ---: |
| nothing special, `sub ($x) { $x }` | 4 | 25 |
| `state $n` | 1,826 | 222 |
| `my $*Q = 1` | 1,513 | 268 |
| `$y = $x + 1` as a default | 2,843 | 497 |
| `&c = { $_ }` as a default | 4,306 | 1,102 |
| `my &f = { $x }` | 1,978 | 609 |
| `where * > 0` | 1,630 | 651 |
| `samewith` in a branch not taken | 1,028 | 273 |
| `once` | 6,226 | 360 |
| `my sub` that it calls | 485 | 950 |
| a capture parameter `\|c` | 1,119 | 393 |

The first row is inlined by a kernel; a plain call that is not costs 100 to 200 ns. The features
themselves are small. The price is the general path, and it is the same for a feature the call never
reaches.

Each feature admitted so far (sigilless parameters, `is raw`, slurpies, `where`, closures) was a
separate exception in the gate functions. There are now about 200 functions in the VM and core that
answer some "is this shape eligible" question.

## Decision

**D1. One description of what a body needs.** The compiler computes `frame_needs`, a set of bits,
for each routine, closure and method, from the instructions and the signature. An instruction the
classifier does not know sets `UNKNOWN`. The gate functions ask these bits and nothing else.

**D2. Each bit has one implementation, in one of three places.** The earlier place is chosen when
both are possible.

| place | features | what is done |
| --- | --- | --- |
| at the instruction | `once`, `samewith`, `callframe`, `CALLER::`, closures, inner routines | nothing on entry; the instruction finds or builds what it needs from the frame record (ADR-20479's promotion) |
| in the binding prologue | defaults that are expressions or blocks, `where`, coercions | the parameter's compiled chunk, run when its turn comes in the binding (D3) |
| at entry and exit | `state`, dynamic variables, `is rw` results, return types, `nqp::usecapture` | one step for each bit that is set |

**D3. Binding keeps its order and its errors.** The prologue goes through the parameters from left to
right. For each one it takes the argument or runs the default, then checks the type, then runs
`where`. A later default sees the earlier parameters. This is what rakudo does and what mutsu does
today:

```raku
sub f($a where { print "wa "; True }, $b = do { print "db "; 1 },
      $c where { print "wc "; True } = do { print "dc "; 2 }) { say "body" }
f(1);        # wa db dc wc body
f(1, 2, 3);  # wa wc body
```

A `multi` is different, because `where` takes part in the choice. The dispatcher runs the `where` of
a candidate while it decides, and the winner is entered with the mark "constraints checked"
(`LightBindTrust` today), so its prologue runs the defaults and skips those checks:

```raku
multi m(Int $a where { print "w1 "; False }) { }
multi m(Int $a where { print "w2 "; True }, $b = do { print "d "; 1 }) { }
m(5);        # w1 w2 d
```

An `only` routine has no such step and runs its `where` in the prologue. In both cases the chunk is
the one that was compiled with the routine and sits in its `ParamDef`, reached by the functions the
general path calls (`eval_param_where_value`, `eval_param_default_value`). So the exception, its
message, its line and its backtrace are the general path's. The two examples and a table of failing
binds (wrong type, failing `where`, a default that dies, too few arguments; `only` and `multi`; sub,
method and closure) are committed as tests before step 2 and must not change.

**D4. Both paths use the same steps.** The general path becomes the light frame with every step run.
A step is a function that both call, so the two cannot drift. `UNKNOWN` runs them all. When the last
bit has a step, the general path has no code of its own and is removed.

**D5. The three kinds of callee share it.** Subs, methods and closures each have light paths and
gates today. They keep their own front (how the callee is found and `self` is bound) and share the
bits and the steps.

**D6. The light path is tested against the general one.** A test switch runs every call with all
steps. The nightly run executes `t/` both ways, and a difference is a bug in a step.

## Order of work

By how often the feature is seen and how much it costs. Each step is its own PR, measured in
instructions and in time.

1. The bits, with today's behaviour unchanged: the gate functions become one mask.
2. Expression and block defaults and `where`, positional and named (closes #22802). It starts after
   the change that compiles every parameter expression once and keeps it in the `ParamDef`, which is
   being made separately.
3. `state` and `once`.
4. Dynamic variables, `samewith`.
5. The rest of closures (#17497), inner routines, captures.
6. Methods and closures on the same steps; then remove the general path.

**Together with the specializing tier.** Performance work resumes with the tier (ADR-23196,
ADR-22989): first the bodies that stop early, then N4 (inlining) and N5. Step 1 here comes before
N4, because N4 has to know which callees need a frame of their own and should read that from the
same bits. Steps 2 to 5 do not touch the tier and can go beside N4 and N5. Step 6 waits for N5,
which decides which of the older paths are still needed.

## Expected gain

Close condition of #23784: each shape in the table costs at most three times the plain call that is
not inlined, that is about 300 to 600 ns. Most are then at or below rakudo. Benchmarks that use none
of the features will not move.

## Consequences

- Adding a language feature means one bit and one step, not an exception in several gates.
- A frame can be in more states, which debugging tools and `callframe` must read from the record.
- The specializing tier can use the same bits: a feature with a step can be compiled, not refused.

## Alternatives considered

- **Continue with single exceptions.** Each one is quick and pays at once. It is how the present
  gates grew, and combinations (a `state` variable and a default) still fall through.
- **Make the general path faster.** ADR-18393's amendment did this for methods, with about 7% a
  step. The gap here is a factor of ten.
- **Extend only the specializing tier.** It compiles hot bodies, but a program's first thousand calls
  and all its lukewarm routines stay on the general path.

## Open questions

- Whether a routine that contains `EVAL` or a symbolic lookup should ever leave the general path.
  Under ADR-23781 it is the only kind that still needs a view of its frame by name.
